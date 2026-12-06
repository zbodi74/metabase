// mb-tsproxy: a tailnet-only proxy for Metabase, built on tsnet.
// POC. See ../../design.md (v6), section 4.1.
package main

import (
	"context"
	"encoding/json"
	"errors"
	"flag"
	"fmt"
	"io"
	"log"
	"net"
	"net/http"
	"net/netip"
	"os"
	"os/signal"
	"path/filepath"
	"strings"
	"sync"
	"sync/atomic"
	"syscall"
	"time"

	"tailscale.com/envknob"
	"tailscale.com/ipn"
	"tailscale.com/ipn/store/mem"
	"tailscale.com/logtail"
	"tailscale.com/tsnet"
)

const version = "0.1.0-poc"

var stats struct {
	connects, refusedRoutes, refusedHostDials, dialErrors, refusedResolvers atomic.Int64
}

type proxy struct {
	policy   hostDialPolicy
	workDir  string
	stateDir string

	mu      sync.Mutex
	srv     *tsnet.Server
	lastErr string
}

type upRequest struct {
	AuthKey    string   `json:"auth_key"`
	Hostname   string   `json:"hostname"`
	Tags       []string `json:"tags"`
	Ephemeral  bool     `json:"ephemeral"`
	ControlURL string   `json:"control_url"`
}

func main() {
	if len(os.Args) > 1 && os.Args[1] == "forward" {
		forwardMain(os.Args[2:])
		return
	}
	sock := flag.String("socket", "", "Unix socket path (required)")
	hostDial := flag.String("host-dial", "external-only", "external-only|allow-private|allow-all")
	noLogs := flag.Bool("no-logs", false, "disable log upload to Tailscale")
	workDir := flag.String("dir", "", "private work dir (default: next to the socket)")
	stateDir := flag.String("state-dir", "", "persistent node state; empty = in-memory")
	flag.Parse()
	if *sock == "" {
		log.Fatal("--socket is required")
	}
	pol, err := parsePolicy(*hostDial)
	if err != nil {
		log.Fatal(err)
	}
	if *noLogs {
		// tsnet's own logger ignores TS_NO_LOGS_NO_SUPPORT (tsnet.go startLogger),
		// so disable logtail globally as well.
		envknob.SetNoLogsNoSupport()
		logtail.Disable()
	}
	if *workDir == "" {
		*workDir = filepath.Join(filepath.Dir(*sock), "work")
	}
	if err := os.MkdirAll(*workDir, 0o700); err != nil {
		log.Fatal(err)
	}

	p := &proxy{policy: pol, workDir: *workDir, stateDir: *stateDir}

	os.Remove(*sock)
	old := syscall.Umask(0o117) // socket 0660
	ln, err := net.Listen("unix", *sock)
	syscall.Umask(old)
	if err != nil {
		log.Fatal(err)
	}
	log.Printf("mb-tsproxy %s listening on %s, host-dial=%s, no-logs=%v", version, *sock, pol, *noLogs)

	hs := &http.Server{Handler: p, ReadHeaderTimeout: 10 * time.Second}
	go func() {
		ch := make(chan os.Signal, 1)
		signal.Notify(ch, syscall.SIGINT, syscall.SIGTERM)
		<-ch
		p.mu.Lock()
		if p.srv != nil {
			p.srv.Close()
		}
		p.mu.Unlock()
		hs.Close()
	}()
	if err := hs.Serve(ln); err != nil && !errors.Is(err, http.ErrServerClosed) {
		log.Fatal(err)
	}
}

func (p *proxy) ServeHTTP(w http.ResponseWriter, r *http.Request) {
	switch {
	case r.Method == http.MethodConnect:
		p.handleConnect(w, r)
	case r.Method == http.MethodGet && r.URL.Path == "/v1/status":
		p.handleStatus(w, r)
	case r.Method == http.MethodPost && r.URL.Path == "/v1/up":
		p.handleUp(w, r)
	case r.Method == http.MethodGet && r.URL.Path == "/v1/check":
		p.handleCheck(w, r)
	case r.Method == http.MethodGet && r.URL.Path == "/v1/resolve":
		p.handleResolve(w, r)
	case r.Method == http.MethodPost && r.URL.Path == "/v1/logout":
		p.handleLogout(w, r)
	default:
		http.Error(w, "not found", http.StatusNotFound)
	}
}

func writeJSON(w http.ResponseWriter, code int, v any) {
	w.Header().Set("Content-Type", "application/json")
	w.WriteHeader(code)
	json.NewEncoder(w).Encode(v)
}

func (p *proxy) server() *tsnet.Server {
	p.mu.Lock()
	defer p.mu.Unlock()
	return p.srv
}

func (p *proxy) handleUp(w http.ResponseWriter, r *http.Request) {
	var req upRequest
	if err := json.NewDecoder(io.LimitReader(r.Body, 64<<10)).Decode(&req); err != nil {
		http.Error(w, "bad json: "+err.Error(), http.StatusBadRequest)
		return
	}
	if req.AuthKey == "" || req.Hostname == "" {
		http.Error(w, "auth_key and hostname are required", http.StatusBadRequest)
		return
	}
	authKey, err := normalizeAuthKey(req.AuthKey, req.Ephemeral, req.Tags)
	if err != nil {
		http.Error(w, err.Error(), http.StatusBadRequest)
		return
	}
	p.mu.Lock()
	defer p.mu.Unlock()
	if p.srv != nil {
		p.srv.Close()
		p.srv = nil
	}
	s := &tsnet.Server{
		Dir:           p.workDir,
		Hostname:      req.Hostname,
		AuthKey:       authKey,
		Ephemeral:     req.Ephemeral,
		AdvertiseTags: req.Tags,
		ControlURL:    req.ControlURL,
		SystemDial:    p.policy.systemDial,
		UserLogf:      log.Printf,
		Logf:          func(string, ...any) {},
	}
	if p.stateDir == "" {
		s.Store = new(mem.Store)
	} else {
		s.Dir = p.stateDir
	}
	ctx, cancel := context.WithTimeout(r.Context(), 60*time.Second)
	defer cancel()
	if _, err := s.Up(ctx); err != nil {
		s.Close()
		p.lastErr = "up: " + err.Error()
		http.Error(w, p.lastErr, http.StatusBadGateway)
		return
	}
	lc, err := s.LocalClient()
	if err == nil {
		_, err = lc.EditPrefs(ctx, &ipn.MaskedPrefs{
			Prefs:         ipn.Prefs{RouteAll: true, ShieldsUp: !debugShieldsDown, CorpDNS: true},
			RouteAllSet:   true,
			ShieldsUpSet:  true,
			CorpDNSSet:    true,
			ExitNodeIDSet: true,
			ExitNodeIPSet: true,
		})
	}
	if err != nil {
		s.Close()
		p.lastErr = "prefs: " + err.Error()
		http.Error(w, p.lastErr, http.StatusBadGateway)
		return
	}
	p.srv = s
	p.lastErr = ""
	writeJSON(w, http.StatusOK, map[string]string{"result": "up"})
}

func (p *proxy) handleLogout(w http.ResponseWriter, r *http.Request) {
	p.mu.Lock()
	defer p.mu.Unlock()
	if p.srv == nil {
		writeJSON(w, http.StatusOK, map[string]string{"result": "not running"})
		return
	}
	if lc, err := p.srv.LocalClient(); err == nil {
		lc.Logout(r.Context())
	}
	p.srv.Close()
	p.srv = nil
	writeJSON(w, http.StatusOK, map[string]string{"result": "logged out"})
}

type peerOut struct {
	HostName     string   `json:"hostname"`
	DNSName      string   `json:"dns_name"`
	TailscaleIPs []string `json:"tailscale_ips"`
	AllowedIPs   []string `json:"allowed_ips"`
	Tags         []string `json:"tags,omitempty"`
	Online       bool     `json:"online"`
}

type statusOut struct {
	Version       string    `json:"version"`
	HostDial      string    `json:"host_dial"`
	State         string    `json:"state"`
	Tailnet       string    `json:"tailnet,omitempty"`
	Self          *peerOut  `json:"self,omitempty"`
	Preconditions any       `json:"preconditions,omitempty"`
	Peers         []peerOut `json:"peers,omitempty"`
	LastError     string    `json:"last_error,omitempty"`
	Stats         any       `json:"stats"`
}

type preconditions struct {
	Running   bool `json:"running"`
	Tagged    bool `json:"tagged"`
	RouteAll  bool `json:"route_all"`
	ShieldsUp bool `json:"shields_up"`
	NoExit    bool `json:"no_exit_node"`
}

func (c preconditions) ok() bool {
	return c.Running && (c.Tagged || debugAllowUntagged) && c.RouteAll && (c.ShieldsUp || debugShieldsDown) && c.NoExit
}

// POC-only knobs to test the backstops in isolation. Never in a real build.
var (
	debugSkipRouteCheck = os.Getenv("MB_TSPROXY_DEBUG_SKIP_ROUTE_CHECK") == "1"
	debugShieldsDown    = os.Getenv("MB_TSPROXY_DEBUG_SHIELDS_DOWN") == "1"
	debugAllowUntagged  = os.Getenv("MB_TSPROXY_DEBUG_ALLOW_UNTAGGED") == "1"
	debugUntaggedUp     = os.Getenv("MB_TSPROXY_DEBUG_UNTAGGED_UP") == "1" // lets /v1/up run without tags, to test the CONNECT refusal
)

func (p *proxy) check(ctx context.Context, s *tsnet.Server) (preconditions, *statusOut, error) {
	var pc preconditions
	lc, err := s.LocalClient()
	if err != nil {
		return pc, nil, err
	}
	st, err := lc.Status(ctx)
	if err != nil {
		return pc, nil, err
	}
	prefs, err := lc.GetPrefs(ctx)
	if err != nil {
		return pc, nil, err
	}
	pc = preconditions{
		Running:   st.BackendState == ipn.Running.String(),
		Tagged:    st.Self != nil && st.Self.Tags != nil && st.Self.Tags.Len() > 0,
		RouteAll:  prefs.RouteAll,
		ShieldsUp: prefs.ShieldsUp,
		NoExit:    prefs.ExitNodeID == "" && !prefs.ExitNodeIP.IsValid(),
	}
	out := &statusOut{State: st.BackendState}
	if st.CurrentTailnet != nil {
		out.Tailnet = st.CurrentTailnet.Name
	}
	toOut := func(hn, dns string, tips []netip.Addr, allowed []netip.Prefix, online bool) peerOut {
		po := peerOut{HostName: hn, DNSName: dns, Online: online}
		for _, a := range tips {
			po.TailscaleIPs = append(po.TailscaleIPs, a.String())
		}
		for _, a := range allowed {
			po.AllowedIPs = append(po.AllowedIPs, a.String())
		}
		return po
	}
	if st.Self != nil {
		so := toOut(st.Self.HostName, st.Self.DNSName, st.Self.TailscaleIPs, nil, true)
		if st.Self.Tags != nil {
			so.Tags = st.Self.Tags.AsSlice()
		}
		out.Self = &so
	}
	for _, ps := range st.Peer {
		var allowed []netip.Prefix
		if ps.AllowedIPs != nil {
			allowed = ps.AllowedIPs.AsSlice()
		}
		out.Peers = append(out.Peers, toOut(ps.HostName, ps.DNSName, ps.TailscaleIPs, allowed, ps.Online))
	}
	return pc, out, nil
}

func (p *proxy) handleStatus(w http.ResponseWriter, r *http.Request) {
	base := statusOut{Version: version, HostDial: string(p.policy), State: "NoState"}
	base.Stats = map[string]int64{
		"connects": stats.connects.Load(), "refused_routes": stats.refusedRoutes.Load(),
		"refused_host_dials": stats.refusedHostDials.Load(), "dial_errors": stats.dialErrors.Load(),
		"refused_resolvers": stats.refusedResolvers.Load(),
	}
	p.mu.Lock()
	s, lastErr := p.srv, p.lastErr
	p.mu.Unlock()
	base.LastError = lastErr
	if s == nil {
		base.State = "NeedsLogin"
		writeJSON(w, http.StatusOK, base)
		return
	}
	pc, out, err := p.check(r.Context(), s)
	if err != nil {
		base.LastError = err.Error()
		writeJSON(w, http.StatusOK, base)
		return
	}
	out.Version, out.HostDial, out.Stats, out.LastError = base.Version, base.HostDial, base.Stats, lastErr
	out.Preconditions = pc
	writeJSON(w, http.StatusOK, out)
}

var (
	quad100v4 = netip.MustParseAddr("100.100.100.100")
	quad100v6 = netip.MustParseAddr("fd7a:115c:a1e0::53")
)

// routeAllowed reports whether dst is inside some peer's AllowedIPs, excluding
// this node's own IPs, Quad100 and default routes. Read live, at dial time.
func (p *proxy) routeAllowed(ctx context.Context, s *tsnet.Server, dst netip.Addr) (bool, string) {
	lc, err := s.LocalClient()
	if err != nil {
		return false, err.Error()
	}
	st, err := lc.Status(ctx)
	if err != nil {
		return false, err.Error()
	}
	if dst == quad100v4 || dst == quad100v6 {
		return false, "Quad100"
	}
	if st.Self != nil {
		for _, a := range st.Self.TailscaleIPs {
			if a == dst {
				return false, "own Tailscale IP"
			}
		}
	}
	for _, ps := range st.Peer {
		if ps.AllowedIPs == nil {
			continue
		}
		for _, pfx := range ps.AllowedIPs.All() {
			if pfx.Bits() == 0 {
				continue
			}
			if pfx.Contains(dst) {
				return true, ps.HostName
			}
		}
	}
	return false, "not in any peer's AllowedIPs"
}

func (p *proxy) handleConnect(w http.ResponseWriter, r *http.Request) {
	dst, err := netip.ParseAddrPort(r.Host)
	if err != nil {
		http.Error(w, "CONNECT needs an IP literal ip:port: "+err.Error(), http.StatusBadRequest)
		return
	}
	dst = netip.AddrPortFrom(dst.Addr().Unmap(), dst.Port())
	s := p.server()
	if s == nil {
		http.Error(w, "tailscale-not-running", http.StatusServiceUnavailable)
		return
	}
	ctx, cancel := context.WithTimeout(r.Context(), 20*time.Second)
	defer cancel()
	pc, _, err := p.check(ctx, s)
	if err != nil || !pc.ok() {
		http.Error(w, fmt.Sprintf("tailscale-unsafe-config %+v %v", pc, err), http.StatusServiceUnavailable)
		return
	}
	if ok, why := p.routeAllowed(ctx, s, dst.Addr()); !ok && !debugSkipRouteCheck {
		stats.refusedRoutes.Add(1)
		log.Printf("connect: refused %s: %s", dst, why)
		http.Error(w, "tailscale-host-not-in-tailnet: "+why, http.StatusForbidden)
		return
	}
	up, err := s.Dial(ctx, "tcp", dst.String())
	if err != nil {
		stats.dialErrors.Add(1)
		log.Printf("connect: dial %s: %v", dst, err)
		http.Error(w, "tailscale-dial-failed: "+err.Error(), http.StatusBadGateway)
		return
	}
	hj, ok := w.(http.Hijacker)
	if !ok {
		up.Close()
		http.Error(w, "no hijack", http.StatusInternalServerError)
		return
	}
	down, buf, err := hj.Hijack()
	if err != nil {
		up.Close()
		return
	}
	stats.connects.Add(1)
	down.Write([]byte("HTTP/1.1 200 OK\r\n\r\n"))
	go func() {
		if buf.Reader.Buffered() > 0 {
			io.CopyN(up, buf, int64(buf.Reader.Buffered()))
		}
		io.Copy(up, down)
		if cw, ok := up.(interface{ CloseWrite() error }); ok {
			cw.CloseWrite()
		}
	}()
	io.Copy(down, up)
	down.Close()
	up.Close()
}

// normalizeAuthKey refuses any "?attr" suffix the caller put on an OAuth client
// secret and sets the attributes itself. tsnet passes the suffix to its OAuth
// code, and "baseURL=" there sends the secret, over the host network and
// outside SystemDial, to whatever URL the suffix names.
func normalizeAuthKey(k string, ephemeral bool, tags []string) (string, error) {
	if strings.ContainsAny(k, "?&# \t\r\n") {
		return "", errors.New("auth_key must not carry attributes")
	}
	if len(tags) == 0 && !debugUntaggedUp {
		return "", errors.New("tags are required (the node must be tagged)")
	}
	if strings.HasPrefix(k, "tskey-client-") {
		return fmt.Sprintf("%s?ephemeral=%t&preauthorized=true", k, ephemeral), nil
	}
	return k, nil
}

// GET /v1/check?dst=ip: the preconditions and route check CONNECT would apply, without dialing. The JVM calls it
// before opening a forwarder, because a refused CONNECT can only reach the JDBC driver as a closed socket.
func (p *proxy) handleCheck(w http.ResponseWriter, r *http.Request) {
	dst, err := netip.ParseAddr(r.URL.Query().Get("dst"))
	if err != nil {
		writeJSON(w, http.StatusBadRequest, map[string]string{"error": "dst must be an IP literal"})
		return
	}
	s := p.server()
	if s == nil {
		writeJSON(w, http.StatusServiceUnavailable, map[string]string{"error": "tailscale-not-running"})
		return
	}
	ctx, cancel := context.WithTimeout(r.Context(), 10*time.Second)
	defer cancel()
	pc, _, err := p.check(ctx, s)
	if err != nil || !pc.ok() {
		writeJSON(w, http.StatusServiceUnavailable, map[string]any{"error": "tailscale-unsafe-config", "preconditions": pc})
		return
	}
	ok, why := p.routeAllowed(ctx, s, dst.Unmap())
	if !ok {
		writeJSON(w, http.StatusForbidden, map[string]string{"error": "tailscale-host-not-in-tailnet", "reason": why})
		return
	}
	writeJSON(w, http.StatusOK, map[string]string{"via": why})
}
