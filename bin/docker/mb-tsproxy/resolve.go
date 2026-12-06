package main

// GET /v1/resolve?name=… : resolve a name through the tailnet's DNS only.
//
// Sources, in order: MagicDNS (peer names from Status, plus the tailnet's
// extra records), then the longest-matching split-DNS route, then the tailnet's
// global resolvers. A resolver is used only if its IP is inside some peer's
// AllowedIPs (the same check as CONNECT), and it is reached with s.Dial over
// TCP, so the query never touches the host network. DoH resolvers and
// resolvers outside the tailnet are refused. There is no fallback to the
// host's resolver: the JVM decides that, under warehouse-allowed-networks.

import (
	"context"
	"errors"
	"log"
	"net"
	"net/http"
	"net/netip"
	"sort"
	"strings"
	"time"

	"tailscale.com/tailcfg"
	"tailscale.com/tsnet"
	"tailscale.com/types/dnstype"
)

type resolveOut struct {
	Name     string   `json:"name"`
	Addrs    []string `json:"addrs,omitempty"`
	Source   string   `json:"source,omitempty"`
	Resolver string   `json:"resolver,omitempty"`
	Error    string   `json:"error,omitempty"`
}

func normName(n string) string { return strings.TrimSuffix(strings.ToLower(strings.TrimSpace(n)), ".") }

// dnsConfig reads the tailnet DNS config from the current netmap.
func dnsConfig(ctx context.Context, s *tsnet.Server) (*tailcfg.DNSConfig, error) {
	lc, err := s.LocalClient()
	if err != nil {
		return nil, err
	}
	return lc.DNSConfig(ctx)
}

func (p *proxy) handleResolve(w http.ResponseWriter, r *http.Request) {
	name := normName(r.URL.Query().Get("name"))
	out := resolveOut{Name: name}
	if name == "" || strings.ContainsAny(name, " /") {
		out.Error = "bad-name"
		writeJSON(w, http.StatusBadRequest, out)
		return
	}
	if _, err := netip.ParseAddr(name); err == nil {
		out.Error = "ip-literal"
		writeJSON(w, http.StatusBadRequest, out)
		return
	}
	s := p.server()
	if s == nil {
		out.Error = "tailscale-not-running"
		writeJSON(w, http.StatusServiceUnavailable, out)
		return
	}
	ctx, cancel := context.WithTimeout(r.Context(), 15*time.Second)
	defer cancel()
	if pc, _, err := p.check(ctx, s); err != nil || !pc.ok() {
		out.Error = "tailscale-unsafe-config"
		writeJSON(w, http.StatusServiceUnavailable, out)
		return
	}
	code := p.resolve(ctx, s, name, &out)
	if out.Error != "" {
		log.Printf("resolve: %s: %s", name, out.Error)
	}
	writeJSON(w, code, out)
}

func (p *proxy) resolve(ctx context.Context, s *tsnet.Server, name string, out *resolveOut) int {
	lc, err := s.LocalClient()
	if err != nil {
		out.Error = err.Error()
		return http.StatusServiceUnavailable
	}
	st, err := lc.Status(ctx)
	if err != nil {
		out.Error = err.Error()
		return http.StatusServiceUnavailable
	}
	cfg, err := dnsConfig(ctx, s)
	if err != nil {
		out.Error = "no-netmap: " + err.Error()
		return http.StatusServiceUnavailable
	}

	// 1. MagicDNS: peers by FQDN or bare hostname, then extra records.
	if cfg.Proxied {
		for _, ps := range st.Peer {
			fq := normName(ps.DNSName)
			if fq == "" {
				continue
			}
			if name == fq || name == strings.SplitN(fq, ".", 2)[0] {
				for _, a := range ps.TailscaleIPs {
					out.Addrs = append(out.Addrs, a.String())
				}
				out.Source = "magicdns"
				return http.StatusOK
			}
		}
		for _, rec := range cfg.ExtraRecords {
			if normName(rec.Name) == name && (rec.Type == "" || rec.Type == "A" || rec.Type == "AAAA") {
				out.Addrs = append(out.Addrs, rec.Value)
				out.Source = "magicdns-extra-record"
			}
		}
		if len(out.Addrs) > 0 {
			return http.StatusOK
		}
	}

	// 2. Split DNS: longest matching suffix.
	var suffixes []string
	for sfx := range cfg.Routes {
		suffixes = append(suffixes, normName(sfx))
	}
	sort.Slice(suffixes, func(i, j int) bool { return len(suffixes[i]) > len(suffixes[j]) })
	var resolvers []*dnstype.Resolver
	for _, sfx := range suffixes {
		if name == sfx || strings.HasSuffix(name, "."+sfx) {
			resolvers = cfg.Routes[sfx+"."]
			if resolvers == nil {
				resolvers = cfg.Routes[sfx]
			}
			out.Source = "split:" + sfx
			if len(resolvers) == 0 {
				// A route with no resolvers means "MagicDNS only" (e.g. ts.net).
				out.Error = "name-not-found"
				return http.StatusNotFound
			}
			break
		}
	}
	// 3. Global tailnet resolvers ("override local DNS").
	if out.Source == "" && len(cfg.Resolvers) > 0 {
		resolvers = cfg.Resolvers
		out.Source = "global"
	}
	if out.Source == "" {
		out.Error = "name-not-in-tailnet-dns"
		return http.StatusNotFound
	}

	var refused []string
	for _, res := range resolvers {
		ap, err := resolverAddr(res.Addr)
		if err != nil {
			refused = append(refused, res.Addr+" ("+err.Error()+")")
			continue
		}
		if ok, why := p.routeAllowed(ctx, s, ap.Addr()); !ok {
			stats.refusedResolvers.Add(1)
			refused = append(refused, ap.String()+" ("+why+")")
			continue
		}
		addrs, err := lookupVia(ctx, s, ap, name)
		if err != nil {
			refused = append(refused, ap.String()+" ("+err.Error()+")")
			continue
		}
		out.Resolver = ap.String()
		out.Addrs = addrs
		return http.StatusOK
	}
	out.Error = "no-usable-tailnet-resolver: " + strings.Join(refused, "; ")
	return http.StatusForbidden
}

// resolverAddr accepts "ip" or "ip:port"; DoH URLs and hostnames are refused.
func resolverAddr(a string) (netip.AddrPort, error) {
	if ip, err := netip.ParseAddr(a); err == nil {
		return netip.AddrPortFrom(ip.Unmap(), 53), nil
	}
	if ap, err := netip.ParseAddrPort(a); err == nil {
		return netip.AddrPortFrom(ap.Addr().Unmap(), ap.Port()), nil
	}
	return netip.AddrPort{}, errors.New("not an IP resolver")
}

// lookupVia queries one resolver over TCP through the tailnet.
func lookupVia(ctx context.Context, s *tsnet.Server, ap netip.AddrPort, name string) ([]string, error) {
	res := &net.Resolver{
		PreferGo: true,
		Dial: func(ctx context.Context, _, _ string) (net.Conn, error) {
			return s.Dial(ctx, "tcp", ap.String())
		},
	}
	ips, err := res.LookupNetIP(ctx, "ip", name+".")
	if err != nil {
		return nil, err
	}
	var out []string
	for _, ip := range ips {
		out = append(out, ip.Unmap().String())
	}
	return out, nil
}
