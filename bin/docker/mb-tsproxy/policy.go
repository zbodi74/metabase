package main

import (
	"context"
	"fmt"
	"log"
	"net"
	"net/netip"
	"time"
)

// hostDialPolicy mirrors Metabase's warehouse-allowed-networks
// (src/metabase/util/http.clj, address-allowed-for-network-policy?).
type hostDialPolicy string

const (
	policyExternalOnly hostDialPolicy = "external-only"
	policyAllowPrivate hostDialPolicy = "allow-private"
	policyAllowAll     hostDialPolicy = "allow-all"
)

func parsePolicy(s string) (hostDialPolicy, error) {
	switch p := hostDialPolicy(s); p {
	case policyExternalOnly, policyAllowPrivate, policyAllowAll:
		return p, nil
	}
	return "", fmt.Errorf("unknown --host-dial %q (external-only|allow-private|allow-all)", s)
}

func mustPrefixes(ss ...string) []netip.Prefix {
	out := make([]netip.Prefix, len(ss))
	for i, s := range ss {
		out[i] = netip.MustParsePrefix(s)
	}
	return out
}

// Private: RFC 1918, IPv6 ULA, CGNAT (allowed under allow-private, like Metabase).
var privatePrefixes = mustPrefixes("10.0.0.0/8", "172.16.0.0/12", "192.168.0.0/16", "fc00::/7", "100.64.0.0/10")

// Never public: loopback, link-local (incl. 169.254.169.254), unspecified,
// multicast, and IANA special-purpose blocks that aren't globally reachable.
var nonPublicPrefixes = mustPrefixes(
	"0.0.0.0/8", "127.0.0.0/8", "169.254.0.0/16", "192.0.0.0/24", "192.0.2.0/24",
	"198.18.0.0/15", "198.51.100.0/24", "203.0.113.0/24", "224.0.0.0/4", "240.0.0.0/4",
	"::/128", "::1/128", "fe80::/10", "ff00::/8", "64:ff9b:1::/48", "100::/64", "2001:db8::/32",
)

func inAny(a netip.Addr, ps []netip.Prefix) bool {
	for _, p := range ps {
		if p.Contains(a) {
			return true
		}
	}
	return false
}

func isPublic(a netip.Addr) bool {
	a = a.Unmap()
	if inAny(a, privatePrefixes) || inAny(a, nonPublicPrefixes) {
		return false
	}
	if a.Is6() && !netip.MustParsePrefix("2000::/3").Contains(a) {
		return false
	}
	return a.IsGlobalUnicast()
}

func (p hostDialPolicy) allows(a netip.Addr) bool {
	a = a.Unmap()
	switch p {
	case policyAllowAll:
		return true
	case policyAllowPrivate:
		return isPublic(a) || (inAny(a, privatePrefixes) && !a.IsLoopback() && !a.IsLinkLocalUnicast())
	default:
		return isPublic(a)
	}
}

// systemDial is installed as tsnet.Server.SystemDial. tsnet uses it for every
// host-network dial except DERP and WireGuard: control plane, and the fallback
// for user dials to destinations outside the tailnet's routes.
func (p hostDialPolicy) systemDial(ctx context.Context, network, addr string) (net.Conn, error) {
	host, port, err := net.SplitHostPort(addr)
	if err != nil {
		return nil, err
	}
	var ips []netip.Addr
	if ip, err := netip.ParseAddr(host); err == nil {
		ips = []netip.Addr{ip}
	} else {
		ips, err = net.DefaultResolver.LookupNetIP(ctx, "ip", host)
		if err != nil {
			return nil, err
		}
	}
	d := net.Dialer{Timeout: 15 * time.Second}
	var lastErr error = fmt.Errorf("host-dial policy %s refused %s (resolved %v)", p, addr, ips)
	for _, ip := range ips {
		if !p.allows(ip) {
			log.Printf("policy: refused host dial %s %s -> %s", network, addr, ip)
			stats.refusedHostDials.Add(1)
			continue
		}
		c, err := d.DialContext(ctx, network, netip.AddrPortFrom(ip, mustPort(port)).String())
		if err == nil {
			return c, nil
		}
		lastErr = err
	}
	return nil, lastErr
}

func mustPort(s string) uint16 {
	var n uint16
	fmt.Sscanf(s, "%d", &n)
	return n
}
