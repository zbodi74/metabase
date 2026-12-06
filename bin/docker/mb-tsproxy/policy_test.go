package main

import (
	"context"
	"net/netip"
	"strings"
	"testing"
)

func TestPolicy(t *testing.T) {
	cases := []struct {
		ip                  string
		ext, private, allow bool
	}{
		{"1.1.1.1", true, true, true},
		{"2606:4700:4700::1111", true, true, true},
		{"10.1.2.3", false, true, true},
		{"172.20.0.5", false, true, true},
		{"192.168.1.1", false, true, true},
		{"100.64.0.1", false, true, true},
		{"fd00::1", false, true, true},
		{"127.0.0.1", false, false, true},
		{"::1", false, false, true},
		{"169.254.169.254", false, false, true},
		{"fe80::1", false, false, true},
		{"::ffff:10.0.0.1", false, true, true},
		{"::ffff:169.254.169.254", false, false, true},
		{"0.0.0.0", false, false, true},
		{"224.0.0.1", false, false, true},
		{"198.18.0.1", false, false, true},
	}
	for _, c := range cases {
		a := netip.MustParseAddr(c.ip)
		if got := policyExternalOnly.allows(a); got != c.ext {
			t.Errorf("external-only %s = %v, want %v", c.ip, got, c.ext)
		}
		if got := policyAllowPrivate.allows(a); got != c.private {
			t.Errorf("allow-private %s = %v, want %v", c.ip, got, c.private)
		}
		if got := policyAllowAll.allows(a); got != c.allow {
			t.Errorf("allow-all %s = %v, want %v", c.ip, got, c.allow)
		}
	}
}

func TestSystemDialRefusesHostnamesResolvingInternal(t *testing.T) {
	_, err := policyExternalOnly.systemDial(context.Background(), "tcp", "localhost:5432")
	if err == nil || !strings.Contains(err.Error(), "refused") {
		t.Fatalf("want policy refusal, got %v", err)
	}
	_, err = policyExternalOnly.systemDial(context.Background(), "tcp", "169.254.169.254:80")
	if err == nil || !strings.Contains(err.Error(), "refused") {
		t.Fatalf("want policy refusal, got %v", err)
	}
}

func TestNormalizeAuthKey(t *testing.T) {
	tags := []string{"tag:metabase"}
	if _, err := normalizeAuthKey("tskey-client-abc?baseURL=http://10.0.0.1", false, tags); err == nil {
		t.Error("attribute suffix accepted")
	}
	if _, err := normalizeAuthKey("tskey-client-abc", false, nil); err == nil {
		t.Error("no tags accepted")
	}
	if got, _ := normalizeAuthKey("tskey-client-abc", true, tags); got != "tskey-client-abc?ephemeral=true&preauthorized=true" {
		t.Errorf("got %q", got)
	}
	if got, _ := normalizeAuthKey("tskey-auth-abc", true, tags); got != "tskey-auth-abc" {
		t.Errorf("got %q", got)
	}
}

func TestResolverAddr(t *testing.T) {
	for in, want := range map[string]string{"10.0.0.53": "10.0.0.53:53", "10.0.0.53:5353": "10.0.0.53:5353", "https://dns.example/dns-query": "", "dns.example": ""} {
		ap, err := resolverAddr(in)
		if want == "" {
			if err == nil {
				t.Errorf("%s accepted", in)
			}
			continue
		}
		if err != nil || ap.String() != want {
			t.Errorf("%s: %v %v", in, ap, err)
		}
	}
}
