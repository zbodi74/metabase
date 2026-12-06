package main

import (
	"bufio"
	"flag"
	"io"
	"log"
	"net"
	"net/http"
	"strings"
)

// forward mimics the JVM forwarder (design 7.5): a loopback listener that
// opens one CONNECT over the proxy's Unix socket per accepted connection.
func forwardMain(args []string) {
	fs := flag.NewFlagSet("forward", flag.ExitOnError)
	sock := fs.String("socket", "", "proxy Unix socket")
	listen := fs.String("listen", "127.0.0.1:0", "loopback listen address")
	to := fs.String("to", "", "destination ip:port")
	fs.Parse(args)
	ln, err := net.Listen("tcp", *listen)
	if err != nil {
		log.Fatal(err)
	}
	log.Printf("forward: %s -> CONNECT %s via %s", ln.Addr(), *to, *sock)
	for {
		c, err := ln.Accept()
		if err != nil {
			log.Fatal(err)
		}
		go func() {
			defer c.Close()
			u, err := net.Dial("unix", *sock)
			if err != nil {
				log.Print(err)
				return
			}
			defer u.Close()
			io.WriteString(u, "CONNECT "+*to+" HTTP/1.1\r\nHost: "+*to+"\r\n\r\n")
			br := bufio.NewReader(u)
			resp, err := http.ReadResponse(br, &http.Request{Method: http.MethodConnect})
			if err != nil {
				log.Print(err)
				return
			}
			if resp.StatusCode != 200 {
				b, _ := io.ReadAll(resp.Body)
				log.Printf("forward: CONNECT %s: %s %s", *to, resp.Status, strings.TrimSpace(string(b)))
				return
			}
			go func() { io.Copy(u, c) }()
			io.Copy(c, br)
		}()
	}
}
