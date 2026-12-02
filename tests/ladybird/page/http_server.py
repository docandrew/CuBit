#!/usr/bin/env python3
"""HTTP fixture for the ladybird-page headless test (WEB-006 phase d).

Serves the test's pages (tests/ladybird/build/page-disk/pages) on
127.0.0.1:PORT, the guest's 10.0.2.2:PORT (QEMU's user networking), so
that Ladybird on CuBit loads the same page over the network
(RequestServer, netstack) as from the bundle. The Linux-hosted twin loads
it from 127.0.0.1:PORT. Every request is logged; it stops after
TIMEOUT_SECONDS.

    http_server.py PAGES PORT TIMEOUT_SECONDS [--tls TLS_PORT CERT KEY]...

Each --tls serves the same pages over HTTPS on 127.0.0.1:TLS_PORT with that
certificate chain and key (the ladybird-https test: make-pki.sh's leaves).
Its log lines name its port ("ladybird-page https TLS_PORT: ..."); a GET
logged there arrived over a TLS session the client accepted, and a client
that refuses the certificate is logged as a failed handshake.
"""
import functools
import http.server
import ssl
import sys
import threading


class Handler(http.server.SimpleHTTPRequestHandler):
    protocol_version = "HTTP/1.1"

    def log_message(self, format, *args):
        print(f"ladybird-page http: {self.address_string()} {format % args}", flush=True)


class TLSHandler(Handler):
    def log_message(self, format, *args):
        print(f"ladybird-page https {self.server.server_address[1]}: {self.address_string()} {format % args}", flush=True)


class TLSServer(http.server.ThreadingHTTPServer):
    def __init__(self, address, handler, context):
        super().__init__(address, handler)
        self.context = context

    def get_request(self):
        sock, address = super().get_request()
        return self.context.wrap_socket(sock, server_side=True, do_handshake_on_connect=False), address

    def finish_request(self, request, client_address):
        try:
            request.do_handshake()
        except (ssl.SSLError, OSError) as error:
            print(f"ladybird-page https {self.server_address[1]}: {client_address[0]} handshake failed: {error}", flush=True)
            return
        try:
            super().finish_request(request, client_address)
        except (ssl.SSLError, OSError) as error:
            # TLS 1.3: a client refusing the certificate may end the session
            # only after the server's side of the handshake is done.
            print(f"ladybird-page https {self.server_address[1]}: {client_address[0]} ended before a request: {error}", flush=True)


def main(pages, port, timeout_seconds, tls):
    servers = [http.server.ThreadingHTTPServer(("127.0.0.1", port), functools.partial(Handler, directory=pages))]
    print(f"ladybird-page http: serving {pages} on 127.0.0.1:{port}", flush=True)
    for tls_port, certificate, key in tls:
        context = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER)
        context.load_cert_chain(certificate, key)
        servers.append(TLSServer(("127.0.0.1", tls_port), functools.partial(TLSHandler, directory=pages), context))
        print(f"ladybird-page https {tls_port}: serving {pages} with {certificate}", flush=True)
    for server in servers[1:]:
        threading.Thread(target=server.serve_forever, daemon=True).start()
    threading.Timer(timeout_seconds, lambda: [server.shutdown() for server in servers]).start()
    servers[0].serve_forever()


def parse_tls(arguments):
    tls = []
    while arguments:
        if arguments[0] != "--tls" or len(arguments) < 4:
            raise SystemExit("usage: http_server.py PAGES PORT TIMEOUT_SECONDS [--tls TLS_PORT CERT KEY]...")
        tls.append((int(arguments[1]), arguments[2], arguments[3]))
        arguments = arguments[4:]
    return tls


if __name__ == "__main__":
    main(sys.argv[1], int(sys.argv[2]), float(sys.argv[3]), parse_tls(sys.argv[4:]))
