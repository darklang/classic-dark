"""Caddy on-demand TLS "ask" endpoint.

GET /check?domain=<host>  ->  200 if <host> is in custom_domains, or (when APPS_HOST / ASSETS_HOST are set) is <canvas>.APPS_HOST or <canvas>.ASSETS_HOST for an existing canvas; else 404.
Stops anyone from making Caddy request Let's Encrypt certs for arbitrary hostnames.
Approvals are cached briefly; refusals aren't, so a new canvas works right away.
"""
import os
import time
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from urllib.parse import parse_qs, urlparse

import psycopg

CACHE: dict[str, float] = {}
TTL = 300
APPS_HOST = os.environ.get("APPS_HOST", "").lower()
ASSETS_HOST = os.environ.get("ASSETS_HOST", "").lower()  # customers' static assets


def allowed(host: str) -> bool:
    now = time.time()
    if now - CACHE.get(host, 0) < TTL:
        return True
    query, arg = "SELECT 1 FROM custom_domains WHERE host = %s", host
    if APPS_HOST and host == APPS_HOST:
        return True
    for parent in (APPS_HOST, ASSETS_HOST):
        if parent and host.endswith("." + parent):
            query, arg = "SELECT 1 FROM canvases WHERE name = %s", host[: -len(parent) - 1]
    with psycopg.connect(connect_timeout=5) as conn:  # PG* env vars
        ok = conn.execute(query, (arg,)).fetchone() is not None
    if ok:
        CACHE[host] = now
    return ok


class Handler(BaseHTTPRequestHandler):
    def do_GET(self):
        url = urlparse(self.path)
        if url.path == "/healthz":
            return self._reply(200, "ok")
        if url.path != "/check":
            return self._reply(404, "not found")
        host = (parse_qs(url.query).get("domain") or [""])[0].strip().lower().rstrip(".")
        try:
            ok = bool(host) and allowed(host)
        except Exception as e:  # DB down: refuse (Caddy retries later)
            return self._reply(503, f"error: {e}")
        return self._reply(200 if ok else 404, "yes" if ok else "no")

    def _reply(self, code, body):
        self.send_response(code)
        self.send_header("Content-Type", "text/plain")
        self.end_headers()
        self.wfile.write(body.encode())

    def log_message(self, fmt, *args):
        print("domaincheck:", fmt % args, flush=True)


if __name__ == "__main__":
    ThreadingHTTPServer(("0.0.0.0", 8080), Handler).serve_forever()
