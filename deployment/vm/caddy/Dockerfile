# Caddy with the Google Cloud DNS plugin, for DNS-01 wildcard certificates
# (*.builtwithdark.com, *.darkcustomdomain.com, *.darksa.com, ...).
FROM caddy:2.11.8-builder AS builder
RUN xcaddy build --with github.com/caddy-dns/googleclouddns
FROM caddy:2.11.8
COPY --from=builder /usr/bin/caddy /usr/bin/caddy
