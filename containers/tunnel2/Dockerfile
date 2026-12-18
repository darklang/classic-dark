FROM ubuntu:24.04

# The SOCKS5 proxy all of user code's outgoing HTTP goes through (the servers' HttpClient uses it:
# DARK_CONFIG_HTTPCLIENT_TUNNEL_PROXY_URL). It resolves names itself, so user code never needs
# DNS or a route of its own. Where it may connect is limited outside the container, by
# deployment/vm/host/firewall.sh (public internet only: no metadata server, private ranges or host
# ports other than 80/443), or, self-hosted, by tunnel2-isolated inside the container.
#
# microsocks, as an unprivileged user. (It used to be sshd plus `ssh -D`, which needed root.)
# It logs one line per connection (client and destination), which is useful for abuse reports.
# curl is for the health check and test.sh.
RUN DEBIAN_FRONTEND=noninteractive apt-get update \
    && DEBIAN_FRONTEND=noninteractive apt-get install -y --no-install-recommends \
         microsocks curl ca-certificates iptables iproute2 \
    && rm -rf /var/lib/apt/lists/* \
    && useradd --system --no-create-home --shell /usr/sbin/nologin tunnel

COPY containers/tunnel2/test.sh /test.sh
# Self-hosted installs run this instead (as root, to set its own firewall first): see the file.
COPY containers/tunnel2/isolated /usr/local/bin/tunnel2-isolated

USER tunnel
EXPOSE 1080/tcp
CMD ["microsocks", "-i", "0.0.0.0", "-p", "1080"]
