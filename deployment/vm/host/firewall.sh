#!/usr/bin/env bash
# Host firewall for Dark Classic on one VM. Run at boot (classic-firewall.service), BEFORE docker starts
# containers, and again after docker starts (docker recreates its chains but leaves DOCKER-USER alone).
#
# Recreates what the GKE NetworkPolicies + tunnel2 did:
#  1. No container may reach the GCE metadata server (2020-04-27 incident: user code stole creds).
#  2. tunnel2 (the only path user code has to the network) may reach the public internet and the
#     VM's own public IP on 80/443 only. It may NOT reach private ranges, other containers,
#     the DB, or any other host port.
#  3. Containers may not open new connections to the host itself (sshd etc.).
set -euo pipefail

TUNNEL_IPS="172.30.1.2 172.30.2.2"          # pinned in compose.yml
DOCKER_NETS="172.16.0.0/12"                  # all compose networks live in here
PRIVATE="10.0.0.0/8 172.16.0.0/12 192.168.0.0/16 127.0.0.0/8 169.254.0.0/16 100.64.0.0/10"
# The server's public IP. On GCE it's read from the metadata server; elsewhere set PUBLIC_IP
# (e.g. in classic-firewall.service: Environment=PUBLIC_IP=203.0.113.7).
PUBLIC_IP="${PUBLIC_IP:-$(curl -fsS --max-time 3 -H 'Metadata-Flavor: Google' \
  http://169.254.169.254/computeMetadata/v1/instance/network-interfaces/0/access-configs/0/external-ip || true)}"
if [[ -z "$PUBLIC_IP" ]]; then echo "set PUBLIC_IP (not on GCE)" >&2; exit 1; fi

# Traffic between two containers on the same Docker network is bridged, and skips iptables
# unless br_netfilter is on (Debian doesn't load it). Without it, tunnel2 could reach the servers
# that share the tunnel network with it (e.g. apiserver:9001): the private-range rules below
# never saw that traffic. Found by vm-smoke.sh on staging, Dec 11.
modprobe br_netfilter
echo 1 > /proc/sys/net/bridge/bridge-nf-call-iptables

iptables -N DOCKER-USER 2>/dev/null || true
iptables -F DOCKER-USER

# replies to connections that were allowed are always fine
iptables -A DOCKER-USER -m conntrack --ctstate ESTABLISHED,RELATED -j RETURN

# 1. metadata server: nobody
iptables -A DOCKER-USER -d 169.254.169.254 -j REJECT

# 2. tunnel2
for ip in $TUNNEL_IPS; do
  # hairpin to our own front door is allowed (user code calling *.builtwithdark.com / custom domains)
  iptables -A DOCKER-USER -s "$ip" -d "$PUBLIC_IP" -p tcp -m multiport --dports 80,443 -j RETURN
  iptables -A DOCKER-USER -s "$ip" -d "$PUBLIC_IP" -j REJECT
  for net in $PRIVATE; do
    iptables -A DOCKER-USER -s "$ip" -d "$net" -j REJECT
  done
done

iptables -A DOCKER-USER -j RETURN

# 3. containers -> host: only established replies (docker's embedded DNS is inside each container)
iptables -N CLASSIC-INPUT 2>/dev/null || true
iptables -F CLASSIC-INPUT
iptables -A CLASSIC-INPUT -m conntrack --ctstate ESTABLISHED,RELATED -j RETURN
iptables -A CLASSIC-INPUT -s "$DOCKER_NETS" -j REJECT
iptables -C INPUT -j CLASSIC-INPUT 2>/dev/null || iptables -I INPUT 1 -j CLASSIC-INPUT

echo "classic firewall applied (public IP $PUBLIC_IP)"
