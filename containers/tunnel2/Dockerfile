FROM ubuntu:24.04

# CLEANUP don't run as root
USER root

RUN DEBIAN_FRONTEND=noninteractive \
    apt-get update && \
    DEBIAN_FRONTEND=noninteractive \
    apt-get install \
      -y \
      --no-install-recommends \
      curl \
      ssh \
      ca-certificates

RUN mkdir /run/sshd
RUN adduser --disabled-password --gecos '' tunnel \
    # no password, but not locked: sshd (without PAM) refuses key logins to locked accounts
    && usermod -p '*' tunnel

COPY containers/tunnel2/tunnel2-daemon /usr/local/bin/tunnel2-daemon
COPY containers/tunnel2/test.sh /test.sh

EXPOSE 1080/tcp
CMD /usr/local/bin/tunnel2-daemon
