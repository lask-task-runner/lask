# k3d, with the Docker CLI it drives the host's daemon through.
FROM docker:29.10.2-cli-alpine3.25@sha256:7033d6e9290fd5ef08d3844decb87257ec87670a62865d5be57f8fa10bbb3a08

ARG TARGETARCH
ARG K3D_VERSION=v5.9.0

# The checksums are those of the release's checksums.txt.
RUN set -eu; \
    case "$TARGETARCH" in \
      amd64) sum=06d8f25bc3a971c4eb29e0ff08429b180402db0f4dec838c9eac427e296800a0 ;; \
      arm64) sum=03cde5cf23e6e8e67de5a039ecf26e5b85aca82fba3e5d13dadf904cd218a250 ;; \
      *) echo "unsupported architecture: $TARGETARCH" >&2; exit 1 ;; \
    esac; \
    wget -qO /usr/local/bin/k3d "https://github.com/k3d-io/k3d/releases/download/${K3D_VERSION}/k3d-linux-${TARGETARCH}"; \
    echo "$sum  /usr/local/bin/k3d" | sha256sum -c -; \
    chmod +x /usr/local/bin/k3d
