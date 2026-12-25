# The image the docker environment of tasks/shared.lask builds and tests lask in
# (doc/development.md): Debian 13, whose GCC 14 and CMake build the Z3
# lask links (tools/z3/build.sh), with Stack and the GHC that stack.yaml's
# snapshot names. No official haskell image is on a Debian this new.
FROM debian:trixie@sha256:3cda3ca472ce45507a5109c6a3907093e24d9ae67d55954c9a07a45665dafba2

RUN apt-get update \
 && apt-get install -y --no-install-recommends \
      build-essential ca-certificates cmake curl git libffi-dev libgmp-dev \
      libnuma-dev libtinfo-dev netbase pkg-config python3 xz-utils zlib1g-dev \
 && rm -rf /var/lib/apt/lists/*

ARG STACK_VERSION=3.11.1
RUN set -eu; \
    case "$(uname -m)" in \
      x86_64) arch=x86_64 sum=1fda71e657cd8d355625cc66b61b352699279dfee2664c014a392163bd19a952 ;; \
      aarch64) arch=aarch64 sum=1617ae9976a5cd38ad4daec583b026b589eb45d5482afb045cd4ca8c8d0de6d0 ;; \
      *) echo "no Stack for $(uname -m)" >&2; exit 1 ;; \
    esac; \
    curl -fsSL -o /tmp/stack.tar.gz "https://github.com/commercialhaskell/stack/releases/download/v$STACK_VERSION/stack-$STACK_VERSION-linux-$arch.tar.gz"; \
    echo "$sum  /tmp/stack.tar.gz" | sha256sum -c -; \
    tar -xzf /tmp/stack.tar.gz -C /tmp; \
    install /tmp/stack-$STACK_VERSION-linux-$arch/stack /usr/local/bin/stack; \
    rm -rf /tmp/stack*

# UTF-8 for what GHC and GHCi read and write: without a locale they use
# ASCII, and a doctest that prints a non-ASCII character stops GHCi.
ENV LANG=C.UTF-8

# The GHC of stack.yaml's snapshot, installed into the image rather than
# downloaded by every run.
ENV STACK_ROOT=/opt/stack
RUN stack --resolver ghc-9.10.3 setup && chmod -R a+rwX /opt/stack
