# Self-contained image: Debian 12 + pinned Rul v1.3.4 Linux x86-64 release.
#
# Rul ships a standalone static binary (`rul`) with its own verifier, SSA
# optimizer, and zero-LLVM x86-64 ELF64 AOT compiler, so pure Rul programs
# build and run without a C toolchain, libc headers, or an external linker.
# The release archive is verified against its SHA-256.
FROM debian:12-slim

# benchmark harness
RUN apt-get update && apt-get install -y --no-install-recommends \
    git python3 python3-pip time which curl ca-certificates && \
    rm -rf /var/lib/apt/lists/* && \
    pip3 install --break-system-packages --no-cache-dir faker nanoid

ARG RUL_VERSION=v1.3.4
ARG RUL_SHA256=38ebddd0d3cfab4b96dbc16ce88bf26d1566a155478fa0858fdcfced67cf7428

ENV PATH=/opt/rul:$PATH

RUN set -eux; \
    curl -fsSL -o /tmp/rul.tar.gz \
        "https://github.com/rul-lang/rul/releases/download/${RUL_VERSION}/rul-linux-x86_64.tar.gz"; \
    echo "${RUL_SHA256}  /tmp/rul.tar.gz" | sha256sum -c -; \
    mkdir -p /opt/rul; \
    tar -xzf /tmp/rul.tar.gz -C /opt/rul; \
    rm -f /tmp/rul.tar.gz; \
    test -x /opt/rul/rul
RUN rul --version

# No #precompile block: this image is added before implementations/rul/ exists
# on the upstream main branch, so a clone-and-run at image-build time would fail.

WORKDIR /app
RUN mkdir -p /results
VOLUME /results
ENV GIT_PAT="" GIT_USER="zupat" GIT_EMAIL="zupat@users.noreply.github.com" \
    GIT_REPO="https://github.com/zupat/related_post_gen.git" GIT_REPO_NAME="related_post_gen" \
    TEST_NAME="all" BRANCH="main" DEVICE="Workflow-VM-2vCPU-7GBram" RUN2="20000" RUN3="60000"
COPY scripts/docker_start.sh /docker_start.sh
CMD ["/docker_start.sh"]
