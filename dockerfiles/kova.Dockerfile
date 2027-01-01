# Self-contained image: Debian 12 + pinned Kova v0.2.0 Linux release.
#
# Kova ships its compiler, backend and linker as one binary; pure Kova programs
# (no `import c`) build without a system C toolchain. The release archive also
# carries the `kova-runtime` files, so it is unpacked whole and the binary is
# linked from its real directory. The archive is checked against its SHA-256.
FROM debian:12-slim

# benchmark harness
RUN apt-get update && apt-get install -y --no-install-recommends \
    git python3 python3-pip time which curl ca-certificates && \
    rm -rf /var/lib/apt/lists/* && \
    pip3 install --break-system-packages --no-cache-dir faker nanoid

ARG KOVA_VERSION=v0.2.0
ARG KOVA_SHA256=20231ad178a6d6f0e8cfaad38ed2f6dd650567fa8b9faefffc9fd4d8bdc75694
RUN set -eux; \
    curl -fsSL -o /tmp/kova.tar.gz \
        "https://github.com/kovalang-org/kova/releases/download/${KOVA_VERSION}/kova-linux-x86_64.tar.gz"; \
    echo "${KOVA_SHA256}  /tmp/kova.tar.gz" | sha256sum -c -; \
    mkdir -p /opt/kova; \
    tar -xzf /tmp/kova.tar.gz -C /opt/kova --strip-components=1; \
    ln -s /opt/kova/kova /usr/local/bin/kova; \
    rm -f /tmp/kova.tar.gz
RUN kova version

# No #precompile block: this image is added before kova/ exists on the
# upstream main branch, so a clone-and-run at image-build time would fail.
# The benchmark compiles the Kova package at container start anyway.

WORKDIR /app
RUN mkdir -p /results
VOLUME /results
ENV GIT_PAT="" GIT_USER="zupat" GIT_EMAIL="zupat@users.noreply.github.com" \
    GIT_REPO="https://github.com/zupat/related_post_gen.git" GIT_REPO_NAME="related_post_gen" \
    TEST_NAME="all" BRANCH="main" DEVICE="Workflow-VM-2vCPU-7GBram" RUN2="20000" RUN3="60000"
COPY scripts/docker_start.sh /docker_start.sh
CMD ["/docker_start.sh"]
