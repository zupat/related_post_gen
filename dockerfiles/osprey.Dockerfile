# Self-contained image: Debian 13 + pinned Osprey v0.51.2 Linux release.
#
# Osprey compiles to LLVM IR and shells out to clang to link native programs.
# The release's prebuilt runtime archives use glibc 2.39 symbols
# (__isoc23_strtol), so Debian 12's glibc 2.36 cannot link them; Debian 13
# ships glibc 2.41 and Clang 19, which the release supports.
FROM debian:13-slim

# benchmark harness (+ clang/lld/libc headers for Osprey's native link step)
RUN apt-get update && apt-get install -y --no-install-recommends \
    git python3 python3-pip time which curl ca-certificates \
    clang lld libc6-dev && \
    rm -rf /var/lib/apt/lists/* && \
    pip3 install --break-system-packages --no-cache-dir faker nanoid

ARG OSPREY_VERSION=0.51.2
ARG OSPREY_SHA256=f3219d8115cd94eda5b01cd39731a626d0b4f7060ad6ce4d460d9277ae059bc0

RUN set -eux; \
    archive="osprey-${OSPREY_VERSION}-linux-x64.tar.gz"; \
    curl -fsSL -o "/tmp/${archive}" \
        "https://github.com/Nimblesite/osprey/releases/download/v${OSPREY_VERSION}/${archive}"; \
    echo "${OSPREY_SHA256}  /tmp/${archive}" | sha256sum -c -; \
    mkdir -p /opt/osprey; \
    tar -xzf "/tmp/${archive}" -C /opt/osprey --strip-components=1; \
    rm -f "/tmp/${archive}"; \
    chmod +x /opt/osprey/osprey; \
    ln -sf /opt/osprey/osprey /usr/local/bin/osprey; \
    test -x /opt/osprey/osprey
RUN osprey --version

# No #precompile block: this image is added before osprey/ exists on the
# upstream main branch, so a clone-and-run at image-build time would fail.

WORKDIR /app
RUN mkdir -p /results
VOLUME /results
ENV GIT_PAT="" GIT_USER="zupat" GIT_EMAIL="zupat@users.noreply.github.com" \
    GIT_REPO="https://github.com/zupat/related_post_gen.git" GIT_REPO_NAME="related_post_gen" \
    TEST_NAME="all" BRANCH="main" DEVICE="Workflow-VM-2vCPU-7GBram" RUN2="20000" RUN3="60000"
COPY scripts/docker_start.sh /docker_start.sh
CMD ["/docker_start.sh"]
