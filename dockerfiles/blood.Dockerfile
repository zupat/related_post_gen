# Self-contained image: Debian 13 + the pinned Blood v0.0.24 Linux release.
#
# Blood publishes official prebuilt Linux x86-64 archives containing the compiler
# binary and its precompiled std-store (which must stay together in the same
# directory). Native builds use clang/lld to compile and link emitted LLVM IR;
# Debian 13 ships Clang 19 (Debian 12's Clang 16 rejects `@llvm.fshr.i64` in
# Blood's emitted IR).
FROM debian:13-slim

# benchmark harness (+ clang/lld/libc headers for `blood build`)
RUN apt-get update && apt-get install -y --no-install-recommends \
    git python3 python3-pip time which curl ca-certificates \
    clang lld libc6-dev && \
    rm -rf /var/lib/apt/lists/* && \
    pip3 install --break-system-packages --no-cache-dir faker nanoid

ARG BLOOD_VERSION=0.0.24
ARG BLOOD_SHA256=e17a873659d8efbc8b772a50fdfda5d4caa34918f03d69b7bbc519028aceda94

ENV PATH=/opt/blood:$PATH

RUN set -eux; \
    archive="blood-${BLOOD_VERSION}-linux-x86_64.tar.gz"; \
    curl -fsSL -o "/tmp/${archive}" \
        "https://github.com/anomalyco/blood/releases/download/v${BLOOD_VERSION}/${archive}"; \
    echo "${BLOOD_SHA256}  /tmp/${archive}" | sha256sum -c -; \
    mkdir -p /opt/blood; \
    tar -xzf "/tmp/${archive}" -C /opt/blood; \
    rm -f "/tmp/${archive}"; \
    test -x /opt/blood/blood; \
    test -s /opt/blood/std-store/sysroot.k2
RUN blood --version

# No #precompile block: this image is added before blood/ exists on the
# upstream main branch, so a clone-and-run at image-build time would fail.

WORKDIR /app
RUN mkdir -p /results
VOLUME /results
ENV GIT_PAT="" GIT_USER="zupat" GIT_EMAIL="zupat@users.noreply.github.com" \
    GIT_REPO="https://github.com/zupat/related_post_gen.git" GIT_REPO_NAME="related_post_gen" \
    TEST_NAME="all" BRANCH="main" DEVICE="Workflow-VM-2vCPU-7GBram" RUN2="20000" RUN3="60000"
COPY scripts/docker_start.sh /docker_start.sh
CMD ["/docker_start.sh"]
