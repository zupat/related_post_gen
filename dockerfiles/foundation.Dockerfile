# Self-contained image: Ubuntu 26.04 + pinned Foundation SDK 1.7.4.
#
# The release SDK ships the compiler, standard library, C headers and LLVM 21
# runtime bitcode. The default LLVM backend links through Clang with LTO and
# lld, so the host toolchain must match the bitcode's LLVM major; Ubuntu 26.04
# packages Clang 21. Forge is still experimental on 1.7.4, so the benchmark
# stays on the default LLVM backend.
FROM ubuntu:26.04

# benchmark harness (+ clang/lld/libc headers for Foundation's native link)
RUN apt-get update && apt-get install -y --no-install-recommends \
    git python3 python3-pip time which curl ca-certificates \
    clang lld libc6-dev && \
    rm -rf /var/lib/apt/lists/* && \
    pip3 install --break-system-packages --no-cache-dir faker nanoid

ARG FOUNDATION_VERSION=1.7.4
ARG FOUNDATION_SHA256=4830946fdd72b501ade767afd875b3fab5b740d1b0dc8961d983b5a4552e9eec

ENV PATH=/opt/foundation/bin:$PATH

RUN set -eux; \
    archive="foundation-${FOUNDATION_VERSION}-linux-x86_64.tar.gz"; \
    curl -fsSL -o "/tmp/${archive}" \
        "https://github.com/mirkobrombin/foundation-lang/releases/download/v${FOUNDATION_VERSION}/${archive}"; \
    echo "${FOUNDATION_SHA256}  /tmp/${archive}" | sha256sum -c -; \
    mkdir -p /opt/foundation; \
    tar -xzf "/tmp/${archive}" -C /opt/foundation --strip-components=1; \
    rm -f "/tmp/${archive}"; \
    test -x /opt/foundation/bin/foundationc
RUN foundationc version

# No #precompile block: this image is added before foundation/ exists on the
# upstream main branch, so a clone-and-run at image-build time would fail.

WORKDIR /app
RUN mkdir -p /results
VOLUME /results
ENV GIT_PAT="" GIT_USER="zupat" GIT_EMAIL="zupat@users.noreply.github.com" \
    GIT_REPO="https://github.com/zupat/related_post_gen.git" GIT_REPO_NAME="related_post_gen" \
    TEST_NAME="all" BRANCH="main" DEVICE="Workflow-VM-2vCPU-7GBram" RUN2="20000" RUN3="60000"
COPY scripts/docker_start.sh /docker_start.sh
CMD ["/docker_start.sh"]
