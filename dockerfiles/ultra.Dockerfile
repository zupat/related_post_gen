# Self-contained image: Debian 12 + pinned UltraLang v0.83.0 release.
# The release tarball ships the native `ultra` CLI and the zero-cc `ultrac`
# compiler; the pure-UltraLang std library is pinned from the same release tag
# and exposed through ULTRA_LIB_PATH (the benchmark uses std/json).
FROM debian:12-slim

# benchmark harness
RUN apt-get update && apt-get install -y --no-install-recommends \
    git python3 python3-pip time which curl ca-certificates sudo && \
    rm -rf /var/lib/apt/lists/* && \
    pip3 install --break-system-packages --no-cache-dir faker nanoid

RUN curl -fsSL \
        https://github.com/leostera/ultralang/releases/download/v0.83.0/ultralang-linux-x86_64-glibc.tar.gz \
        -o /tmp/ultralang.tar.gz && \
    mkdir -p /opt/ultralang && \
    tar -xzf /tmp/ultralang.tar.gz -C /opt/ultralang --strip-components=1 && \
    rm -f /tmp/ultralang.tar.gz && \
    ln -sf /opt/ultralang/bin/ultra /usr/local/bin/ultra && \
    ln -sf /opt/ultralang/bin/ultrac /usr/local/bin/ultrac

RUN curl -fsSL \
        https://github.com/leostera/ultralang/archive/refs/tags/v0.83.0.tar.gz \
        -o /tmp/ultralang-src.tar.gz && \
    tar -xzf /tmp/ultralang-src.tar.gz -C /tmp && \
    mv /tmp/ultralang-0.83.0/lib /opt/ultralang/lib && \
    rm -rf /tmp/ultralang-src.tar.gz /tmp/ultralang-0.83.0
ENV ULTRA_LIB_PATH=/opt/ultralang/lib

# No #precompile block: this image is added before ultra/ exists on the upstream
# main branch, so a clone-and-run at image-build time would fail.

WORKDIR /app
RUN mkdir -p /results
VOLUME /results
ENV GIT_PAT="" GIT_USER="zupat" GIT_EMAIL="zupat@users.noreply.github.com" \
    GIT_REPO="https://github.com/zupat/related_post_gen.git" GIT_REPO_NAME="related_post_gen" \
    TEST_NAME="all" BRANCH="main" DEVICE="Workflow-VM-2vCPU-7GBram" RUN2="20000" RUN3="60000"
COPY docker_start.sh /docker_start.sh
CMD ["/docker_start.sh"]
