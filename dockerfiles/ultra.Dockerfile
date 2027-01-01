# Self-contained image: Debian 12 + pinned UltraLang v0.89 release.
# The release tarball ships the native `ultra` CLI, the zero-cc `ultrac`
# compiler, and the pure-UltraLang std library exposed through ULTRA_LIB_PATH
# (the benchmark uses std/json).
FROM debian:12-slim

# benchmark harness
RUN apt-get update && apt-get install -y --no-install-recommends \
    git python3 python3-pip time which curl ca-certificates sudo && \
    rm -rf /var/lib/apt/lists/* && \
    pip3 install --break-system-packages --no-cache-dir faker nanoid

RUN curl -fsSL \
        https://github.com/leostera/ultralang/releases/download/v0.89/ultralang-linux-x86_64.tar.gz \
        -o /tmp/ultralang.tar.gz && \
    mkdir -p /opt/ultralang && \
    tar -xzf /tmp/ultralang.tar.gz -C /opt/ultralang --strip-components=1 && \
    rm -f /tmp/ultralang.tar.gz && \
    ln -sf /opt/ultralang/bin/ultra /usr/local/bin/ultra && \
    ln -sf /opt/ultralang/bin/ultrac /usr/local/bin/ultrac
ENV ULTRA_LIB_PATH=/opt/ultralang/share/ultralang/lib

# No #precompile block: this image is added before ultra/ exists on the upstream
# main branch, so a clone-and-run at image-build time would fail.

WORKDIR /app
RUN mkdir -p /results
VOLUME /results
ENV GIT_PAT="" GIT_USER="zupat" GIT_EMAIL="zupat@users.noreply.github.com" \
    GIT_REPO="https://github.com/zupat/related_post_gen.git" GIT_REPO_NAME="related_post_gen" \
    TEST_NAME="all" BRANCH="main" DEVICE="Workflow-VM-2vCPU-7GBram" RUN2="20000" RUN3="60000"
COPY scripts/docker_start.sh /docker_start.sh
CMD ["/docker_start.sh"]
