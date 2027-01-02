# Self-contained image: Debian 12 + pinned PRPL v1.0.0-alpha.8.9 Linux x86_64 release.
FROM debian:12-slim

ARG PRPL_VERSION=1.0.0-alpha.8.9
ARG PRPL_SHA256=aea8e76ed3ad89bc6dcf47f9a634d7a234903799f3a9cf9784ea0875af50380d

RUN apt-get update && apt-get install -y --no-install-recommends \
    git python3 python3-pip time which curl ca-certificates build-essential musl-tools && \
    rm -rf /var/lib/apt/lists/* && \
    pip3 install --break-system-packages --no-cache-dir faker nanoid

RUN curl -fsSL --retry 3 -o /tmp/prpl.tar.gz \
        "https://github.com/thecharge/prpl-lang/releases/download/v${PRPL_VERSION}/prpl-v${PRPL_VERSION}-linux-x86_64.tar.gz" && \
    echo "${PRPL_SHA256}  /tmp/prpl.tar.gz" | sha256sum -c - && \
    tar -xzf /tmp/prpl.tar.gz -C /opt && \
    ln -s "/opt/prpl-v${PRPL_VERSION}-linux-x86_64/prpl" /usr/local/bin/prpl && \
    rm /tmp/prpl.tar.gz
RUN prpl --version

WORKDIR /app
RUN mkdir -p /results
VOLUME /results
ENV GIT_PAT="" GIT_USER="zupat" GIT_EMAIL="zupat@users.noreply.github.com" \
    GIT_REPO="https://github.com/zupat/related_post_gen.git" GIT_REPO_NAME="related_post_gen" \
    TEST_NAME="all" BRANCH="main" DEVICE="Workflow-VM-2vCPU-7GBram" RUN2="20000" RUN3="60000"
COPY scripts/docker_start.sh /docker_start.sh
CMD ["/docker_start.sh"]
