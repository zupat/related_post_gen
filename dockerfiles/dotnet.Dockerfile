# Self-contained image: official .NET SDK on Debian 12. Replaces the Arch image
# that built dotnet from the AUR (dotnet-core-bin).
# SDK 10 is required: every project targets net10.0 (SDK 8 refuses it with
# NETSDK1045).
FROM mcr.microsoft.com/dotnet/sdk:10.0.405

# benchmark harness
# `clang` + `zlib1g-dev` are required by NativeAOT: the _aot tests run
# `dotnet publish -p PublishAot=true`, which links the runtime with the system
# toolchain. The pre-migration Arch base image provided clang, so these were
# missed when the image was rewritten on Debian.
RUN apt-get update && apt-get install -y --no-install-recommends \
    git python3 python3-pip time which curl ca-certificates clang zlib1g-dev && \
    rm -rf /var/lib/apt/lists/* && \
    pip3 install --break-system-packages --no-cache-dir faker nanoid

#precompile
RUN git clone https://github.com/jinyus/related_post_gen.git /tmp/repo && cd /tmp/repo && ./run.sh csharp && ./run.sh fsharp

WORKDIR /app
RUN mkdir -p /results
VOLUME /results
ENV GIT_PAT="" GIT_USER="zupat" GIT_EMAIL="zupat@users.noreply.github.com" \
    GIT_REPO="https://github.com/zupat/related_post_gen.git" GIT_REPO_NAME="related_post_gen" \
    TEST_NAME="all" BRANCH="main" DEVICE="Workflow-VM-2vCPU-7GBram" RUN2="20000" RUN3="60000"
COPY scripts/docker_start.sh /docker_start.sh
CMD ["/docker_start.sh"]
