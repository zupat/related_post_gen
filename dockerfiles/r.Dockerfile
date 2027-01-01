# rocker/r2u provides R and the compiler toolchain. Install packages from CRAN
# instead of r2u's bspm apt bridge: a timeout on the r2u mirror makes `apt update`
# fail the whole build.
FROM rocker/r2u:24.04

RUN rm -f /etc/apt/sources.list.d/r2u.sources && \
    apt-get update && apt-get install -y --no-install-recommends \
    git python3-pip time which curl ca-certificates && \
    rm -rf /var/lib/apt/lists/* && \
    pip3 install --break-system-packages --no-cache-dir faker nanoid

RUN Rscript -e 'bspm::disable(); install.packages(c("jsonlite", "fastmap", "yyjsonr", "here", "rlang"), repos = "https://cloud.r-project.org", quiet = TRUE)'

WORKDIR /app
RUN mkdir -p /results
VOLUME /results
ENV GIT_PAT="" GIT_USER="zupat" GIT_EMAIL="zupat@users.noreply.github.com" \
    GIT_REPO="https://github.com/zupat/related_post_gen.git" GIT_REPO_NAME="related_post_gen" \
    TEST_NAME="all" BRANCH="main" DEVICE="Workflow-VM-2vCPU-7GBram" RUN2="20000" RUN3="60000"
COPY scripts/docker_start.sh /docker_start.sh
CMD ["/docker_start.sh"]
