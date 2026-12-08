# CRISPR Screen Explorer: the app and its data file in one image.
#
# What is in here: the app (app/), its settings and wording (config/), CITATION.cff, the scripts the app loads, and the app data file (BioGRID ORCS 2.0.18 screens and
# DepMap 26Q3). .dockerignore is a whitelist, so nothing else gets in.
#
# The data is built in, so the app and the data release cannot disagree and no separate download is needed.
#
# Run the published image:
#   docker run --pull always --rm -p 3838:3838 ghcr.io/korkmaz-lab/crispr-screen-explorer:latest   ->  http://localhost:3838
# Build it (needs data/processed/orcs_2.0.18_app.sqlite, which is distributed only inside the published image):
#   docker build -t crispr-screen-explorer:0.1.0 .
#   docker run --rm -p 3838:3838 crispr-screen-explorer:0.1.0

# The R version the app is developed and tested on.
FROM rocker/r-ver:4.5.2

LABEL org.opencontainers.image.title="CRISPR Screen Explorer" \
      org.opencontainers.image.description="BioGRID ORCS CRISPR screens with DepMap context, for wet-lab scientists (independent tool)" \
      org.opencontainers.image.version="0.1.0" \
      org.opencontainers.image.licenses="GPL-3.0-or-later" \
      org.opencontainers.image.source="https://github.com/Korkmaz-Lab/CRISPR-Screen-Explorer"

# System libraries the installed R packages need on Ubuntu 24.04: libuv for fs, libcurl and libssl for curl and
# openssl, zlib for httpuv and writexl. ICU (stringi) comes with the base image. No cairo or fonts: the app draws no
# plot in R; plotly draws the plots in the browser, and the PNG, SVG and PDF downloads are made there too
# (app/www/cse_download.js). curl (the program) is for the checks below.
RUN apt-get update && apt-get install -y --no-install-recommends \
        libuv1-dev \
        libcurl4-openssl-dev \
        libssl-dev \
        zlib1g-dev \
        curl \
    && rm -rf /var/lib/apt/lists/*

# Pin CRAN to a dated snapshot, so a rebuild later installs the same package versions. The Ubuntu codename comes from
# the base image. The curl turns a wrong address (which would fall back to slow source builds without an error) into
# a build failure. The dollars are not escaped: Docker fills CRAN_SNAPSHOT, the shell the rest.
ARG CRAN_SNAPSHOT=2026-11-28
RUN . /etc/os-release && \
    REPO="https://packagemanager.posit.co/cran/__linux__/$UBUNTU_CODENAME/${CRAN_SNAPSHOT}" && \
    echo "using CRAN repo: $REPO" && \
    curl -fsS -o /dev/null "$REPO/src/contrib/PACKAGES.gz" && \
    echo "options(repos = c(CRAN = '$REPO'))" >> "$R_HOME/etc/Rprofile.site"

# The packages the app loads: the list its Citation window shows (app/R/views.R, SOFTWARE_PKGS).
RUN install2.r --error --skipinstalled --ncpus -1 shiny bslib DT plotly data.table DBI RSQLite yaml writexl htmltools

ENV CSE_ROOT=/srv/crispr_screen_explorer
WORKDIR /srv/crispr_screen_explorer

# Data first, code second: the data file changes once a release, the code often. In this order a code change rebuilds
# a small layer and does not copy the data file again.
COPY data/processed/orcs_2.0.18_app.sqlite data/processed/
COPY config/ config/
COPY CITATION.cff ./
COPY scripts/ scripts/
COPY app/ app/

# Stop the build, not the visitor: every file the app opens must be here, and nothing else.
RUN Rscript scripts/helpers/docker_selfcheck.R --strict

# Run unprivileged. The app writes only to the temporary folder (uploads), so the tree stays owned by root.
RUN useradd --create-home --shell /usr/sbin/nologin --uid 10001 orcs
USER orcs

# Start the app once and fetch the page. The self-check proves the files and packages are there; only starting the
# app proves it starts. "000" means not listening yet (wait); any other code than 200 ends the wait at once. The page
# alone is fetched; what the server part shows after a browser connects is not reached here.
RUN set -eu; \
    Rscript -e "shiny::runApp('app', host = '127.0.0.1', port = 3838, launch.browser = FALSE)" > /tmp/smoke.log 2>&1 & \
    pid=$!; \
    ok=0; \
    for i in $(seq 1 90); do \
      code=$(curl -s -o /tmp/smoke.html -w '%{http_code}' http://127.0.0.1:3838/ 2>/dev/null || true); \
      if [ "$code" = "200" ]; then ok=1; break; fi; \
      if [ "$code" != "000" ]; then break; fi; \
      kill -0 "$pid" 2>/dev/null || break; \
      sleep 2; \
    done; \
    kill "$pid" 2>/dev/null || true; \
    if [ "$ok" -ne 1 ]; then echo "SMOKE TEST FAILED: the app did not serve the page (last HTTP code ${code:-none}):"; cat /tmp/smoke.log; exit 1; fi; \
    grep -q "CRISPR Screen Explorer" /tmp/smoke.html || { echo "served a page without the app title:"; head -40 /tmp/smoke.html; exit 1; }; \
    echo "smoke test OK: served $(wc -c < /tmp/smoke.html) bytes with the app title"; \
    rm -rf /tmp/smoke.log /tmp/smoke.html /tmp/Rtmp* "$HOME/.cache"

EXPOSE 3838

HEALTHCHECK --interval=30s --timeout=5s --start-period=90s --retries=3 \
    CMD curl -fsS http://127.0.0.1:3838/ > /dev/null || exit 1

# R as the container's first process ignores SIGTERM, so `docker stop` would wait 10 s and then kill it; it stops on
# SIGINT (the signal of Ctrl-C).
STOPSIGNAL SIGINT

# Started from the image's root folder; the app finds it through CSE_ROOT. The app needs a writable /tmp (R's temporary
# folder, uploads): with `docker run --read-only`, add `--tmpfs /tmp`.
CMD ["Rscript", "-e", "shiny::runApp('app', host = '0.0.0.0', port = 3838, launch.browser = FALSE)"]
