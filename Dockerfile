FROM rocker/shiny:4.6.0

# --- Java ---
RUN apt-get update && apt-get install -y \
    openjdk-11-jdk \
    && apt-get clean && rm -rf /var/lib/apt/lists/*

ENV LD_LIBRARY_PATH="/usr/lib/R/lib:/usr/lib/x86_64-linux-gnu:/usr/lib/jvm/java-11-openjdk-amd64/lib/server/"
ENV JAVA_HOME="/usr/lib/jvm/java-11-openjdk-amd64/"
ENV PATH="$JAVA_HOME/bin:$PATH"
ENV HOME=/root
# XDG_CACHE_HOME: pin rappdirs cache to /root/.cache so rTASSEL JARs are found
# even when Singularity/Apptainer overrides HOME (e.g. APPTAINERENV_HOME=/r-home).
ENV XDG_CACHE_HOME=/root/.cache

RUN R -e "dyn.load('/usr/lib/jvm/java-11-openjdk-amd64/lib/server/libjvm.so')"
RUN R -e "options(java.parameters = '-Xmx30g')"
RUN R -e "install.packages('shiny')"
RUN R -e "install.packages('renv')"
RUN R -e "library(shiny); library(renv)"

# --- System libraries (all in one layer) ---
RUN apt-get update && apt-get install -y \
    gdal-bin libgdal-dev \
    libharfbuzz-dev libfribidi-dev \
    libbz2-dev \
    gfortran \
    libnlopt-dev \
    cmake \
    libsodium-dev \
    && apt-get clean && rm -rf /var/lib/apt/lists/*

# --- R 4.5.x+ C API compatibility shim ---
# (1) R 4.5.x removed Calloc(n,t), Realloc(p,n,t), Free(p) macros from R_ext/RS.h.
#     Guard with __has_include so the header is a no-op in sub-package configure tests
#     (e.g. fs/libuv) that don't have R's include path.
# (2) -D_GNU_SOURCE exposes CPU_ALLOC (<sched.h>), which ps>=1.8 needs; without it the
#     C23 default toolchain fails to link ps ("undefined symbol: CPU_ALLOC"). This lets
#     ps/processx/callr build from CRAN, replacing the old prebuilt missing_pkgs.tar.gz.
RUN mkdir -p /root/.R && \
    printf '#ifndef R_COMPAT_MACROS_H\n#define R_COMPAT_MACROS_H\n#ifdef __has_include\n#if __has_include(<R_ext/RS.h>)\n#include <R_ext/RS.h>\n#ifndef Calloc\n#define Calloc(n, t)       R_Calloc(n, t)\n#endif\n#ifndef Realloc\n#define Realloc(p, n, t)   R_Realloc(p, n, t)\n#endif\n#ifndef Free\n#define Free(p)            R_Free(p)\n#endif\n#endif\n#endif\n#endif\n' > /root/.R/rcompat.h && \
    printf 'CPPFLAGS = -include /root/.R/rcompat.h -D_GNU_SOURCE\nCXXFLAGS = -g -O2 -include /root/.R/rcompat.h\n' > /root/.R/Makevars

# --- App files (excludes bWGR tarball — copied separately after package installs) ---
COPY App/ /srv/shiny-server/

WORKDIR /srv/shiny-server

# --- Install R packages ---
# Strategy: deactivate renv in ALL install steps so install.packages() goes to CRAN
# at latest R 4.5.x-compatible versions rather than renv-intercepted lockfile versions.
# bWGR excluded — heavy RcppEigen compile (>8GB RAM); install separately from HPC binary.

# Step 1: Install all CRAN packages from the lockfile at latest CRAN versions.
# renv::deactivate() prevents renv intercepting install.packages with old lockfile versions.
# Exclude: BiocManager (Step 2), bWGR (HPC binary), EnvRtype/rTASSEL (GitHub-only),
# ellmer/shinychat (version-pinned in Step 4 — excluded here so the pin is authoritative
# rather than depending on Step 4 happening to run after this step and downgrading them).
RUN R -e " \
  lf <- renv::lockfile_read(); \
  all_pkgs <- lf\$Packages; \
  cran_pkgs <- names(Filter(function(p) isTRUE(p\$Source %in% c('Repository','CRAN')), all_pkgs)); \
  excl <- c('BiocManager','bWGR','EnvRtype','rTASSEL','ellmer','shinychat'); \
  cran_pkgs <- setdiff(cran_pkgs, excl); \
  renv::deactivate(); \
  utils::install.packages(cran_pkgs, repos='https://cloud.r-project.org', Ncpus=2)"

# Step 2: Install Bioconductor packages from the Posit mirror (p3m.dev), NOT bioconductor.org.
# bioconductor.org intermittently 504s on its large package-index files (small files like
# config.yaml still serve), which otherwise silently installs nothing and cascades into a
# confusing rTASSEL failure. p3m.dev serves the identical Bioc 3.23 packages fast and is the
# same host the CRAN step already uses. Retry + FAIL LOUDLY as insurance. zlibbioc omitted
# (not published for this Bioc release, not needed downstream).
RUN R -e "renv::deactivate(); \
  utils::install.packages('BiocManager', repos='https://cloud.r-project.org'); \
  options(BioC_mirror = 'https://p3m.dev/bioconductor'); \
  biocs <- c('Biobase','BiocGenerics','BiocVersion','DelayedArray','GenomeInfoDb', \
             'GenomeInfoDbData','GenomicRanges','IRanges','MatrixGenerics','S4Arrays', \
             'S4Vectors','SparseArray','SummarizedExperiment','UCSC.utils','XVector'); \
  for (i in 1:4) { try(BiocManager::install(biocs, ask=FALSE, update=FALSE)); \
    if (all(biocs %in% rownames(installed.packages()))) break; \
    message('Bioc install retry ', i); Sys.sleep(20) }; \
  missing <- setdiff(biocs, rownames(installed.packages())); \
  if (length(missing)) stop('Bioc packages still missing after retries: ', paste(missing, collapse=', ')); \
  cat('All', length(biocs), 'Bioconductor packages present\n')"

# Step 3: Install GitHub-only packages
RUN R -e "renv::deactivate(); \
  utils::install.packages('remotes', repos='https://cloud.r-project.org'); \
  remotes::install_github('allogamous/EnvRtype'); \
  remotes::install_github('maize-genetics/rTASSEL')"

# Step 3b: Download TASSEL JARs for rTASSEL 0.12.0+
# rTASSEL >= 0.12.0 no longer bundles JARs — must call setupTASSEL() once to fetch from Maven Central.
# Cached at /root/.cache/R/rTASSEL/java/ and auto-loaded on library(rTASSEL).
RUN R -e "rTASSEL::setupTASSEL()"

# Step 4: AI/async packages. ellmer and shinychat ARE in renv.lock (and the lockfile now
# records these same pinned versions, so a local renv::restore() gets the working chat stack
# too — restoring 0.4.x locally silently breaks the chat UI in exactly the way described below).
# PIN shinychat 0.3.0 + ellmer 0.4.1: shinychat >= 0.4.0 requires Bootstrap 5, but this app is
# shinydashboard (AdminLTE 2 / Bootstrap 3.4.1), so 0.4.x chat_ui silently won't render — the
# welcome message and assistant replies never appear (spinner only), even though the R backend
# completes the request. 0.3.0 is the last BS3-compatible release. install_version + upgrade='never'
# leaves the rest of the stack untouched; the build fails loudly if the pin doesn't take.
RUN R -e "renv::deactivate(); \
  utils::install.packages(c('plumber','callr','jsonlite','remotes'), repos='https://cloud.r-project.org'); \
  remotes::install_version('ellmer',    version='0.4.1', repos='https://cloud.r-project.org', upgrade='never'); \
  remotes::install_version('shinychat', version='0.3.0', repos='https://cloud.r-project.org', upgrade='never'); \
  stopifnot(packageVersion('ellmer') == '0.4.1', packageVersion('shinychat') == '0.3.0'); \
  cat('Pinned ellmer 0.4.1 + shinychat 0.3.0\n')"

# Step 5: Install bWGR from HPC-compiled binary — copied separately to preserve cache above.
# Changing bWGR_compiled.tar.gz will NOT invalidate Steps 1-4.
COPY bWGR_compiled.tar.gz /tmp/bWGR_compiled.tar.gz
RUN tar -xzf /tmp/bWGR_compiled.tar.gz -C /usr/local/lib/R/site-library/ && \
    rm /tmp/bWGR_compiled.tar.gz

# Step 6: Install ps/processx/callr from CRAN. The historical CPU_ALLOC/C23 link failure
# is now fixed by -D_GNU_SOURCE in the C-API shim above, so the prebuilt
# missing_pkgs.tar.gz is no longer needed.
RUN R -e "renv::deactivate(); \
  utils::install.packages(c('ps','processx','callr'), repos='https://cloud.r-project.org', Ncpus=2)"

# Step 7: Install pure-R packages that failed silently in Step 1 (no compilation issues)
RUN R -e "utils::install.packages(c('future','future.apply','doFuture','sommer','RSpectra','testthat'), repos='https://cloud.r-project.org')"

# Step 7b: Self-healing dependency gate. app.R libraries EVERYTHING renv::dependencies()
# finds in the source, so any package referenced in code but absent from the lockfile
# (e.g. ASRgenomics + the shiny* UI stack) would crash boot. Install whatever is still
# missing and FAIL the build loudly if any app dependency can't be resolved.
RUN R -e "renv::deactivate(); \
  deps <- unique(renv::dependencies('/srv/shiny-server', quiet=TRUE)\$Package); \
  missing <- setdiff(deps, rownames(installed.packages())); \
  if (length(missing)) utils::install.packages(missing, repos='https://cloud.r-project.org', Ncpus=2); \
  still <- setdiff(deps, rownames(installed.packages())); \
  if (length(still)) stop('Unresolved app dependencies: ', paste(still, collapse=', ')); \
  cat('All', length(deps), 'app-referenced packages present\n')"

# --- Optional (future): install the GS4PB function package -------------------
# When this app migrates to library(GS4PB), install it HERE — after the heavy stack —
# and ALWAYS with dependencies = FALSE plus a pinned tag/SHA. Without those flags R's
# dependency resolver would try to compile bWGR from source (>8 GB RAM; the OOM that
# the prebuilt-binary handoff in Step 5 exists to avoid) and would fail outright on
# rTASSEL / EnvRtype / SummarizedExperiment, which are not on CRAN.
# The Dockerfile — not the package — stays the authority on the heavy stack.
# RUN R -e "remotes::install_github('UMN-Lorenz-Group/GS4PB@v0.1.0', \
#   dependencies = FALSE, upgrade = 'never')"

# Step 8: Python 3.12 for reticulate/AlphaPlantImpute2
# deadsnakes PPA provides Python built with --enable-shared (required by reticulate).
# Virtualenv path must match app.R: renv/python/virtualenvs/renv-python-3.12
RUN apt-get update && apt-get install -y software-properties-common && \
    add-apt-repository ppa:deadsnakes/ppa && \
    apt-get update && apt-get install -y python3.12 python3.12-dev python3.12-venv && \
    apt-get clean && rm -rf /var/lib/apt/lists/*
# setuptools is PINNED below 81. alphaplantimpute2.py line 10 does
#   from pkg_resources import get_distribution, DistributionNotFound
# and setuptools stopped shipping pkg_resources at version 81. With an unpinned
# `setuptools` this layer installed 83, so the wheel installed cleanly and then
# failed at import — meaning the AlphaPlantImpute option in the app was dead:
#   ModuleNotFoundError: No module named 'pkg_resources'
# which surfaces in R as the far less obvious
#   TypeError: 'ModuleNotFoundError' object does not support item assignment
# Remove the pin once alphaplantimpute2 stops using pkg_resources.
RUN python3.12 -m venv /srv/shiny-server/renv/python/virtualenvs/renv-python-3.12 && \
    /srv/shiny-server/renv/python/virtualenvs/renv-python-3.12/bin/pip install --upgrade pip && \
    /srv/shiny-server/renv/python/virtualenvs/renv-python-3.12/bin/pip install \
      llvmlite numba numpy "setuptools<81" wheel \
      /srv/shiny-server/alphaplantimpute2-1.5.3-py3-none-any.whl && \
    /srv/shiny-server/renv/python/virtualenvs/renv-python-3.12/bin/python -c \
      "import alphaplantimpute2.alphaplantimpute2; print('alphaplantimpute2 import OK')"

# Remove renv activation — not needed at runtime in Docker.
# renv's .Rprofile sandboxes the library path and hides packages installed to site-library.
RUN rm -f /srv/shiny-server/.Rprofile

ENV GS4PB_APP_PORT=3838
EXPOSE 3838

# The MCP server binds 127.0.0.1 by default and GS4PB_MCP_HOST is not set here
# on purpose: publishing an unauthenticated state server from a shipped image
# is a worse default than leaving the port unused. Opt in with
#   -e GS4PB_MCP_HOST=0.0.0.0 -p 8081:8081
EXPOSE 8081

# Credentials are never baked in; pass them at run time. The provider is
# configurable — see README.md and .env.example:
#   docker run --env-file .env -p 3838:3838 gs4pb-ai
# The port is overridable with -e GS4PB_APP_PORT=...
CMD ["R", "-e", "shiny::runApp(\"/srv/shiny-server\", host = \"0.0.0.0\", port = as.integer(Sys.getenv(\"GS4PB_APP_PORT\", \"3838\")))"]
