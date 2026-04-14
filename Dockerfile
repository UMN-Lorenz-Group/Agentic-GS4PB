FROM rocker/shiny:4.5.2

# --- Java ---
RUN apt-get update && apt-get install -y \
    openjdk-11-jdk \
    && apt-get clean && rm -rf /var/lib/apt/lists/*

ENV LD_LIBRARY_PATH="/usr/lib/R/lib:/usr/lib/x86_64-linux-gnu:/usr/lib/jvm/java-11-openjdk-amd64/lib/server/"
ENV JAVA_HOME="/usr/lib/jvm/java-11-openjdk-amd64/"
ENV PATH="$JAVA_HOME/bin:$PATH"
ENV HOME=/root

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

# --- R 4.5.x C API compatibility shim ---
# R 4.5.x removed Calloc(n,t), Realloc(p,n,t), Free(p) macros from R_ext/RS.h.
# Guard with __has_include so the header is a no-op in sub-package configure tests
# (e.g. fs/libuv) that don't have R's include path.
RUN mkdir -p /root/.R && \
    printf '#ifndef R_COMPAT_MACROS_H\n#define R_COMPAT_MACROS_H\n#ifdef __has_include\n#if __has_include(<R_ext/RS.h>)\n#include <R_ext/RS.h>\n#ifndef Calloc\n#define Calloc(n, t)       R_Calloc(n, t)\n#endif\n#ifndef Realloc\n#define Realloc(p, n, t)   R_Realloc(p, n, t)\n#endif\n#ifndef Free\n#define Free(p)            R_Free(p)\n#endif\n#endif\n#endif\n#endif\n' > /root/.R/rcompat.h && \
    printf 'CPPFLAGS = -include /root/.R/rcompat.h\nCXXFLAGS = -g -O2 -include /root/.R/rcompat.h\n' > /root/.R/Makevars

# --- App files ---
COPY App/ /srv/shiny-server/

WORKDIR /srv/shiny-server

# --- Install R packages ---
# Strategy: renv.lock tells us WHAT packages to install but not WHICH version.
# We install all CRAN packages at their latest versions (R 4.5.x-compatible)
# rather than pinned lockfile versions that were built for R 4.4.x.
# Bioconductor and GitHub packages are handled separately.

# Step 1: Install all CRAN packages from the lockfile at latest CRAN versions.
# Exclude:
#   BiocManager — installed explicitly in Step 2
#   bWGR        — heavy RcppArmadillo; transient download/OOM issues; installed separately in Step 3
#   EnvRtype    — GitHub-only
#   rTASSEL     — GitHub-only
RUN R -e " \
  lf <- renv::lockfile_read(); \
  all_pkgs <- lf\$Packages; \
  cran_pkgs <- names(Filter(function(p) isTRUE(p\$Source %in% c('Repository','CRAN')), all_pkgs)); \
  excl <- c('BiocManager','bWGR','EnvRtype','rTASSEL'); \
  cran_pkgs <- setdiff(cran_pkgs, excl); \
  install.packages(cran_pkgs, repos='https://cloud.r-project.org', Ncpus=2)"

# Step 2: Install Bioconductor packages (R 4.5.x-compatible versions)
RUN R -e "install.packages('BiocManager', repos='https://cloud.r-project.org'); \
  BiocManager::install(c('Biobase','BiocGenerics','BiocVersion','DelayedArray','GenomeInfoDb', \
                          'GenomeInfoDbData','GenomicRanges','IRanges','MatrixGenerics','S4Arrays', \
                          'S4Vectors','SparseArray','SummarizedExperiment','UCSC.utils','XVector','zlibbioc'), \
                       ask=FALSE, update=FALSE)"

# Step 3: Install bWGR from local tarball (CRAN install hangs; local v2.2.9 used instead)
RUN R -e "install.packages('/srv/shiny-server/bWGR_2.2.9.tar.gz', repos=NULL, type='source')"

# Step 4: Install GitHub-only packages
RUN R -e "install.packages('remotes', repos='https://cloud.r-project.org'); \
  remotes::install_github('allogamous/EnvRtype'); \
  remotes::install_github('maize-genetics/rTASSEL')"

# Step 5: AI/async packages (not in renv.lock)
RUN R -e "install.packages(c('ellmer','shinychat','plumber','callr','jsonlite'), repos='https://cloud.r-project.org')"

EXPOSE 8080
EXPOSE 8081

# Pass API key at runtime: docker run -e ANTHROPIC_API_KEY=sk-ant-... -p 8080:8080 gs4pb-ai
CMD ["R", "-e", "shiny::runApp(\"/srv/shiny-server\", host = \"0.0.0.0\", port = 8080)"]
