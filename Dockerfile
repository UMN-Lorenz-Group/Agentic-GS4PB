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

# --- App files ---
COPY App/ /srv/shiny-server/

WORKDIR /srv/shiny-server

# --- R packages from renv.lock ---
# Exclude: rlang (lockfile=1.1.4 but ggrepel needs >=1.1.6), ggrepel, AGHmatrix, ASRgenomics (empty Hash),
#          EnvRtype, rTASSEL (GitHub-only — installed explicitly below)
RUN R -e "lf <- renv::lockfile_read(); pkgs <- setdiff(names(lf\$Packages), c('rlang','ggrepel','AGHmatrix','ASRgenomics','EnvRtype','rTASSEL')); renv::activate(); renv::restore(packages = pkgs)"

# --- Install version-conflicted and hash-missing packages from CRAN ---
RUN R -e "install.packages(c('rlang', 'ggrepel', 'AGHmatrix', 'ASRgenomics'), repos='https://cloud.r-project.org')"

# --- Install GitHub-only packages ---
RUN R -e "install.packages('remotes', repos='https://cloud.r-project.org'); remotes::install_github('allogamous/EnvRtype'); remotes::install_github('maize-genetics/rTASSEL')"

# --- AI/async packages (not in renv.lock) ---
RUN R -e "install.packages(c('ellmer', 'shinychat', 'plumber', 'callr', 'jsonlite'), repos='https://cloud.r-project.org')"

EXPOSE 8080
EXPOSE 8081

# Pass API key at runtime: docker run -e ANTHROPIC_API_KEY=sk-ant-... -p 8080:8080 gs4pb-ai
CMD ["R", "-e", "shiny::runApp(\"/srv/shiny-server\", host = \"0.0.0.0\", port = 8080)"]
