##FROM cyversevice/shiny-verse:latest 

FROM rocker/shiny:latest

# Load the JVM library
### changed default-jdk to openjdk-17-jdk 

RUN apt-get update && apt-get install -y \
    openjdk-11-jdk \
    && apt-get clean \
    && rm -rf /var/lib/apt/lists/*


# Set the LD_LIBRARY_PATH environment variable

ENV LD_LIBRARY_PATH="/usr/lib/R/lib:/usr/lib/x86_64-linux-gnu:/usr/lib/jvm/java-11-openjdk-amd64/lib/server/"
ENV JAVA_HOME="/usr/lib/jvm/java-11-openjdk-amd64/"
ENV PATH="$JAVA_HOME\bin:$PATH" 

ENV HOME=/root

RUN R -e "dyn.load('/usr/lib/jvm/java-11-openjdk-amd64/lib/server/libjvm.so')"
RUN R -e "options(java.parameters = '-Xmx30g')"
RUN R -e "install.packages('shiny')"
RUN R -e "install.packages('renv')"

####
RUN R -e "library(shiny)"
RUN R -e "library(renv)" 


COPY App/* /srv/shiny-server/ 

### Docker doesn't read this absolute path
##COPY /c/Users/ivanv/Desktop/UMN_GIT/GPSoy/SoyGen2AppDock/App/ /srv/shiny-server/ 

WORKDIR /srv/shiny-server/App

## Install libraries for terra

RUN apt-get update
RUN apt-get install gdal-bin libgdal-dev



### Install libraries for devtools

RUN apt-get install libharfbuzz-dev libfribidi-dev  

### Install libraries for rJava

RUN apt-get install libbz2-dev

RUN apt-get install gfortran

RUN apt-get install libgfortran3

### RUN cd ./App works for single commands 

RUN fallocate -l 1.5G /swapfile
RUN chmod 600 /swapfile
RUN mkswap /swapfile
RUN swapon /swapfile

RUN apt-get install -y software-properties-common
RUN add-apt-repository ppa:ubuntu-toolchain-r/test
RUN apt-get update
RUN apt-get install -y gcc-11 g++-11


RUN R -e "renv::activate();renv::status()"

RUN R -e "renv::install(c('ellmer', 'posit-dev/shinychat', 'plumber', 'callr', 'jsonlite'))"

####
#COPY ./Data/* /srv/shiny-server/InData

# Pass API key at runtime: docker run -e ANTHROPIC_API_KEY=sk-ant-... -p 8080:8080 -p 8081:8081 gs4pb-ai
CMD ["R", "-e", "shiny::runApp(\"/srv/shiny-server/App\", host = \"0.0.0.0\", port = 8080)"]

EXPOSE 8080
EXPOSE 8081


