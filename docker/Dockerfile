FROM rocker/shiny:4.5.3

ENV DEBIAN_FRONTEND=noninteractive \
    CRAN=https://cloud.r-project.org

# System libraries needed by Shiny/R packages.
RUN apt-get update && apt-get install -y --no-install-recommends \
    libcurl4-openssl-dev \
    libssl-dev \
    libxml2-dev \
    libfontconfig1-dev \
    libcairo2-dev \
    libxt-dev \
    libharfbuzz-dev \
    libfribidi-dev \
    libfreetype6-dev \
    libpng-dev \
    libjpeg-dev \
    libtiff5-dev \
    zlib1g-dev \
    libicu-dev \
    libgit2-dev \
    libglpk40 \
    libglpk-dev \
    make \
    g++ \
    gcc \
    gfortran \
    ca-certificates \
    && rm -rf /var/lib/apt/lists/*

# Base R tooling used by the dependency installer.
RUN R -q -e "install.packages(c('shiny','remotes','renv','pak','jsonlite'), repos=Sys.getenv('CRAN'))"

# Shiny configuration.
COPY docker/shiny-server.conf /etc/shiny-server/shiny-server.conf
COPY docker/install_packages.R /opt/install_packages.R

# Copy apps into the image.
COPY apps/OpenITI_NgramReader /srv/shiny-server/OpenITI_NgramReader
COPY apps/adhfais_app2 /srv/shiny-server/adhfais_app2

# Install app dependencies at build time.
RUN Rscript /opt/install_packages.R /srv/shiny-server/OpenITI_NgramReader /srv/shiny-server/adhfais_app2

# Permissions for the shiny runtime user.
RUN chown -R shiny:shiny /srv/shiny-server /var/lib/shiny-server /var/log/shiny-server

EXPOSE 3838

CMD ["/usr/bin/shiny-server"]
