# OpenITI Corpus Analysis Apps

This package builds a single Shiny Server container that serves two apps at through the following routes:

- `/OpenITI_NgramReader/`
- `/t10BookClassifier/`

Both R apps have been developed by Maxim Romanov.

Docker image: https://hub.docker.com/repository/docker/eis1600/openiti-corpus-analysis

## Build

From the project root:

```sh
docker build -f docker/Dockerfile -t eis1600/openiti-corpus-analysis:latest .
```

## Host nginx configuration

Add these locations on the host nginx into the existing TLS server block:

```
location = /OpenITI_NgramReader {
    return 301 /OpenITI_NgramReader/;
}

location /OpenITI_NgramReader/ {
    proxy_pass http://127.0.0.1:13838/OpenITI_NgramReader/;
    proxy_http_version 1.1;
    proxy_set_header Upgrade $http_upgrade;
    proxy_set_header Connection "upgrade";
    proxy_set_header Host $host;
    proxy_set_header X-Real-IP $remote_addr;
    proxy_set_header X-Forwarded-For $proxy_add_x_forwarded_for;
    proxy_set_header X-Forwarded-Proto $scheme;
    proxy_read_timeout 300s;
}

location = /t10BookClassifier {
    return 301 /t10BookClassifier/;
}

location /t10BookClassifier/ {
    proxy_pass http://127.0.0.1:13838/t10BookClassifier/;
    proxy_http_version 1.1;
    proxy_set_header Upgrade $http_upgrade;
    proxy_set_header Connection "upgrade";
    proxy_set_header Host $host;
    proxy_set_header X-Real-IP $remote_addr;
    proxy_set_header X-Forwarded-For $proxy_add_x_forwarded_for;
    proxy_set_header X-Forwarded-Proto $scheme;
    proxy_read_timeout 300s;
}
```

## Run on a host

Bind the container to localhost on a non-conflicting port:

```sh
docker run -d \
  --name corpus-analysis-apps \
  --restart unless-stopped \
  -p 127.0.0.1:13838:3838 \
  eis1600/openiti-corpus-analysis:latest
```

Check the apps are running:

```sh
curl http://127.0.0.1:13838/OpenITI_NgramReader/

curl http://127.0.0.1:13838/t10BookClassifier/
```

## How to run without docker

These instructions are for deploying the two apps directly on a Linux server with Shiny Server and Nginx:

- `/OpenITI_NgramReader/` serves `apps/OpenITI_NgramReader`
- `/t10BookClassifier/` serves `apps/adhfais_app2`

### 1. Install system dependencies

Install R, the libraries required by the app packages, and a few deployment tools:

```sh
sudo apt update
sudo apt install -y \
  r-base \
  gdebi-core \
  nginx \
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
  ca-certificates
```

### 2. Install Shiny Server

Download the current Shiny Server Open Source `.deb` package for your Linux distribution from Posit, then install it:

- Product page: https://posit.co/products/open-source/shiny-server/
- Getting started guide: https://support.posit.co/hc/en-us/articles/235713407-Getting-Started-with-Shiny-Server

```sh
sudo gdebi -n /path/to/shiny-server-<version>-amd64.deb
```

Enable the service:

```sh
sudo systemctl enable shiny-server
sudo systemctl start shiny-server
```

### 3. Deploy the apps from this repository

Copy this repository to the server, then place the two app directories where Shiny Server expects them:

```sh
sudo mkdir -p /srv/shiny-server
sudo cp -R apps/OpenITI_NgramReader /srv/shiny-server/OpenITI_NgramReader
sudo cp -R apps/adhfais_app2 /srv/shiny-server/adhfais_app2
```

Install the R tooling used by the repo installer:

```sh
sudo R -q -e "install.packages(c('shiny','remotes','renv','pak','jsonlite'), repos='https://cloud.r-project.org')"
```

Install the app dependencies with the script already included in this repository.

```sh
sudo Rscript docker/install_packages.R \
  /srv/shiny-server/OpenITI_NgramReader \
  /srv/shiny-server/adhfais_app2
```

Set ownership for the Shiny runtime user:

```sh
sudo chown -R shiny:shiny /srv/shiny-server /var/lib/shiny-server /var/log/shiny-server
```

### 4. Configure Shiny Server

Copy the Shiny Server Configuration for both routes:

```sh
sudo cp docker/shiny-server.conf /etc/shiny-server/shiny-server.conf
sudo systemctl restart shiny-server
```

Verify that Shiny Server is listening and serving the apps locally:

```sh
sudo systemctl status shiny-server
curl -I http://127.0.0.1:3838/OpenITI_NgramReader/
curl -I http://127.0.0.1:3838/t10BookClassifier/
```

If anything fails, check the Shiny logs in `/var/log/shiny-server/`.

### 5. Configure Nginx as reverse proxy

Add these locations to the relevant TLS server block in your Nginx site config:

```nginx
location = /OpenITI_NgramReader {
    return 301 /OpenITI_NgramReader/;
}

location /OpenITI_NgramReader/ {
    proxy_pass http://127.0.0.1:3838/OpenITI_NgramReader/;
    proxy_http_version 1.1;
    proxy_set_header Upgrade $http_upgrade;
    proxy_set_header Connection "upgrade";
    proxy_set_header Host $host;
    proxy_set_header X-Real-IP $remote_addr;
    proxy_set_header X-Forwarded-For $proxy_add_x_forwarded_for;
    proxy_set_header X-Forwarded-Proto $scheme;
    proxy_read_timeout 300s;
}

location = /t10BookClassifier {
    return 301 /t10BookClassifier/;
}

location /t10BookClassifier/ {
    proxy_pass http://127.0.0.1:3838/t10BookClassifier/;
    proxy_http_version 1.1;
    proxy_set_header Upgrade $http_upgrade;
    proxy_set_header Connection "upgrade";
    proxy_set_header Host $host;
    proxy_set_header X-Real-IP $remote_addr;
    proxy_set_header X-Forwarded-For $proxy_add_x_forwarded_for;
    proxy_set_header X-Forwarded-Proto $scheme;
    proxy_read_timeout 300s;
}
```

Then validate and reload Nginx:

```sh
sudo nginx -t
sudo systemctl reload nginx
```
    }


Restart shiny-server:

```shell
sudo systemctl restart shiny-server nginx
```
