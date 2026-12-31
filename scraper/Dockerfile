FROM rocker/r-ver:latest

ENV TZ=Europe/Warsaw

RUN apt-get update && apt-get install -y --no-install-recommends \
    libpq-dev \
    libcurl4-openssl-dev \
    libssl-dev \
    ca-certificates \
    tzdata \
  && rm -rf /var/lib/apt/lists/*

RUN R -e "install.packages(c( \
    'jsonlite', \
    'dplyr', \
    'lubridate', \
    'DBI', \
    'RPostgres', \
    'logger' \
))"

WORKDIR /work

COPY scraper.R /work/scraper.R

CMD ["Rscript", "scraper.R"]