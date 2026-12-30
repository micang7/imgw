FROM rocker/tidyverse:4.4.2

RUN apt-get update && apt-get install -y --no-install-recommends \
    libpq-dev \
    && rm -rf /var/lib/apt/lists/*

RUN R -e "install.packages(c('DBI', 'RPostgres', 'jsonlite'))"

WORKDIR /work

COPY .Renviron /work/.Renviron
COPY scraper.R /work/scraper.R

CMD ["Rscript", "scraper.R"]