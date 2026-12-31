FROM rocker/shiny:latest

RUN apt-get update && apt-get install -y --no-install-recommends \
    libcurl4-openssl-dev \
    libssl-dev \
    libxml2-dev \
    libpq-dev \
    && rm -rf /var/lib/apt/lists/*

RUN R -e "install.packages(c( \
    'shiny', \
    'DBI', \
    'RPostgres', \
    'pool', \
    'leaflet', \
    'dplyr', \
    'plotly' \
))"

RUN rm -rf /srv/shiny-server/*

COPY --chown=shiny:shiny ./app.R /srv/shiny-server/
COPY --chown=shiny:shiny ./R/ /srv/shiny-server/R/

COPY ./.Renviron /home/shiny/.Renviron

EXPOSE 3838

CMD ["/usr/bin/shiny-server"]