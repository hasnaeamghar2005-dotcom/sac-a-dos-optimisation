FROM rocker/r-ver:4.6.1

COPY --from=python:3.13.17-slim-bookworm /usr/local /usr/local

RUN ldconfig

RUN apt-get update && apt-get install -y \
    libpng-dev \
    libuv1-dev \
    libcurl4-openssl-dev \
    libssl-dev \
    libxml2-dev \
    && rm -rf /var/lib/apt/lists/*

RUN R -q -e "install.packages(c('shiny', 'bslib', 'reticulate', 'DT', 'ggplot2', 'plotly'), repos='https://cloud.r-project.org')"

ENV RETICULATE_PYTHON=/usr/local/bin/python3.13

WORKDIR /app

COPY . /app

EXPOSE 3838

CMD ["R", "-q", "-e", "shiny::runApp('/app', host='0.0.0.0', port=as.numeric(Sys.getenv('PORT', '3838')))" ]
