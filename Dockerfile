FROM rocker/r-ver:4.4.2

RUN apt-get update && apt-get install -y --no-install-recommends \
    pandoc \
    libcurl4-openssl-dev \
    libssl-dev \
    libxml2-dev \
    libsqlite3-dev \
    libfontconfig1-dev \
    libfreetype6-dev \
    libpng-dev \
    libtiff5-dev \
    libjpeg-dev \
    zlib1g-dev \
    && rm -rf /var/lib/apt/lists/*

WORKDIR /app
COPY . /app

RUN Rscript -e 'install.packages("pak", repos = "https://cloud.r-project.org"); pak::local_install(".", upgrade = FALSE, ask = FALSE)'

ENV PHAROS_DB_PATH=/data/pharos.sqlite
ENV PHAROS_NO_AUTO_STOP=1
VOLUME ["/data"]
EXPOSE 3838

CMD ["Rscript", "-e", "pharos::run_pharos_app(host = '0.0.0.0', port = 3838, launch.browser = FALSE)"]
