FROM rocker/r-ver:4.4.1

RUN apt-get update && apt-get install -y \
    cmake make g++ \
    libzstd-dev libbrotli-dev liblz4-dev libsnappy-dev libssl-dev \
    libutf8proc-dev libthrift-dev zlib1g-dev \
    && rm -rf /var/lib/apt/lists/*

RUN Rscript -e "install.packages('arrow', repos='https://cloud.r-project.org')"

RUN Rscript -e "install.packages(c('dplyr', 'readr', 'ggplot2'), repos='https://cloud.r-project.org')"

WORKDIR /project

CMD ["R"]
