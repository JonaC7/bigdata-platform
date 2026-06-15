FROM rocker/tidyverse:4.3.2

RUN apt-get update && apt-get install -y \
    libfontconfig1-dev libharfbuzz-dev libfribidi-dev \
    && rm -rf /var/lib/apt/lists/*

RUN R -e "install.packages(c('shiny','shinydashboard','shinyFiles','jsonlite','DT','lubridate'), repos='https://cloud.r-project.org')"

RUN wget -q https://download3.rstudio.org/ubuntu-18.04/x86_64/shiny-server-1.5.22.1017-amd64.deb \
    && dpkg -i shiny-server-1.5.22.1017-amd64.deb \
    && rm shiny-server-1.5.22.1017-amd64.deb

COPY processor/ /processor/
COPY frontend/ /srv/shiny-server/bigdata/

RUN echo 'run_as shiny;\nserver {\n  listen 3838;\n  location /bigdata {\n    site_dir /srv/shiny-server/bigdata;\n    log_dir /var/log/shiny-server;\n    directory_index off;\n  }\n}' > /etc/shiny-server/shiny-server.conf

EXPOSE 3838
CMD ["/usr/bin/shiny-server"]
