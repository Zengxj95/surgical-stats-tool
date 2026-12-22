FROM rocker/shiny:4.4.2

# 系统依赖（readxl/officer 等编译需要）
RUN apt-get update && apt-get install -y --no-install-recommends \
      libxml2-dev libssl-dev libcurl4-openssl-dev \
      fonts-noto-cjk \
    && rm -rf /var/lib/apt/lists/*

# R 包：用 Posit Package Manager 的 Linux 二进制包加速
RUN Rscript -e "options(repos = c(CRAN = 'https://packagemanager.posit.co/cran/__linux__/jammy/latest')); \
  install.packages(c('shiny','shinydashboard','bslib','readxl','writexl', \
                     'ggplot2','survival','base64enc','officer','flextable','gridExtra'))"

WORKDIR /srv/app
COPY app.R ./
COPY R ./R
COPY data ./data
# templates/ only holds a pre-generated .xlsx; the app generates the template
# at runtime (R/template.R), so it is not required in the image.
COPY inst ./inst

EXPOSE 3838
USER shiny
# Respect $PORT when the platform injects one (e.g. Render), default 3838
CMD ["Rscript", "-e", "port <- as.integer(Sys.getenv('PORT', '3838')); shiny::runApp('/srv/app', host='0.0.0.0', port=port)"]
