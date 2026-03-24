FROM rocker/shiny:4.2.2

RUN install2.r --error --skipinstalled \
    shinydashboard \
    shinyjs \
    dplyr \
    plotly \
    DT \
    crosstalk \
    writexl \
    readxl

COPY app.R /srv/shiny-server/app/app.R
COPY R/ /srv/shiny-server/app/R/

RUN chown -R shiny:shiny /srv/shiny-server/app

EXPOSE 3838

CMD ["/usr/bin/shiny-server"]
