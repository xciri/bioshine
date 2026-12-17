library(shiny)
library(bslib)
library(httr2)
library(dplyr)
library(ggplot2)
library(yaml)
library(bslib)

source("R/config.R")
source("R/api.R")
source("R/etl.R")
source("visualizations.R")
source("R/statistics.R")

source("ui.R")
source("server.R")

shinyApp(
  ui = ui,
  server = server
)
