setwd("D:/new_project")

library(blastula)
library(shiny)
library(bslib)
library(ggplot2)
library(DBI)
library(RSQLite)
library(DT)
library(readxl)
library(openxlsx)
library(httr)

source("database_helper.R")
source("ui_layouts.R")
source("server_logic.R")

ui <- fluidPage(
  theme = bslib::bs_theme(bootswatch = "flatly"),
  uiOutput("display_router")
)

server <- function(input, output, session) {
  register_server_core(input, output, session)
}

shinyApp(ui = ui, server = server)