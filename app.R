###################### PACKAGES ######################

library(shiny)
library(bslib)
library(DT)
library(openxlsx)
library(readr)
library(tidyverse)


###################### FUNCTIONS ######################

source("R/normalize_dates.R")
source("R/mapping.R")
source("R/transform_data.R")


###################### UI & SERVER ######################

source("app_ui.R")
source("app_server.R")


###################### LAUNCH APP ######################

shinyApp(ui = ui, server = server)