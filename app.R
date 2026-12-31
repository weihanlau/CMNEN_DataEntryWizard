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


###################### UI & SERVER ######################

source("ui.R")
source("server.R")


###################### LAUNCH APP ######################

shinyApp(ui = ui, server = server)