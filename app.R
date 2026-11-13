if (!require(shiny)) install.packages('shiny'); require(shiny)
if (!require(shinydashboard)) install.packages('shinydashboard'); require(shinydashboard)
if (!require(shinyWidgets)) install.packages('shinyWidgets'); require(shinyWidgets)
if (!require(bs4Dash)) install.packages('bs4Dash'); require(bs4Dash)
if (!require(leaflet)) install.packages('leaflet');  library(leaflet)
if (!require(leafsync)) install.packages('leafsync');  library(leafsync)
if (!require(leaflet.extras)) install.packages('leaflet.extras'); library(leaflet.extras)
if (!require(plotly)) install.packages('plotly'); library(plotly)
if (!require(tidyverse)) install.packages('tidyverse'); library(tidyverse)
if (!require(sf)) install.packages('sf'); library(sf)
if (!require(gt)) install.packages('gt'); library(gt)
if (!require(lubridate)) install.packages('lubridate'); library(lubridate)
if (!require(gtsummary)) install.packages('gtsummary'); library(gtsummary)
if (!require(stringr)) install.packages('stringr'); library(stringr)

#source('aux_funcs.R', encoding = "UTF-8") # funções auxiliares para fazer plots
source("server.R", encoding = "UTF-8") # o server propiamente dito
source("ui.R", encoding = "UTF-8") # estilo ui do dash (já definido)

shinyApp(ui = ui, server = server)
