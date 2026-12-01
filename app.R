# Pacotes necessarios ###################################################################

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
if (!require(geobr)) install.packages('geobr'); library(geobr)
if (!require(nowcaster)) install.packages('nowcaster'); library(nowcaster)
if (!require(MMWRweek)) install.packages('MMWRweek'); library(MMWRweek)

# Script necessarios ###################################################################
source('aux_funcs.R', encoding = "UTF-8") # funções auxiliares para fazer plots + outros
#source('aux_funcs-2.R', encoding = "UTF-8") # (não usar: as funções das bandas agora estão em aux_funcs.R)
source("server.R", encoding = "UTF-8") # o server propiamente dito
source("ui.R", encoding = "UTF-8") # estilo ui do dash (já definido)

# Processamento basico #################################################################
data <- load_data()
data <- process_agravo(data)
spatial_scale <- process_spatial_scale(data)

# Prenchendo as caixas com informação #################################################
agravo_translate <- translate_agravo(get_agravo(data))
spatial_scale_translate <- translate_spatial_scale(spatial_scale)
spatial_scale_unit <- get_spatial_unit(spatial_scale)
last_update <- format(max(data$DT_DIGITA, na.rm = T), "%d/%m/%Y")
first_not <- min(data$DT_NOTIFIC, na.rm = T)
last_not <- max(data$DT_NOTIFIC, na.rm = T)
epi_first_not <-  paste0('SE ', epiweek(first_not), '/', epiyear(first_not)) 
epi_last_not <-  paste0('SE ', epiweek(last_not), '/', epiyear(last_not)) 
epi_not <- paste0(epi_first_not, ' - ', epi_last_not)

# Fazendo nowcasting #################################################################
nowcast_res <- do_nowcasting(data)

# Calculando bandas estatísticas #####################################################
# Uma única região; bandas para a temporada mais recente

n_samples <- 2000
set.seed(123456)
start_week    <- get_start_week(agravo_translate)
dat           <- sinan_to_dat(data, start = start_week)
target_season <- latest_season(dat, start = start_week)

samples  <- forecast_bands(dat, target_season, M = n_samples)
observed <- observed_season(dat, target_season)
bands    <- weekly_bands(samples, target_season, observed, start = start_week) |>
  left_join(nowcast_to_season(nowcast_res, target_season, start_week), by = "week")
totals   <- season_bands(samples, observed)

# Rendering o dashboard com shiny ######################################################
shinyApp(ui = ui, server = server)