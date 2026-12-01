# Server para o dashboard ######################################################
library(shiny)
library(bs4Dash)

server <- function(input, output, session) {
  
  # Resumo ####
  caixa <- function(valor, legenda) {
    valueBox(value = valor, subtitle = legenda)
  }
  
  output$vb_agravo  <- renderValueBox(caixa(agravo_translate, "Agravo"))
  output$vb_escala  <- renderValueBox(caixa(spatial_scale_translate, "Escala de análise"))
  output$vb_nome   <- renderValueBox(caixa(spatial_scale_unit, "Unidade espacial"))  
  output$vb_periodo <- renderValueBox(caixa(epi_not, "Período de análise")) 
  output$vb_update  <- renderValueBox(caixa(last_update, "Última atualização")) 
  
  
  output$plot_nowcasting <- renderPlotly({
    plot_nowcasting(data, nowcast_res)
  })
  
  output$plot_bands <- renderPlotly({
    plot_bands(bands, title = paste("Temporada", target_season))
  })
  
  
}