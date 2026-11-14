# Server para o dashboard ######################################################
library(shiny)
library(bs4Dash)

server <- function(input, output, session) {

  # Resumo ####
  caixa <- function(valor, legenda) {
    valueBox(value = valor, subtitle = legenda)
  }
  
  output$vb_agravo  <- renderValueBox(caixa("—", "Agravo"))              # TODO: ex. "Dengue"
  output$vb_escala  <- renderValueBox(caixa("—", "Escala de análise"))   # TODO: ex. "Estadual"
  output$vb_periodo <- renderValueBox(caixa("—", "Período de análise"))  # TODO: ex. "01/2025 – 11/2026"
  output$vb_update  <- renderValueBox(caixa("—", "Última atualização"))  # TODO: ex. format(max(dados$dt_notific), "%d/%m/%Y")
  output$vb_total   <- renderValueBox(caixa("—", "Total de casos"))      # TODO: ex. format(nrow(dados), big.mark = ".")
  
  output$plot_nowcasting <- renderPlotly({
    plot_nowcasting(data)
  })
  
  
}