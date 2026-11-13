# Server para o dashboard ######################################################

server <- function(input, output, session) {
  
  output$side <- renderMenu({
    
    sidebarMenu(
      id = "sidebar",
      # Abas ####
      menuItem(
        text = "Nowcasting",
        tabName = "nowcasting",
        icon = icon("chart-line"),
        selected = TRUE
      ),
      menuItem(
        text = "Bandas epidemicas",
        tabName = "bandas-epi",
        icon = icon("map-location")
      ),
      menuItem(
        text = "Perfil epidemiológico",
        tabName = "perfil-epi",
        icon = icon("person")
      ),
      menuItem(
        text = "Mapas",
        tabName = "mapas",
        icon = icon("map")
      )
    )
  })
  
  output$body <- renderUI({
    
    tabItems(
      
      tabItem(tabName = 'nowcasting'),
      tabItem(tabName = 'bandas-epi'),
      tabItem(tabName = 'perfil-epi'),
      tabItem(tabName = 'mapas')
    
      )
  
    })
  
}