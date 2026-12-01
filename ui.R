library(shiny)
library(bs4Dash)

# Cabeçalho (com o menu no topo) ####
head <- bs4DashNavbar(
  title = dashboardBrand(
    title = tags$span("Dashboard ", tags$b("VigiR"))
  ),
  fixed = TRUE,   # barra fixa no topo ao rolar a página
  
  # Abas ####
  navbarMenu(
    id = "navmenu",
    navbarTab(text = "Nowcasting",            tabName = "nowcasting", icon = icon("chart-line")),
    navbarTab(text = "Canal endemico",     tabName = "bandas-epi", icon = icon("map-location")),
    navbarTab(text = "Perfil epidemiológico", tabName = "perfil-epi", icon = icon("person")),
    navbarTab(text = "Mapas",                 tabName = "mapas",      icon = icon("map")),
    navbarTab(text = "Informações técnicas",  tabName = "info",      icon = icon("magnifying-glass"))
  )
)

# Sem barra lateral: o menu fica no topo
side <- bs4DashSidebar(disable = TRUE)


# Rodapé ####
foot <- dashboardFooter(
  left  = tags$span("Pacote ", tags$b("VigiR")),
  right = tags$span(format(Sys.Date(), "%Y"))
)


# CORPO DO DASH ####
body <- dashboardBody(
  
  box(
    width = 12,
    collapsible = FALSE,
    class = "resumo",
    div(
      class = "row",
      div(class = "col-6 col-md", valueBoxOutput("vb_agravo",  width = NULL)),
      div(class = "col-6 col-md", valueBoxOutput("vb_escala",  width = NULL)),
      div(class = "col-12 col-md", valueBoxOutput("vb_nome",  width = NULL)),
      div(class = "col-6 col-md", valueBoxOutput("vb_periodo", width = NULL)),
      div(class = "col-6 col-md", valueBoxOutput("vb_update",  width = NULL))
    )
  ),
  
  # As abas ficam aqui (e não num renderUI), para a primeira abrir já ativa
  tabItems(
    tabItem(tabName = 'nowcasting',
            fluidRow(
              box(
                title = "Casos notificados e estimados por semana epidemiológica",
                width = 12,                # 12 = full width; 6 = half
                plotlyOutput("plot_nowcasting", height = "400px")
              )
            )),
    tabItem(tabName = 'bandas-epi',
            fluidRow(
              box(
                title = "Canal endêmico da temporada mais recente",
                width = 12,
                plotlyOutput("plot_bands", height = "450px")
              )
            )),
    tabItem(tabName = 'perfil-epi'),
    tabItem(tabName = 'mapas')
  ),
  
  tags$head(
    tags$style(HTML("

    /* 1. Remove o rodapé (footer) */
    .small-box .small-box-footer {
      display: none !important;
    }

    /* 2. Centraliza o conteúdo (Número e Texto) */
    .small-box .inner {
      text-align: center !important;
      padding-top: 20px !important; /* Ajusta o respiro no topo */
    }

    /* 3. Ajusta o ícone para não atropelar o texto centralizado */
    .small-box .icon {
      display: none !important; /* Oculta o ícone para focar 100% no texto */
    }

    /* 4. Estilização do Número (h3) */
    .small-box .inner h3 {
      font-size: 50rem !important;
      margin-bottom: 5px !important;
    }

    /* 5. Estilização do Subtítulo (p) */
    .small-box .inner p {
      font-size: 1.2rem !important;
      font-weight: 500 !important;
      padding: 0 10px; /* Margem lateral para o texto não encostar na borda */
      line-height: 1.2;
    }

    /* 6. Rodapé do dashboard */
    .main-footer {
      background: transparent;
      border-top: 1px solid #E5E7EB;
      color: #6B7280;
      font-size: .875rem;
    }

    /* 7. Marca no topo */
    /* com a navbar fixa, o AdminLTE deixa a marca 'position: fixed' com
       largura de sidebar, por isso ela ficava por cima das abas */
    .main-header .brand-link {
      position: static !important;
      width: auto !important;
      display: flex !important;
      align-items: center;
      white-space: nowrap;
      border-bottom: none !important;
      font-size: 1.4rem;
      padding: .5rem 2rem .5rem 1rem !important;
      color: #000 !important;
    }
    .main-header .brand-link:hover {
      color: #000 !important;
    }
    .main-header.navbar {
      align-items: center;
    }

    /* 8. Abas no topo: ícone e texto na mesma linha */
    .main-header .navbar-nav .nav-link {
      display: flex;
      align-items: center;
      gap: .45rem;
      font-size: 1.05rem;
      margin: 0 .25rem;
      border-radius: 8px;
    }
    .main-header .navbar-nav .nav-link p {
      margin: 0;
    }

    /* 9. Aba ativa e hover */
    .main-header .navbar-nav .nav-link:hover {
      background-color: rgba(0, 123, 255, .08);
    }
    .main-header .navbar-nav .nav-link.active {
      background-color: #007bff;
      color: #fff !important;
    }
    
    /* 10. Caixinhas do resumo */
    .resumo .small-box {
      margin-bottom: 0;
    }
    .resumo .small-box .inner {
      padding: 8px 6px !important;
    }
    .resumo .small-box .inner h3 {
      font-size: 1.3rem !important;
      margin-bottom: 2px !important;
      white-space: normal;
    }
    .resumo .small-box .inner p {
      font-size: .8rem !important;
      margin-bottom: 0;
    }
    
    /* 11. Títulos das caixas centralizados */
    .card .card-header {
      position: relative;
    }
    .card .card-header .card-title {
      float: none !important;
      display: block;
      width: 100%;
      text-align: center !important;
    }
    .card .card-header .card-tools {
      position: absolute;
      right: 1.25rem;
      top: 50%;
      transform: translateY(-50%);
    }
    
    /* 12. Value boxes brancas */
    .small-box {
      background-color: #FFFFFF !important;
      color: #1F2937 !important;
      border: 1px solid #E5E7EB;
      box-shadow: none;
    }
    .small-box .inner p {
      color: #6B7280;
    }

  "))
  )
  
)


# Integração ####
ui <- bs4DashPage(head, side, body, footer = foot, help = NULL, dark = NULL)