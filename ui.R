# Cabeçalho ####
head <- bs4DashNavbar(title = dashboardBrand(
  title = "Pacote VigiR"#,
  #status = 'primary'
)
)

side <- bs4DashSidebar(
  skin = "light",
  brandColor = "primary",
  title = "Dashboard",
  sidebarMenuOutput("side")
)


# Rodapé ####
foot <- dashboardFooter(
  left  = tags$span("Pacote ", tags$b("VigiR")),
  right = tags$span(format(Sys.Date(), "%Y"))
)


# CORPO DO DASH ####
body <- dashboardBody(
  
  uiOutput("body"),
  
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

  "))
  )
  
)


# Integração ####
ui <- bs4DashPage(head, side, body, footer = foot, help = NULL, dark = NULL)