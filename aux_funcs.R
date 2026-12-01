# Mappings from state/municipality numbers to names ###############################
ufs <- read_state(year = 2020, showProgress = FALSE) |>
  st_drop_geometry() |>
  transmute(
    cod_uf      = as.integer(code_state),
    sigla_uf    = abbrev_state,
    name_uf     = name_state
  )

muns <- read_municipality(year = 2020, showProgress = FALSE) |>
  mutate(code_muni_6 = substr(code_muni, 1, 6)) %>%
  st_drop_geometry() |>
  transmute(
    code_muni      = as.integer(code_muni_6),
    name_muni     = name_muni
  )

# General functions for data processing #######################################

load_data <- function(){
  
  file <- list.files('data/', pattern = '*.csv', full.names = TRUE)[1]
  data <- read.csv(file)
  data <- data %>% mutate(DT_SIN_PRI = as.Date(DT_SIN_PRI),
                          DT_NOTIFIC = as.Date(DT_NOTIFIC),
                          DT_DIGITA = as.Date(DT_DIGITA))
  data <- data %>% filter(DT_NOTIFIC <= Sys.Date(),                      
         DT_SIN_PRI <= DT_NOTIFIC,                     
         DT_NOTIFIC - DT_SIN_PRI <= 365,               
         DT_SIN_PRI >= as.Date("2015-01-01"))
  return(data)
  
}

get_agravo <- function(data){
  
  agravo <- NA
  list_agravo <- unique(data$ID_AGRAVO)
  list_agravo <- list_agravo[!is.na(list_agravo)]
  if(length(list_agravo) == 1){
    if(list_agravo == 'A90'){
      agravo <- list_agravo[1]
    }else{
      print('Agravo sem suporte atualmente')
    }
  }else{
    print('Mais de um agravo, sem suporte atualmente')
  }
  return(agravo)
  
}

translate_agravo <- function(agravo){
  
  translation <- 'NA'
  
  if(agravo == 'A90'){
    translation <- 'Dengue'
  }
  
  return(translation)
  
}

process_agravo <- function(data){
  
  agravo <- get_agravo(data)

  if(agravo == 'A90'){
    data <- data %>% filter(CLASSI_FIN %in% c(10,11,12))
    return(data)
  }
  return(NA)
  
}

process_spatial_scale <- function(data){
  
  list_states <- unique(data$SG_UF)
  list_states <- list_states[!is.na(list_states)]
  
  list_muns <- unique(data$ID_MN_RESI)
  list_muns <- list_muns[!is.na(list_muns)]
  
  spatial_scale <- NA
  
  # if all 27 states, the scale is Brasil as a whole
  if(length(list_states) == 27){
    
    print('Escala de analise e o Brasil como um todo')
    spatial_scale <- 0
    
  }else if(length(list_states) == 1 & length(list_muns) > 1){
    
    cod_state <- list_states[1]
    name_state <- ufs$name_uf[ufs$cod_uf == cod_state]  
    sigla_state <- ufs$sigla_uf[ufs$cod_uf == cod_state] 
    print(paste0('Escala de analise e o Estado de ', name_state, ' (', sigla_state ,')'))
    spatial_scale <- cod_state
    
  }else if(length(list_muns) == 1){
    
    cod_mun <- list_muns[1]
    name_mun <- muns$name_muni[muns$code_muni == cod_mun]  
    print(paste0('Escala de analise e o municipio de ', name_mun, ' (', cod_mun ,')'))
    spatial_scale <- cod_mun
    
  }else{
    print('Escala de analise nao identificada')
  } 
  
  return(spatial_scale)
  
}


translate_spatial_scale <- function(spatial_scale){
  
  translation <- 'NA'
  spatial_scale <- as.character(spatial_scale)
  
  if(nchar(spatial_scale) == 1){
    translation <- 'Brasil'
  }else if(nchar(spatial_scale) == 2){
    translation <- 'Estadual'
  }else if(nchar(spatial_scale) == 6){
    translation <- 'Municipal'
  }
  
  return(translation)
  
}

get_spatial_unit <- function(spatial_scale){

  spatial_unit <- NA
    
  if(spatial_scale == 0){
    
    spatial_unit <- 'Brasil'
    
  }else if(nchar(as.character(spatial_scale)) == 2){
    
    spatial_unit <- ufs$name_uf[ufs$cod_uf == spatial_scale]  
  
  }else if(nchar(as.character(spatial_scale)) == 6){
  
    spatial_unit <- muns$name_muni[muns$code_muni == spatial_scale]
  
  }

  return(spatial_unit)
  
}


# Nowcasting functions #######################################

do_nowcasting <- function(data){
  
  nowcast_res <- nowcasting_inla(dataset = data, 
                                 date_onset = "DT_SIN_PRI", 
                                 date_report = "DT_DIGITA", 
                                 data.by.week = T)
  return(nowcast_res)
  
}

plot_nowcasting <- function(data, nowcast_res, dias_foco = 270){
  
  dados_by_week <- data %>% 
    mutate(epiweek = epiweek(DT_SIN_PRI),
           epiyear = epiyear(DT_SIN_PRI)) %>%
    mutate(dt_event = MMWRweek2Date(MMWRyear = epiyear, MMWRweek = epiweek)) %>%
    group_by(dt_event) %>%
    summarise(observed = n())
  
  #dados_by_week <- nowcast_res$data |> 
  #  dplyr::group_by(dt_event) |> 
  #  dplyr::reframe(observed = sum(Y, na.rm = TRUE))
  
  total <- nowcast_res$total |> 
    dplyr::mutate( 
      hover = paste0(
        "Nowcasting: ", round(Median),
        " (", round(LI), "–", round(LS), ")"
      )
    )
  
  # Initial focus window (user can zoom out afterwards)
  fim    <- max(c(total$dt_event))
  inicio <- fim - dias_foco
  
  # Initial y-axis range based only on the focus window
  y_max <- max(
    dados_by_week$observed[dados_by_week$dt_event >= inicio],
    total$LS[total$dt_event >= inicio],
    na.rm = TRUE
  ) * 1.05
  
  plot_ly() |> 
    # Credible interval
    add_ribbons(
      data = total, x = ~dt_event, ymin = ~LI, ymax = ~LS,
      fillcolor = "rgba(127,127,127,0.2)",
      line = list(color = "transparent"),
      name = "IC", showlegend = FALSE, hoverinfo = "skip"
    ) |> 
    # Observed
    add_lines(
      data = dados_by_week, x = ~dt_event, y = ~observed,
      name = "Observado",
      line = list(color = "black"),
      hovertemplate = "Notificado: %{y}<extra></extra>"
    ) |> 
    # Nowcasting (median)
    add_lines(
      data = total, x = ~dt_event, y = ~Median,
      name = "Estimado",
      line = list(color = "#7F7F7F"),
      text = ~hover,
      hovertemplate = "%{text}<extra></extra>"
    ) |> 
    layout(
      hovermode = "x unified",
      xaxis = list(
        title       = "Semana epidemiológica",
        type        = "date",
        range       = as.character(c(inicio, fim)),
        dtick       = 14 * 86400000,          # 2 weeks, in ms
        tickformat  = "%V/%y",
        hoverformat = "%d/%m/%Y (sem. %V)",
        tickangle   = -90,
        showline = TRUE, mirror = TRUE, linecolor = "black",
        gridcolor = "#EBEBEB"
      ),
      yaxis = list(
        title = "Número de casos",
        range = c(0, y_max),
        showline = TRUE, mirror = TRUE, linecolor = "black",
        gridcolor = "#EBEBEB",
        zeroline = FALSE
      ),
      legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.3)
    )
}

# Statistical bands code ##########################################

get_start_week <- function(agravo_translate){
  
  start_week <- NA
  if(agravo_translate == 'Dengue'){
    start_week <- 41
  }
  return(start_week)
  
}




