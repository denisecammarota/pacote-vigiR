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
# Uma única região (a base já vem filtrada). As bandas são estimadas para a
# temporada mais recente, treinando o modelo só com as temporadas anteriores.

band_labels <- c("Abaixo da mediana (típico)",
                 "Moderadamente alto (razoavelmente típico)",
                 "Alto (atípico)",
                 "Excepcionalmente alto (muito atípico)")

band_colours <- c("#4C9F70", "#E6C35C", "#E07B39", "#B5332E")

get_start_week <- function(agravo_translate){
  
  start_week <- NA
  if(agravo_translate == 'Dengue'){
    start_week <- 41
  }
  return(start_week)
  
}

season_label <- function(date, start) {
  ew <- epiweek(date); ey <- epiyear(date)
  ifelse(ew < start,
         paste(ey - 1, ey, sep = "-"),
         paste(ey, ey + 1, sep = "-"))
}


week_of_season <- function(date, start) {
  ew <- epiweek(date)
  ew[ew == 53] <- 52
  ifelse(ew >= start,
         ew - start + 1,
         52 - start + 1 + ew)
}


ew1_start <- function(y) {
  jan4 <- as.Date(paste0(y, "-01-04"))
  jan4 - (wday(jan4) - 1)          # wday: Sunday = 1
}

season_dates <- function(season, start) {
  y0 <- as.numeric(substr(season, 1, 4))
  ew1_start(y0) + 7 * (start - 1) + 7 * (0:51)
}


sinan_to_dat <- function(df, start) {
  
  weekly <- df |>
    mutate(DT_SIN_PRI = as.Date(DT_SIN_PRI),
           epiweek    = epiweek(DT_SIN_PRI),
           epiyear    = epiyear(DT_SIN_PRI),
           date       = ew1_start(epiyear) + 7 * (epiweek - 1)) |>   # MMWR Sunday
    count(date, name = "cases")
  
  # all weeks from the first season start onwards, weeks without cases = 0
  all_weeks   <- seq(min(weekly$date), max(weekly$date), by = "week")
  first_start <- all_weeks[epiweek(all_weeks) == start][1]
  
  tibble(date = all_weeks[all_weeks >= first_start]) |>
    left_join(weekly, by = "date") |>
    mutate(cases   = replace_na(cases, 0),
           epiweek = epiweek(date),
           epiyear = epiyear(date),
           week    = week_of_season(date, start),
           year    = season_label(date, start)) |>
    select(date, epiweek, epiyear, cases, week, year)
}


# Temporada mais recente = a que contém a última semana com dados
latest_season <- function(dat, start) {
  season_label(max(dat$date), start)
}


observed_season <- function(dat, season) {
  dat |>
    filter(year == season) |>
    group_by(week) |>
    summarise(cases = sum(cases), .groups = "drop")
}


formula_bands <- cases ~ 1 +
  f(week, model = "rw2", constr = TRUE, cyclic = TRUE,
    hyper = list(prec = list(prior = "pc.prec", param = c(3, 0.01)))) +
  f(year, model = "iid", constr = TRUE,
    hyper = list(prec = list(prior = "pc.prec", param = c(3, 0.01))))


forecast_bands <- function(dat, target_season, M = 2000) {
  
  train <- dat |>
    filter(year < target_season) |>          # only seasons before the target
    select(week, year, cases) |>
    mutate(target = FALSE)
  
  d <- bind_rows(
    train,
    tibble(week = 1:52, year = target_season, cases = NA_real_, target = TRUE)
  )
  idx <- which(d$target)
  
  fit <- INLA::inla(formula_bands, data = d, family = "nbinomial",
                    control.predictor = list(link = 1, compute = TRUE),
                    control.compute   = list(config = TRUE))
  
  post <- INLA::inla.posterior.sample(n = M, result = fit)
  
  map_dfr(seq_along(post), function(m) {
    s    <- post[[m]]
    lp   <- s$latent[grep("^Predictor:", rownames(s$latent))]   # linear predictor
    size <- s$hyperpar[grep("size", names(s$hyperpar))]         # NB size
    tibble(sample = m,
           week   = 1:52,
           values = rnbinom(52, mu = exp(lp[idx]), size = size))
  })
}


weekly_bands <- function(samples, target_season, observed = NULL, start) {
  out <- samples |>
    group_by(week) |>
    summarise(q50 = quantile(values, 0.50),
              q75 = quantile(values, 0.75),
              q90 = quantile(values, 0.90),
              .groups = "drop") |>
    mutate(date = season_dates(target_season, start)[week])
  if (!is.null(observed))
    out <- left_join(out, observed, by = "week")
  out
}


season_bands <- function(samples, observed = NULL) {
  out <- samples |>
    group_by(sample) |>
    summarise(total = sum(values), .groups = "drop") |>
    summarise(q50 = quantile(total, 0.50),
              q75 = quantile(total, 0.75),
              q90 = quantile(total, 0.90))
  if (is.null(observed)) return(out)
  
  # computed outside mutate(): inside it, `observed` would refer to the new column
  obs_total <- sum(observed$cases)
  obs_weeks <- n_distinct(observed$week)
  
  # classification only meaningful when weeks_observed = 52
  out |>
    mutate(observed       = obs_total,
           weeks_observed = obs_weeks,
           classification = case_when(
             observed <= q50 ~ band_labels[1],
             observed <= q75 ~ band_labels[2],
             observed <= q90 ~ band_labels[3],
             TRUE            ~ band_labels[4]
           ))
}


# Nowcasting na escala da temporada (para sobrepor às bandas)
# Faz o casamento por semana epidemiológica, não pela data exata,
# para não depender de qual dia da semana o nowcaster usa em dt_event.
nowcast_to_season <- function(nowcast_res, season, start) {
  nowcast_res$total |>
    mutate(dt_event = as.Date(dt_event),
           year     = season_label(dt_event, start),
           week     = week_of_season(dt_event, start)) |>
    filter(year == season) |>
    group_by(week) |>              # semana 53 é somada à 52, como nas bandas
    summarise(now_med = sum(Median),
              now_li  = sum(LI),
              now_ls  = sum(LS),
              .groups = "drop")
}


# hex -> rgba com transparência (para o plotly)
hex_alpha <- function(hex, alpha) {
  v <- grDevices::col2rgb(hex)
  sprintf("rgba(%d,%d,%d,%s)", v[1], v[2], v[3], alpha)
}


plot_bands <- function(bands, title = NULL) {
  
  b <- bands |>
    arrange(date) |>
    mutate(hover = paste0(
      "Mediana: ", round(q50),
      "<br>P75: ", round(q75),
      "<br>P90: ", round(q90)
    ))
  has_obs <- "cases" %in% names(b)
  has_now <- "now_med" %in% names(b)
  top <- max(c(b$q90,
               if (has_obs) b$cases,
               if (has_now) b$now_ls), na.rm = TRUE) * 1.15
  
  # limites inferior/superior de cada banda
  lims <- list(
    list(lo = rep(0, nrow(b)), hi = b$q50),
    list(lo = b$q50,           hi = b$q75),
    list(lo = b$q75,           hi = b$q90),
    list(lo = b$q90,           hi = rep(top, nrow(b)))
  )
  
  p <- plot_ly()
  
  for (i in seq_along(band_labels)) {
    p <- p |>
      add_ribbons(
        x = b$date, ymin = lims[[i]]$lo, ymax = lims[[i]]$hi,
        name = band_labels[i],
        fillcolor = hex_alpha(band_colours[i], 0.7),
        line = list(color = "transparent"),
        hoverinfo = "skip"
      )
  }
  
  # traço invisível só para mostrar os limites das bandas no hover
  p <- p |>
    add_lines(
      x = b$date, y = b$q50,
      line = list(color = "transparent"),
      showlegend = FALSE,
      text = b$hover,
      hovertemplate = "%{text}<extra></extra>"
    )
  
  if (has_now) {
    bn <- b |>
      filter(!is.na(now_med)) |>
      mutate(hover_now = paste0("Estimado: ", round(now_med),
                                " (", round(now_li), "–", round(now_ls), ")"))
    p <- p |>
      add_ribbons(
        x = bn$date, ymin = bn$now_li, ymax = bn$now_ls,
        name = "IC do nowcasting",
        fillcolor = "rgba(60,60,60,0.25)",
        line = list(color = "transparent"),
        hoverinfo = "skip"
      ) |>
      add_lines(
        x = bn$date, y = bn$now_med,
        name = "Estimado (nowcasting)",
        line = list(color = "#3C3C3C", width = 2, dash = "dash"),
        text = bn$hover_now,
        hovertemplate = "%{text}<extra></extra>"
      )
  }
  
  if (has_obs) {
    p <- p |>
      add_lines(
        x = b$date, y = b$cases,
        name = "Notificado",
        line = list(color = "black", width = 2),
        hovertemplate = "Notificado: %{y}<extra></extra>"
      )
  }
  
  p |>
    layout(
      title = if (!is.null(title)) list(text = title, x = 0.5) else NULL,
      hovermode = "x unified",
      xaxis = list(
        title       = "Semana epidemiológica",
        type        = "date",
        range       = as.character(range(b$date)),
        dtick       = 14 * 86400000,          # 2 weeks, in ms
        tickformat  = "%V/%y",
        hoverformat = "%d/%m/%Y (sem. %V)",
        tickangle   = -90,
        showline = TRUE, mirror = TRUE, linecolor = "black",
        gridcolor = "#EBEBEB"
      ),
      yaxis = list(
        title = "Número de casos",
        range = c(0, top),
        showline = TRUE, mirror = TRUE, linecolor = "black",
        gridcolor = "#EBEBEB",
        zeroline = FALSE
      ),
      legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.3)
    )
}