library(sf)
library(dplyr)
library(lubridate)
library(ggplot2)
library(ggspatial)
library(purrr)

# ==============================================================================
# 1. CAMINHOS E DADOS BASE (Carregados apenas uma vez)
# ==============================================================================

dir_shapes   <- "/mnt/externo/mestrado_note/evapotranspiration_basin/data/shapes"
dir_results  <- "/mnt/externo/mestrado_note/evapotranspiration_basin/results"
caminho_base <- file.path(dir_results, "produto_evapo")
dir_out      <- file.path(dir_results, "plots_gerais")

uf_pr <- st_read(file.path(dir_shapes, "BR_UF_2022/BR_UF_2022.shp"), quiet = TRUE) %>%
  filter(SIGLA_UF == "PR") %>%
  st_transform(4326)

bacias_proj <- st_read(file.path(dir_shapes, "bacias_parana/bacias_agregadas/bacias_agregadas.shp"), quiet = TRUE) %>%
  st_transform(4326)

bbox_pr <- st_bbox(uf_pr)

# ==============================================================================
# 2. FUNÇÕES AUXILIARES REUTILIZÁVEIS
# ==============================================================================

# Lê arquivo .bin em ambiente isolado e retorna o data.frame sem poluir o GlobalEnv
ler_bin_df <- function(path, nomes_preferidos = NULL) {
  env <- new.env()
  objetos <- load(path, envir = env)
  
  alvo <- intersect(nomes_preferidos, objetos)
  if (length(alvo) > 0) return(env[[alvo[1]]])
  
  dfs <- Filter(is.data.frame, mget(objetos, envir = env))
  if (length(dfs) > 0) return(dfs[[1]])
  
  return(NULL)
}

# Lê o shapefile da bacia e calcula o centroide
carregar_geom_bacia <- function(cod, est, nome_exibicao) {
  path_shp <- file.path(caminho_base, cod, "whitebox_output", est, "delimitada.shp")
  if (!file.exists(path_shp)) return(NULL)
  
  shp  <- st_read(path_shp, quiet = TRUE) %>% st_make_valid() %>% st_transform(4326)
  cent <- st_centroid(st_union(shp)) %>% st_coordinates()
  
  list(
    shp  = shp %>% mutate(cod = cod, nome = nome_exibicao),
    meta = tibble(cod = cod, nome = nome_exibicao, cx = cent[1, "X"], cy = cent[1, "Y"])
  )
}

# Motor único para montagem e exportação do mapa com subgráficos embutidos
montar_mapa_com_insets <- function(dados_lista, caixas_pos, func_grob, limites, arquivo_saida, altura_img) {
  
  # Une todas as geometrias em um único objeto sf (renderização muito mais rápida)
  shps_unidos <- bind_rows(map(dados_lista, "shp"))
  
  # Prepara lista de camadas de setas e grobs
  camadas_insets <- map(dados_lista, function(item) {
    pos <- caixas_pos[[item$meta$cod]]
    g_sub <- func_grob(item$dados, item$meta$nome)
    
    list(
      annotate(
        "curve",
        x = item$meta$cx, y = item$meta$cy,
        xend = (pos$xmin + pos$xmax) / 2,
        yend = (pos$ymin + pos$ymax) / 2,
        curvature = pos$curv,
        arrow = arrow(length = unit(0.18, "cm"), type = "closed"),
        color = "#084081", linewidth = 0.6
      ),
      annotation_custom(
        grob = g_sub,
        xmin = pos$xmin, xmax = pos$xmax,
        ymin = pos$ymin, ymax = pos$ymax
      )
    )
  }) %>% flatten()

  p_final <- ggplot() +
    geom_sf(data = bacias_proj, fill = "gray96", color = "gray85", linewidth = 0.3, linetype = "dashed") +
    geom_sf(data = shps_unidos, fill = "#2b83ba", color = "#084081", linewidth = 0.6, alpha = 0.65) +
    camadas_insets +
    annotation_scale(
      location = "bl", width_hint = 0.14, style = "ticks",
      text_cex = 0.65, line_width = 0.4,
      pad_x = unit(0.45, "cm"), pad_y = unit(0.4, "cm")
    ) +
    annotation_north_arrow(
      location = "tl", which_north = "true",
      height = unit(0.65, "cm"), width = unit(0.45, "cm"),
      pad_x = unit(0.5, "cm"), pad_y = unit(0.5, "cm"),
      style = north_arrow_orienteering(fill = c("black", "black"), text_size = 0)
    ) +
    coord_sf(xlim = limites$x, ylim = limites$y, expand = FALSE) +
    theme_void() +
    theme(
      panel.background = element_rect(fill = "white", color = "gray80", linewidth = 0.5),
      plot.margin      = margin(8, 8, 8, 8)
    )

  print(p_final)
  ggsave(filename = arquivo_saida, plot = p_final, width = 14, height = altura_img, dpi = 600)
}

# ==============================================================================
# 3. FUNÇÕES DOS SUBGRÁFICOS (GROBS)
# ==============================================================================

criar_grob_serie <- function(df, nome_bacia) {
  col_data <- names(df)[tolower(names(df)) %in% c("data", "date", "dt")][1]
  names(df)[names(df) == col_data] <- "Data"
  df$Data <- as.Date(df$Data)
  
  if (!"exut" %in% names(df)) {
    col_val <- names(df)[sapply(df, is.numeric)][1]
    names(df)[names(df) == col_val] <- "exut"
  }

  # Agregação para escala mensal (soma em mm/mês; troque sum por mean se preferir média)
  df_mensal_grob <- df %>%
    mutate(Data = lubridate::floor_date(Data, "month")) %>%
    group_by(Data) %>%
    summarise(
      exut = if (all(is.na(exut))) NA_real_ else sum(exut, na.rm = TRUE),
      .groups = "drop"
    )

  p <- ggplot(df_mensal_grob, aes(x = Data, y = exut)) +
    geom_line(color = "#084081", linewidth = 0.4, alpha = 0.9) +
    scale_x_date(date_breaks = "4 years", date_labels = "%Y") +
    scale_y_continuous(expand = expansion(mult = c(0, 0.08))) +
    labs(title = nome_bacia, x = NULL, y = "mm/mês") +
    theme_minimal(base_size = 7.5) +
    theme(
      plot.title       = element_text(face = "bold", size = 8.5, color = "#084081", hjust = 0.5, margin = margin(b = 2)),
      axis.title.y     = element_text(size = 6.5, face = "bold", angle = 90, vjust = 0.5),
      axis.text        = element_text(size = 6.5),
      axis.ticks       = element_line(linewidth = 0.2, color = "gray60"),
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(color = "gray92", linewidth = 0.2),
      plot.background  = element_rect(fill = "white", color = "gray65", linewidth = 0.45),
      plot.margin      = margin(3, 5, 3, 3)
    )
  ggplotGrob(p)
}

criar_grob_climograma <- function(df, nome_bacia) {
  fator_escala <- 500 / 35
  meses_lab    <- c("J", "F", "M", "A", "M", "J", "J", "A", "S", "O", "N", "D")
  
  df       <- df %>% mutate(mes_f = factor(mes, levels = 1:12))
  df_linha <- df %>% distinct(mes_f, tmedia_clim)
  
  p <- ggplot(df, aes(x = mes_f)) +
    geom_boxplot(
      aes(y = plu_mensal),
      fill = "#74a9cf", color = "#084081", alpha = 0.65, width = 0.55, linewidth = 0.3,
      outlier.shape = 16, outlier.size = 0.6, outlier.alpha = 0.55, outlier.color = "#084081"
    ) +
    geom_line(
      data = df_linha, aes(x = mes_f, y = tmedia_clim * fator_escala, group = 1),
      color = "#99000d", linewidth = 0.6
    ) +
    geom_point(
      data = df_linha, aes(x = mes_f, y = tmedia_clim * fator_escala),
      color = "#99000d", size = 0.8
    ) +
    scale_x_discrete(labels = meses_lab) +
    scale_y_continuous(
      name = "P (mm)", breaks = seq(0, 450, by = 150),
      sec.axis = sec_axis(~ . / fator_escala, name = "T (°C)", breaks = seq(0, 30, by = 10))
    ) +
    coord_cartesian(ylim = c(0, 500)) +
    labs(title = nome_bacia, x = NULL) +
    theme_minimal(base_size = 9.5) +
    theme(
      plot.title         = element_text(face = "bold", size = 10.5, color = "#084081", hjust = 0.5, margin = margin(b = 3)),
      axis.title.y.left  = element_text(size = 8.5, face = "bold", color = "#084081", margin = margin(r = 3)),
      axis.text.y.left   = element_text(size = 8, color = "gray20"),
      axis.title.y.right = element_text(size = 8.5, face = "bold", color = "#99000d", margin = margin(l = 3)),
      axis.text.y.right  = element_text(size = 8, color = "#99000d"),
      axis.text.x        = element_text(size = 8, color = "gray20"),
      axis.ticks         = element_line(linewidth = 0.25, color = "gray50"),
      panel.grid.minor   = element_blank(),
      panel.grid.major   = element_line(color = "gray92", linewidth = 0.25),
      plot.background    = element_rect(fill = "white", color = "gray60", linewidth = 0.5),
      plot.margin        = margin(4, 6, 4, 5)
    )
  ggplotGrob(p)
}

# ==============================================================================
# 4. EXECUÇÃO MAPA 1: FLUVIOMETRIA (6 BACIAS)
# ==============================================================================

info_6_bacias_flu <- tribble(
  ~cod,           ~est,                        ~nome,
  "Ivai",         "estacao_64693000_conv_flu", "Ivaí",
  "Piquiri",      "estacao_64830000_conv_flu", "Piquiri",
  "Tibagi",       "estacao_64506000_conv_flu", "Tibagi",
  "Alto_Iguacu",  "estacao_26025035_tele_flu", "Alto Iguaçu",
  "Medio_Iguacu", "estacao_65883051_conv_flu", "Médio Iguaçu",
  "Baixo_Iguacu", "estacao_25345435_tele_flu", "Baixo Iguaçu"
)

dados_flu <- pmap(info_6_bacias_flu, function(cod, est, nome) {
  geom     <- carregar_geom_bacia(cod, est, nome)
  path_bin <- file.path(caminho_base, cod, "df_data", "df_flu_bacia.bin")
  if (is.null(geom) || !file.exists(path_bin)) return(NULL)
  
  df_flu <- ler_bin_df(path_bin, c("df_flu_bacia", "df_bacia_flu"))
  if (is.null(df_flu)) return(NULL)
  
  c(geom, list(dados = df_flu))
}) %>% compact()

# Limites expandidos (mesmos do mapa de 6 bacias para caber os boxes inferiores)
lim_flu <- list(
  x = c(as.numeric(bbox_pr["xmin"]) - 3.2, as.numeric(bbox_pr["xmax"]) + 3.2),
  y = c(as.numeric(bbox_pr["ymin"]) - 1.9, as.numeric(bbox_pr["ymax"]) + 0.8)
)

w_flu <- 3.35; h_flu <- 1.30
caixas_flu <- list(
  "Ivai"         = list(xmin = lim_flu$x[1] + 0.25, xmax = lim_flu$x[1] + 0.25 + w_flu, ymin = -23.5, ymax = -23.5 + h_flu, curv = -0.18),
  "Piquiri"      = list(xmin = lim_flu$x[1] + 0.25, xmax = lim_flu$x[1] + 0.25 + w_flu, ymin = -25.3, ymax = -25.3 + h_flu, curv = -0.12),
  "Baixo_Iguacu" = list(xmin = lim_flu$x[1] + 0.35, xmax = lim_flu$x[1] + 0.35 + w_flu, ymin = lim_flu$y[1] + 0.25, ymax = lim_flu$y[1] + 0.25 + h_flu, curv = 0.18),
  "Medio_Iguacu" = list(xmin = -52.55,              xmax = -52.55 + w_flu,              ymin = lim_flu$y[1] + 0.25, ymax = lim_flu$y[1] + 0.25 + h_flu, curv = 0.08),
  "Alto_Iguacu"  = list(xmin = lim_flu$x[2] - 0.25 - w_flu, xmax = lim_flu$x[2] - 0.25, ymin = -25.8, ymax = -25.8 + h_flu, curv = 0.16),
  "Tibagi"       = list(xmin = lim_flu$x[2] - 0.25 - w_flu, xmax = lim_flu$x[2] - 0.25, ymin = -23.5, ymax = -23.5 + h_flu, curv = 0.18)
)

montar_mapa_com_insets(
  dados_lista   = dados_flu,
  caixas_pos    = caixas_flu,
  func_grob     = criar_grob_serie,
  limites       = lim_flu,
  arquivo_saida = file.path(dir_out, "mapa_6_bacias_flu.png"),
  altura_img    = 8.6
)

# ==============================================================================
# 5. EXECUÇÃO MAPA 2: CLIMATOLOGIA (6 BACIAS)
# ==============================================================================

caminho_xavier <- file.path(dir_results, "comparacao_evapo_global/xavier/df_data")

info_6_bacias <- tribble(
  ~cod,           ~est,                        ~nome,
  "Ivai",         "estacao_64693000_conv_flu", "Ivaí",
  "Piquiri",      "estacao_64830000_conv_flu", "Piquiri",
  "Tibagi",       "estacao_64506000_conv_flu", "Tibagi",
  "Alto_Iguacu",  "estacao_26025035_tele_flu", "Alto Iguaçu",
  "Medio_Iguacu", "estacao_65883051_conv_flu", "Médio Iguaçu",
  "Baixo_Iguacu", "estacao_25345435_tele_flu", "Baixo Iguaçu")


dados_clim <- pmap(info_6_bacias, function(cod, est, nome) {
  geom     <- carregar_geom_bacia(cod, est, nome)
  path_plu <- file.path(caminho_base, cod, "df_data", "df_plu_bacia.bin")
  path_xav <- file.path(caminho_xavier, paste0("df_xavier_", cod, ".bin"))
  
  if (is.null(geom) || !all(file.exists(path_plu, path_xav))) return(NULL)
  
  df_plu <- ler_bin_df(path_plu, "df_plu_bacia")
  colnames(df_plu)[tolower(colnames(df_plu)) %in% c("data", "date")] <- "Data"
  colnames(df_plu)[tolower(colnames(df_plu)) %in% c("plu_med", "plu", "prec")] <- "plu_med"
  
  df_plu_mensal <- df_plu %>%
    group_by(ano = year(Data), mes = month(Data)) %>%
    summarise(plu_mensal = sum(plu_med, na.rm = TRUE), .groups = "drop")
  
  df_xav <- ler_bin_df(path_xav, "df_xavier")
  df_temp_clim <- df_xav %>%
    group_by(mes = month(Data)) %>%
    summarise(tmedia_clim = mean(tmed, na.rm = TRUE), .groups = "drop")
  
  c(geom, list(dados = left_join(df_plu_mensal, df_temp_clim, by = "mes")))
}) %>% compact()

lim_clim <- list(
  x = c(as.numeric(bbox_pr["xmin"]) - 3.2, as.numeric(bbox_pr["xmax"]) + 3.2),
  y = c(as.numeric(bbox_pr["ymin"]) - 1.9, as.numeric(bbox_pr["ymax"]) + 0.8)
)

w_clim <- 3.35; h_clim <- 1.30
caixas_clim <- list(
  "Ivai"         = list(xmin = lim_clim$x[1] + 0.25, xmax = lim_clim$x[1] + 0.25 + w_clim, ymin = -23.5, ymax = -23.5 + h_clim, curv = -0.18),
  "Piquiri"      = list(xmin = lim_clim$x[1] + 0.25, xmax = lim_clim$x[1] + 0.25 + w_clim, ymin = -25.3, ymax = -25.3 + h_clim, curv = -0.12),
  "Baixo_Iguacu" = list(xmin = lim_clim$x[1] + 0.35, xmax = lim_clim$x[1] + 0.35 + w_clim, ymin = lim_clim$y[1] + 0.25, ymax = lim_clim$y[1] + 0.25 + h_clim, curv = 0.18),
  "Medio_Iguacu" = list(xmin = -52.55,               xmax = -52.55 + w_clim,               ymin = lim_clim$y[1] + 0.25, ymax = lim_clim$y[1] + 0.25 + h_clim, curv = 0.08),
  "Alto_Iguacu"  = list(xmin = lim_clim$x[2] - 0.25 - w_clim, xmax = lim_clim$x[2] - 0.25, ymin = -25.8, ymax = -25.8 + h_clim, curv = 0.16),
  "Tibagi"       = list(xmin = lim_clim$x[2] - 0.25 - w_clim, xmax = lim_clim$x[2] - 0.25, ymin = -23.5, ymax = -23.5 + h_clim, curv = 0.18)
)

montar_mapa_com_insets(
  dados_lista   = dados_clim,
  caixas_pos    = caixas_clim,
  func_grob     = criar_grob_climograma,
  limites       = lim_clim,
  arquivo_saida = file.path(dir_out, "mapa_6_bacias_climatologia.png"),
  altura_img    = 8.6
)


##########
# ==============================================================================
# 6. EXECUÇÃO MAPA 3: EVAPOTRANSPIRAÇÃO (BOXPLOT) + TEMPERATURA (6 BACIAS)
# ==============================================================================

criar_grob_evapo_temp <- function(df, nome_bacia) {
  # Ajuste a faixa de ET (ex: 0 a 200 mm/mês) para a temperatura (0 a 35 °C)
  y_max_et     <- 200
  y_max_t      <- 35
  fator_escala <- y_max_et / y_max_t
  meses_lab    <- c("J", "F", "M", "A", "M", "J", "J", "A", "S", "O", "N", "D")
  
  df       <- df %>% mutate(mes_f = factor(mes, levels = 1:12))
  df_linha <- df %>% distinct(mes_f, tmedia_clim)
  
  p <- ggplot(df, aes(x = mes_f)) +
    geom_boxplot(
      aes(y = et_mensal),
      fill = "#7570B3", color = "#3f3b73", alpha = 0.65, width = 0.55, linewidth = 0.3,
      outlier.shape = 16, outlier.size = 0.6, outlier.alpha = 0.55, outlier.color = "#3f3b73"
    ) +
    geom_line(
      data = df_linha, aes(x = mes_f, y = tmedia_clim * fator_escala, group = 1),
      color = "#99000d", linewidth = 0.6
    ) +
    geom_point(
      data = df_linha, aes(x = mes_f, y = tmedia_clim * fator_escala),
      color = "#99000d", size = 0.8
    ) +
    scale_x_discrete(labels = meses_lab) +
    scale_y_continuous(
      name = "Et (mm)", breaks = seq(0, y_max_et, by = 50),
      sec.axis = sec_axis(~ . / fator_escala, name = "T (°C)", breaks = seq(0, 30, by = 10))
    ) +
    coord_cartesian(ylim = c(0, y_max_et)) +
    labs(title = nome_bacia, x = NULL) +
    theme_minimal(base_size = 9.5) +
    theme(
      plot.title         = element_text(face = "bold", size = 10.5, color = "#3f3b73", hjust = 0.5, margin = margin(b = 3)),
      axis.title.y.left  = element_text(size = 8.5, face = "bold", color = "#3f3b73", margin = margin(r = 3)),
      axis.text.y.left   = element_text(size = 8, color = "gray20"),
      axis.title.y.right = element_text(size = 8.5, face = "bold", color = "#99000d", margin = margin(l = 3)),
      axis.text.y.right  = element_text(size = 8, color = "#99000d"),
      axis.text.x        = element_text(size = 8, color = "gray20"),
      axis.ticks         = element_line(linewidth = 0.25, color = "gray50"),
      panel.grid.minor   = element_blank(),
      panel.grid.major   = element_line(color = "gray92", linewidth = 0.25),
      plot.background    = element_rect(fill = "white", color = "gray60", linewidth = 0.5),
      plot.margin        = margin(4, 6, 4, 5)
    )
  ggplotGrob(p)
}

dados_et <- pmap(info_6_bacias, function(cod, est, nome) {
  geom     <- carregar_geom_bacia(cod, est, nome)
  path_et  <- file.path(caminho_base, cod, "df_produtos", "df_balanco_mensal.bin")
  path_xav <- file.path(caminho_xavier, paste0("df_xavier_", cod, ".bin"))
  
  if (is.null(geom) || !all(file.exists(path_et, path_xav))) return(NULL)
  
  df_et_mensal <- ler_bin_df(path_et) %>%
    transmute(
      Data_Mes  = as.Date(Data_Mes),
      ano       = year(Data_Mes),
      mes       = month(Data_Mes),
      et_mensal = evapo
    )
  
  df_xav <- ler_bin_df(path_xav, "df_xavier")
  df_temp_clim <- df_xav %>%
    group_by(mes = month(Data)) %>%
    summarise(tmedia_clim = mean(tmed, na.rm = TRUE), .groups = "drop")
  
  c(geom, list(dados = left_join(df_et_mensal, df_temp_clim, by = "mes")))
}) %>% compact()

# Reaproveita os mesmos limites e posições do mapa de climatologia
montar_mapa_com_insets(
  dados_lista   = dados_et,
  caixas_pos    = caixas_clim,
  func_grob     = criar_grob_evapo_temp,
  limites       = lim_clim,
  arquivo_saida = file.path(dir_out, "mapa_6_bacias_et_temperatura.png"),
  altura_img    = 8.6
)

# ==============================================================================
# 7. GERAÇÃO DA TABELA RESUMO DO BALANÇO HÍDRICO + TEMPERATURA (LaTeX)
# ==============================================================================

# 1. Processa cada bacia lendo df_balanco_mensal.bin e df_xavier_<cod>.bin
tabela_bacias <- pmap_dfr(info_6_bacias, function(cod, est, nome) {
  path_bal <- file.path(caminho_base, cod, "df_produtos", "df_balanco_mensal.bin")
  path_xav <- file.path(caminho_xavier, paste0("df_xavier_", cod, ".bin"))
  if (!file.exists(path_bal)) return(NULL)
  
  df <- ler_bin_df(path_bal)
  if (is.null(df)) return(NULL)
  
  # Identifica os nomes das colunas de P, Q e E com segurança
  nomes_col <- tolower(names(df))
  col_p <- names(df)[nomes_col %in% c("p", "plu", "prec", "precipitacao", "plu_med")][1]
  col_q <- names(df)[nomes_col %in% c("q", "flu", "vazao", "exut", "q_mm")][1]
  col_e <- names(df)[nomes_col %in% c("evapo", "et", "e", "et_grace")][1]
  
  # Agrupa por ano e soma os totais mensais (apenas anos com os 12 meses válidos)
  df_anual <- df %>%
    mutate(ano = year(as.Date(Data_Mes))) %>%
    group_by(ano) %>%
    summarise(
      n_meses = sum(!is.na(.data[[col_e]]) & !is.na(.data[[col_p]]) & !is.na(.data[[col_q]])),
      P_ano   = sum(.data[[col_p]], na.rm = TRUE),
      Q_ano   = sum(.data[[col_q]], na.rm = TRUE),
      E_ano   = sum(.data[[col_e]], na.rm = TRUE),
      .groups = "drop"
    ) %>%
    filter(n_meses == 12)
  
  if (nrow(df_anual) == 0) return(NULL)
  
  P_med <- mean(df_anual$P_ano)
  Q_med <- mean(df_anual$Q_ano)
  E_med <- mean(df_anual$E_ano)
  
  # Calcula a temperatura média anual (BR-DWGD / Xavier) para os mesmos anos
  T_med <- NA_real_
  if (file.exists(path_xav)) {
    df_xav <- ler_bin_df(path_xav, "df_xavier")
    if (!is.null(df_xav)) {
      T_med <- df_xav %>%
        mutate(ano = year(as.Date(Data))) %>%
        filter(ano %in% df_anual$ano) %>%
        summarise(t_mean = mean(tmed, na.rm = TRUE)) %>%
        pull(t_mean)
    }
  }
  
  tibble(
    Bacia   = nome,
    Periodo = sprintf("%d--%d (%d)", min(df_anual$ano), max(df_anual$ano), nrow(df_anual)),
    P       = P_med,
    Q       = Q_med,
    E       = E_med,
    EP      = (E_med / P_med) * 100,
    T_med   = T_med
  )
})

# 2. Calcula a linha de Média geral
linha_media <- tibble(
  Bacia   = "Média",
  Periodo = "--",
  P       = mean(tabela_bacias$P),
  Q       = mean(tabela_bacias$Q),
  E       = mean(tabela_bacias$E),
  EP      = mean(tabela_bacias$EP),
  T_med   = mean(tabela_bacias$T_med, na.rm = TRUE)
)

# 3. Formata os números
fmt_num <- function(x, dec = 0) formatC(x, format = "f", digits = dec, decimal.mark = ",")

linhas_latex <- purrr::pmap_chr(tabela_bacias, function(Bacia, Periodo, P, Q, E, EP, T_med) {
  sprintf("    %-13s & %-15s & %-4s & %-4s & %-4s & %-4s & %s \\\\",
          Bacia, Periodo,
          fmt_num(P, 0), fmt_num(Q, 0), fmt_num(E, 0), fmt_num(EP, 1), fmt_num(T_med, 1))
})

linha_media_latex <- sprintf(
  "    \\textbf{%s} & %s              & \\textbf{%s} & \\textbf{%s} & \\textbf{%s} & \\textbf{%s} & \\textbf{%s} \\\\",
  linha_media$Bacia, linha_media$Periodo,
  fmt_num(linha_media$P, 0), fmt_num(linha_media$Q, 0),
  fmt_num(linha_media$E, 0), fmt_num(linha_media$EP, 1),
  fmt_num(linha_media$T_med, 1)
)

# 4. Monta o bloco LaTeX completo
codigo_latex <- paste(c(
  "\\begin{table}[htbp]",
  "  \\centering",
  "  \\caption{Componentes médios anuais do balanço hídrico ($P$, $Q$ e $ET$), fração evaporativa ($ET/P$) e temperatura média anual ($T$) nas seis bacias hidrográficas.}",
  "  \\label{tab:balanco_hidrico_resumo}",
  "  \\begin{tabular}{l c c c c c c}",
  "    \\toprule",
  "    \\textbf{Bacia} & \\textbf{Período ($N$)} & \\textbf{$P$} & \\textbf{$Q$} & \\textbf{$ET$} & \\textbf{$ET/P$} & \\textbf{$T$} \\\\",
  "     & (anos) & (mm/ano) & (mm/ano) & (mm/ano) & (\\%) & ($^\\circ$C) \\\\",
  "    \\midrule",
  linhas_latex,
  "    \\midrule",
  linha_media_latex,
  "    \\bottomrule",
  "  \\end{tabular}",
  "  \\begin{flushleft}",
  "    \\footnotesize \\textit{Nota:} $P$ corresponde à precipitação média anual; $Q$ à vazão específica média anual; $ET$ à evapotranspiração média anual ($ET_{\\text{balanço}} = P - Q - \\overline{\\Delta S}$); $ET/P$ à porcentagem da precipitação convertida em evapotranspiração; e $T$ à temperatura média anual do ar (BR-DWGD).",
  "  \\end{flushleft}",
  "\\end{table}"
), collapse = "\n")

# Exibe no console e salva em arquivo .tex na pasta de resultados
cat(codigo_latex, "\n")
writeLines(codigo_latex, file.path(dir_out, "tabela_balanco_hidrico.tex"))