
UF = st_read("/mnt/externo/mestrado_note/evapotranspiration_basin/data/shapes/BR_UF_2022/BR_UF_2022.shp")
bacias<- st_read("/mnt/externo/mestrado_note/evapotranspiration_basin/data/shapes/bacias_parana/bacias_agregadas/bacias_agregadas.shp")
library(sf)
library(dplyr)
library(ggplot2)
library(ggspatial)
library(purrr)
library(sf)
library(dplyr)
library(ggplot2)
library(ggspatial)
library(purrr)

# ==============================================================================
# 1. Definição e Carregamento dos Dados das 4 Bacias
# ==============================================================================
bacias_info <- list(
  list(cod = "Iguacu",  est = "estacao_25345435_tele_flu", nome_exibicao = "Iguaçu"),
  list(cod = "Ivai",    est = "estacao_64693000_conv_flu", nome_exibicao = "Ivaí"),
  list(cod = "Piquiri", est = "estacao_64830000_conv_flu", nome_exibicao = "Piquiri"),
  list(cod = "Tibagi",  est = "estacao_64506000_conv_flu", nome_exibicao = "Tibagi")
)

caminho_base <- "/mnt/externo/mestrado_note/evapotranspiration_basin/results/produto_evapo/"

dados_bacias <- lapply(bacias_info, function(b) {
  path_shp <- file.path(caminho_base, b$cod, "whitebox_output", b$est, "delimitada.shp")
  path_bin <- file.path(caminho_base, b$cod, "df_data", "df_flu_bacia.bin")
  
  if (!all(file.exists(path_shp, path_bin))) {
    warning("Arquivos ausentes para: ", b$cod)
    return(NULL)
  }
  
  # Geometria sempre em WGS84 (graus) para alinhar com as caixas dos gráficos
  shp  <- st_read(path_shp, quiet = TRUE) %>% st_make_valid() %>% st_transform(4326)
  cent <- st_centroid(st_union(shp)) %>% st_coordinates()
  
  # Carrega o .bin e identifica o objeto fluviométrico
  load(path_bin)
  df_flu <- if (exists("df_flu_bacia")) df_flu_bacia else if (exists("df_bacia_flu")) df_bacia_flu else NULL
  
  if (is.null(df_flu)) {
    warning("Dataframe fluviométrico não reconhecido em: ", path_bin)
    return(NULL)
  }
  
  list(
    cod    = b$cod,
    nome   = b$nome_exibicao,
    shp    = shp,
    cx     = cent[1, "X"],
    cy     = cent[1, "Y"],
    df_flu = df_flu
  )
}) %>% compact()

# ==============================================================================
# 2. Preparação Espacial e Moldura Simétrica (2 Esq / 2 Dir)
# ==============================================================================
uf_pr       <- UF %>% filter(SIGLA_UF == "PR") %>% st_transform(4326)
bacias_proj <- st_transform(bacias, 4326)

bbox_pr <- st_bbox(uf_pr)

x_min_plot <- as.numeric(bbox_pr["xmin"]) - 3.3
x_max_plot <- as.numeric(bbox_pr["xmax"]) + 3.3
y_min_plot <- as.numeric(bbox_pr["ymin"]) - 1.1
y_max_plot <- as.numeric(bbox_pr["ymax"]) + 0.9

largura_box <- 3.5
altura_box  <- 1.25

caixas_pos <- list(
  # Lado Esquerdo
  "Ivai"    = list(xmin = x_min_plot + 0.25, xmax = x_min_plot + 0.25 + largura_box, ymin = -23.6, ymax = -23.6 + altura_box, curv = -0.18),
  "Piquiri" = list(xmin = x_min_plot + 0.25, xmax = x_min_plot + 0.25 + largura_box, ymin = -25.6, ymax = -25.6 + altura_box, curv = -0.12),
  # Lado Direito
  "Tibagi"  = list(xmin = x_max_plot - 0.25 - largura_box, xmax = x_max_plot - 0.25, ymin = -23.6, ymax = -23.6 + altura_box, curv = 0.18),
  "Iguacu"  = list(xmin = x_max_plot - 0.25 - largura_box, xmax = x_max_plot - 0.25, ymin = -26.8, ymax = -26.8 + altura_box, curv = 0.15)
)

# ==============================================================================
# 3. Função dos Subgráficos (com padronização automática de colunas)
# ==============================================================================
criar_grob_serie <- function(df, nome_bacia) {
  col_data <- names(df)[tolower(names(df)) %in% c("data", "date", "dt")][1]
  names(df)[names(df) == col_data] <- "Data"
  df$Data <- as.Date(df$Data)
  
  if (!"exult" %in% names(df)) {
    col_val <- names(df)[sapply(df, is.numeric)][1]
    names(df)[names(df) == col_val] <- "exult"
  }

  p <- ggplot(df, aes(x = Data, y = exult)) +
    geom_line(color = "#084081", linewidth = 0.28, alpha = 0.9) +
    scale_x_date(date_breaks = "4 years", date_labels = "%Y") +
    scale_y_continuous(expand = expansion(mult = c(0, 0.08))) +
    labs(title = nome_bacia, x = NULL, y = "mm") +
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

# ==============================================================================
# 4. Construção e Exportação do Mapa Integrado
# ==============================================================================
p_mapa <- ggplot() +
  #geom_sf(data = uf_pr, fill = "#fcfcfc", color = "gray50", linewidth = 0.6) +
  geom_sf(data = bacias_proj, fill = "gray96", color = "gray85", linewidth = 0.3, linetype = "dashed")

for (b in dados_bacias) {
  p_mapa <- p_mapa +
    geom_sf(data = b$shp, fill = "#2b83ba", color = "#084081", linewidth = 0.6, alpha = 0.65)
}

for (b in dados_bacias) {
  pos <- caixas_pos[[b$cod]]
  g_sub <- criar_grob_serie(b$df_flu, b$nome)
  
  x_box_mid <- (pos$xmin + pos$xmax) / 2
  y_box_mid <- (pos$ymin + pos$ymax) / 2
  
  p_mapa <- p_mapa +
    annotate(
      "curve",
      x = b$cx, y = b$cy,
      xend = x_box_mid, yend = y_box_mid,
      curvature = pos$curv,
      arrow = arrow(length = unit(0.18, "cm"), type = "closed"),
      color = "#084081",
      linewidth = 0.6
    ) +
    annotation_custom(
      grob = g_sub,
      xmin = pos$xmin, xmax = pos$xmax,
      ymin = pos$ymin, ymax = pos$ymax
    )
}

p_mapa_final <- p_mapa +
  annotation_scale(
    location = "bl", 
    width_hint = 0.14, 
    style = "ticks", 
    text_cex = 0.65, 
    line_width = 0.4, 
    pad_x = unit(0.5, "cm"), 
    pad_y = unit(0.5, "cm")
  ) +
  annotation_north_arrow(
    location = "tl", 
    which_north = "true",
    height = unit(0.65, "cm"), 
    width = unit(0.45, "cm"),
    pad_x = unit(0.5, "cm"), 
    pad_y = unit(0.5, "cm"),
    style = north_arrow_orienteering(fill = c("black", "black"), text_size = 0)
  ) +
  coord_sf(
    xlim = c(x_min_plot, x_max_plot),
    ylim = c(y_min_plot, y_max_plot),
    expand = FALSE
  ) +
  theme_void() +
  theme(
    panel.background = element_rect(fill = "white", color = "gray80", linewidth = 0.5),
    plot.margin      = margin(8, 8, 8, 8)
  )

print(p_mapa_final)

ggsave(
  filename = "/mnt/externo/mestrado_note/evapotranspiration_basin/results/plots_gerais/mapa_4_bacias_flu.png",
  plot = p_mapa_final,
  width = 14,
  height = 8.2,
  dpi = 600
)
#%% organizar bacias delimitadas para plottemperatura e chuva 
library(sf)
library(dplyr)
library(lubridate)
library(ggplot2)
library(ggspatial)
library(purrr)

bacias_info <- list(
  list(cod = "Alto_Iguacu",  est = "shape",                     nome_exibicao = "Alto Iguaçu"),
  list(cod = "Ivai",         est = "estacao_64693000_conv_flu", nome_exibicao = "Ivaí"),
  list(cod = "Piquiri",      est = "estacao_64830000_conv_flu", nome_exibicao = "Piquiri"),
  list(cod = "Tibagi",       est = "estacao_64506000_conv_flu", nome_exibicao = "Tibagi"),
  list(cod = "Medio_Iguacu", est = "shape",                     nome_exibicao = "Médio Iguaçu"),
  list(cod = "Baixo_Iguacu", est = "shape",                     nome_exibicao = "Baixo Iguaçu")
)

caminho_base   <- "/mnt/externo/mestrado_note/evapotranspiration_basin/results/produto_evapo/"
caminho_xavier <- "/mnt/externo/mestrado_note/evapotranspiration_basin/results/comparacao_evapo_global/xavier/df_data/"

dados_bacias <- lapply(bacias_info, function(b) {
  path_shp    <- file.path(caminho_base, b$cod, "whitebox_output", b$est, "delimitada.shp")
  path_plu    <- file.path(caminho_base, b$cod, "df_data", "df_plu_bacia.bin")
  path_xavier <- file.path(caminho_xavier, paste0("df_xavier_", b$cod, ".bin"))
  
  if (!all(file.exists(path_shp, path_plu, path_xavier))) {
    warning("Arquivos ausentes para: ", b$cod)
    return(NULL)
  }
  
  shp  <- st_read(path_shp, quiet = TRUE) %>% st_make_valid() %>% st_transform(4326)
  cent <- st_centroid(st_union(shp)) %>% st_coordinates()
  
  # Precipitação mensal acumulada por ano (para os boxplots)
  load(path_plu)
  colnames(df_plu_bacia)[tolower(colnames(df_plu_bacia)) %in% c("data", "date")] <- "Data"
  colnames(df_plu_bacia)[tolower(colnames(df_plu_bacia)) %in% c("plu_med", "plu", "prec")] <- "plu_med"
  
  df_plu_mensal <- df_plu_bacia %>%
    mutate(ano = year(Data), mes = month(Data)) %>%
    group_by(ano, mes) %>%
    summarise(plu_mensal = sum(plu_med, na.rm = TRUE), .groups = "drop")
  
  # Climatologia mensal da temperatura média (tmed)
  load(path_xavier)
  df_temp_clim <- df_xavier %>%
    mutate(mes = month(Data)) %>%
    group_by(mes) %>%
    summarise(tmedia_clim = mean(tmed, na.rm = TRUE), .groups = "drop")
  
  df_clim <- left_join(df_plu_mensal, df_temp_clim, by = "mes")
  
  list(
    cod     = b$cod,
    nome    = b$nome_exibicao,
    shp     = shp,
    cx      = cent[1, "X"],
    cy      = cent[1, "Y"],
    df_clim = df_clim
  )
}) %>% compact()

# ==============================================================================
# 2. Moldura Espacial e Posicionamento das Caixas
# ==============================================================================
uf_pr       <- UF %>% filter(SIGLA_UF == "PR") %>% st_transform(4326)
bacias_proj <- st_transform(bacias, 4326)
bbox_pr     <- st_bbox(uf_pr)

x_min_plot <- as.numeric(bbox_pr["xmin"]) - 3.2
x_max_plot <- as.numeric(bbox_pr["xmax"]) + 3.2
y_min_plot <- as.numeric(bbox_pr["ymin"]) - 1.9
y_max_plot <- as.numeric(bbox_pr["ymax"]) + 0.8

largura_box <- 3.35
altura_box  <- 1.30

caixas_pos <- list(
  "Ivai"         = list(xmin = x_min_plot + 0.25, xmax = x_min_plot + 0.25 + largura_box, ymin = -23.5, ymax = -23.5 + altura_box, curv = -0.18),
  "Piquiri"      = list(xmin = x_min_plot + 0.25, xmax = x_min_plot + 0.25 + largura_box, ymin = -25.3, ymax = -25.3 + altura_box, curv = -0.12),
  "Baixo_Iguacu" = list(xmin = x_min_plot + 0.35, xmax = x_min_plot + 0.35 + largura_box, ymin = y_min_plot + 0.25, ymax = y_min_plot + 0.25 + altura_box, curv = 0.18),
  "Medio_Iguacu" = list(xmin = -52.55,            xmax = -52.55 + largura_box,            ymin = y_min_plot + 0.25, ymax = y_min_plot + 0.25 + altura_box, curv = 0.08),
  "Alto_Iguacu"  = list(xmin = x_max_plot - 0.25 - largura_box, xmax = x_max_plot - 0.25, ymin = -25.8, ymax = -25.8 + altura_box, curv = 0.16),
  "Tibagi"       = list(xmin = x_max_plot - 0.25 - largura_box, xmax = x_max_plot - 0.25, ymin = -23.5, ymax = -23.5 + altura_box, curv = 0.18)
)


# 3. Função dos Subgráficos (Estilo Técnico / Editorial Limpo)

fator_escala <- 500 / 35
meses_lab    <- c("J", "F", "M", "A", "M", "J", "J", "A", "S", "O", "N", "D")

criar_grob_climograma <- function(df, nome_bacia) {
  df <- df %>% mutate(mes_f = factor(mes, levels = 1:12))
  df_linha <- df %>% distinct(mes_f, tmedia_clim)
  
  p <- ggplot(df, aes(x = mes_f)) +
    geom_boxplot(
      aes(y = plu_mensal),
      fill = "#74a9cf", color = "#084081",
      alpha = 0.65, width = 0.55,
      linewidth = 0.3,
      outlier.shape = 16, outlier.size = 0.6, outlier.alpha = 0.55, outlier.color = "#084081"
    ) +
    geom_line(
      data = df_linha,
      aes(x = mes_f, y = tmedia_clim * fator_escala, group = 1),
      color = "#99000d", linewidth = 0.6
    ) +
    geom_point(
      data = df_linha,
      aes(x = mes_f, y = tmedia_clim * fator_escala),
      color = "#99000d", size = 0.8
    ) +
    scale_x_discrete(labels = meses_lab) +
    scale_y_continuous(
      name     = "P (mm)",
      breaks   = seq(0, 450, by = 150),
      sec.axis = sec_axis(~ . / fator_escala, name = "T (°C)", breaks = seq(0, 30, by = 10))
    ) +
    coord_cartesian(ylim = c(0, 500)) +
    labs(title = nome_bacia, x = NULL) +
    theme_minimal(base_size = 9.5) +
    theme(
      plot.title          = element_text(face = "bold", size = 10.5, color = "#084081", hjust = 0.5, margin = margin(b = 3)),
      axis.title.y.left   = element_text(size = 8.5, face = "bold", color = "#084081", margin = margin(r = 3)),
      axis.text.y.left    = element_text(size = 8, color = "gray20"),
      axis.title.y.right  = element_text(size = 8.5, face = "bold", color = "#99000d", margin = margin(l = 3)),
      axis.text.y.right   = element_text(size = 8, color = "#99000d"),
      axis.text.x         = element_text(size = 8, color = "gray20"),
      axis.ticks          = element_line(linewidth = 0.25, color = "gray50"),
      panel.grid.minor    = element_blank(),
      panel.grid.major    = element_line(color = "gray92", linewidth = 0.25),
      plot.background     = element_rect(fill = "white", color = "gray60", linewidth = 0.5),
      plot.margin         = margin(4, 6, 4, 5)
    )
  
  ggplotGrob(p)
}

# 4. Construção e Exportação do Mapa Integrado

p_mapa <- ggplot() +
  #geom_sf(data = uf_pr, fill = "#fcfcfc", color = "gray50", linewidth = 0.6) +
  geom_sf(data = bacias_proj, fill = "gray96", color = "gray85", linewidth = 0.3, linetype = "dashed")

for (b in dados_bacias) {
  p_mapa <- p_mapa +
    geom_sf(data = b$shp, fill = "#2b83ba", color = "#084081", linewidth = 0.6, alpha = 0.65)
}

for (b in dados_bacias) {
  pos <- caixas_pos[[b$cod]]
  g_sub <- criar_grob_climograma(b$df_clim, b$nome)
  
  x_box_mid <- (pos$xmin + pos$xmax) / 2
  y_box_mid <- (pos$ymin + pos$ymax) / 2
  
  p_mapa <- p_mapa +
    annotate(
      "curve",
      x = b$cx, y = b$cy,
      xend = x_box_mid, yend = y_box_mid,
      curvature = pos$curv,
      arrow = arrow(length = unit(0.18, "cm"), type = "closed"),
      color = "#084081",
      linewidth = 0.6
    ) +
    annotation_custom(
      grob = g_sub,
      xmin = pos$xmin, xmax = pos$xmax,
      ymin = pos$ymin, ymax = pos$ymax
    )
}

p_mapa_final <- p_mapa +
  annotation_scale(
    location = "bl", 
    width_hint = 0.14, 
    style = "ticks", 
    text_cex = 0.65, 
    line_width = 0.4, 
    pad_x = unit(0.4, "cm"), 
    pad_y = unit(0.35, "cm")
  ) +
  annotation_north_arrow(
    location = "tl", 
    which_north = "true",
    height = unit(0.65, "cm"), 
    width = unit(0.45, "cm"),
    pad_x = unit(0.5, "cm"), 
    pad_y = unit(0.5, "cm"),
    style = north_arrow_orienteering(fill = c("black", "black"), text_size = 0)
  ) +
  coord_sf(
    xlim = c(x_min_plot, x_max_plot),
    ylim = c(y_min_plot, y_max_plot),
    expand = FALSE
  ) +
  theme_void() +
  theme(
    panel.background = element_rect(fill = "white", color = "gray80", linewidth = 0.5),
    plot.margin      = margin(8, 8, 8, 8)
  )

print(p_mapa_final)

ggsave(
  filename = "/mnt/externo/mestrado_note/evapotranspiration_basin/results/plots_gerais/mapa_6_bacias_climatologia.png",
  plot = p_mapa_final,
  width = 14,
  height = 8.6,
  dpi = 600
)
#%%




















#%% 

library(dplyr)
library(tidyr)
library(lubridate)
library(ggplot2)

bacias_info <- list(
  list(cod = "Alto_Iguacu",   est = "estacao_26025035_tele_flu", nome_exibicao = "Alto Iguaçu"),
  list(cod = "Ivai",          est = "estacao_64693000_conv_flu", nome_exibicao = "Ivaí"),
  list(cod = "Piquiri",       est = "estacao_64830000_conv_flu", nome_exibicao = "Piquiri"),
  list(cod = "Tibagi",        est = "estacao_64506000_conv_flu", nome_exibicao = "Tibagi"),
  list(cod = "Medio_Iguacu",  est = "estacao_65883051_conv_flu", nome_exibicao = "Médio Iguaçu"),
  list(cod = "Baixo_Iguacu",  est = "estacao_25345435_tele_flu", nome_exibicao = "Baixo Iguaçu")
)

pasta_saida <- "/mnt/externo/mestrado_note/evapotranspiration_basin/results/comparacao_evapo_global/"

# 1. Função de processamento por item da lista
processar_bacia <- function(info) {
  cod_bacia  <- info$cod
  nome_label <- info$nome_exibicao
  
  load(paste0("/mnt/externo/mestrado_note/evapotranspiration_basin/results/produto_evapo/", cod_bacia, "/df_produtos/df_balanco_mensal.bin"))
  df_MODIS_raw <- read.csv(paste0("/mnt/externo/mestrado_note/evapotranspiration_basin/data/modis_ET/ET_8dias_", cod_bacia, ".csv")) %>%
    mutate(date = as.Date(date))
  load(paste0("/mnt/externo/mestrado_note/evapotranspiration_basin/data/xavier/df_data/df_xavier_", cod_bacia, ".bin"))
  
  df_modis_diario <- df_MODIS_raw %>%
    arrange(date) %>%
    mutate(
      et_modis = mean / 8,
      date_end = lead(date, default = max(date) + days(8)) - days(1)
    ) %>%
    rowwise() %>%
    mutate(data = list(seq(date, date_end, by = "day"))) %>%
    unnest(data) %>%
    ungroup() %>%
    select(data, et_modis)
  
  df_xavier_mensal <- df_xavier %>%
    mutate(Data_Mes = floor_date(data, unit = "month")) %>%
    group_by(Data_Mes) %>%
    summarise(
      eto_xavier = sum(eto, na.rm = TRUE),
      .groups = "drop"
    )
  
  df_modis_mensal <- df_modis_diario %>%
    mutate(Data_Mes = floor_date(data, unit = "month")) %>%
    group_by(Data_Mes) %>%
    summarise(
      et_modis_tot = sum(et_modis, na.rm = TRUE),
      .groups = "drop"
    )
  
  df_balanco_mensal %>%
    left_join(df_xavier_mensal, by = "Data_Mes") %>%
    left_join(df_modis_mensal,  by = "Data_Mes") %>%
    mutate(
      cod_bacia = cod_bacia,
      nome_exibicao = nome_label
    )
}

# 2. Empilhar dados mantendo a ordem exata da lista
ordem_niveis <- sapply(bacias_info, function(x) x$cod)

df_todas_bacias <- bind_rows(lapply(bacias_info, processar_bacia)) %>%
  mutate(cod_bacia = factor(cod_bacia, levels = ordem_niveis))

# 3. Separar camadas de dados
df_balanco_todas <- df_todas_bacias %>%
  select(cod_bacia, nome_exibicao, Data_Mes, evapo) %>%
  filter(!is.na(evapo))

df_linhas_todas <- df_todas_bacias %>%
  select(cod_bacia, nome_exibicao, Data_Mes, et_modis_tot, eto_xavier) %>%
  pivot_longer(
    cols = c(et_modis_tot, eto_xavier),
    names_to = "variavel",
    values_to = "valor"
  ) %>%
  mutate(
    variavel = factor(variavel, levels = c("et_modis_tot", "eto_xavier"))
  )

# 4. Coordenadas internas para o rótulo formatado no canto superior esquerdo
df_rotulos <- df_todas_bacias %>%
  group_by(cod_bacia, nome_exibicao) %>%
  summarise(
    x_pos = min(Data_Mes, na.rm = TRUE) + days(45),
    y_pos = max(c(evapo, et_modis_tot, eto_xavier), na.rm = TRUE) * 0.92,
    .groups = "drop"
  )

# 5. Construção gráfica compacta sem cabeçalhos externos
p_painel_6_bacias <- ggplot() +
  
  # CAMADA 1: Área ET Balanço
  geom_area(
    data = df_balanco_todas,
    aes(x = Data_Mes, y = evapo),
    fill  = "#7570B3",
    alpha = 0.35
  ) +
  
  # CAMADA 2: Linha ET Balanço
  geom_line(
    data = df_balanco_todas,
    aes(x = Data_Mes, y = evapo, color = "evapo"),
    linewidth = 0.7
  ) +
  
  # CAMADA 3: Linhas MODIS e Xavier
  geom_line(
    data = df_linhas_todas,
    aes(x = Data_Mes, y = valor, color = variavel),
    linewidth = 0.8
  ) +
  
  # CAMADA 4: Nome de exibição formatado dentro da área útil do plot
  geom_text(
    data = df_rotulos,
    aes(x = x_pos, y = y_pos, label = nome_exibicao),
    hjust = 0,
    vjust = 1,
    fontface = "bold",
    size = 3.3,
    color = "#222222"
  ) +
  
  # Facetamento 1 coluna x 6 linhas
  facet_wrap(~ cod_bacia, ncol = 1, scales = "free_y") +
  
  scale_y_continuous(
    name = "Evapotranspiração (mm/mês)",
    expand = expansion(mult = c(0, 0.12))
  ) +
  scale_x_date(
    date_breaks = "2 years",
    date_labels = "%Y"
  ) +
  scale_color_manual(
    values = c(
      "et_modis_tot" = "#d95f02",
      "eto_xavier"   = "#009E73",
      "evapo"        = "#7570B3"
    ),
    labels = c(
      "et_modis_tot" = "ET MODIS",
      "eto_xavier"   = "ETo Xavier",
      "evapo"        = "ET Balanço"
    ),
    breaks = c("et_modis_tot", "eto_xavier", "evapo")
  ) +
  labs(
    x = "Data",
    color = "Variável"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    legend.position = "bottom",
    # Oculta completamente as faixas de cabeçalho externas dos facets
    strip.text = element_blank(),
    strip.background = element_blank(),
    # Junta os gráficos minimizando o espaço entre linhas
    panel.spacing.y = unit(0.2, "lines"),
    axis.title.y = element_text(color = "#333333", face = "bold"),
    panel.grid.minor = element_blank()
  )

print(p_painel_6_bacias)

# 6. Salvar imagem
ggsave(
  filename = file.path(pasta_saida, "series_todas_bacias_custom_label.png"),
  plot     = p_painel_6_bacias,
  width    = 12,
  height   = 16,
  dpi      = 300
)

#%% temp
# 1. Função para carregar e agregar dados de balanço e temperatura Xavier
processar_correlacao <- function(info) {
  cod_bacia  <- info$cod
  nome_label <- info$nome_exibicao
  
  load(paste0("/mnt/externo/mestrado_note/evapotranspiration_basin/results/produto_evapo/", cod_bacia, "/df_produtos/df_balanco_mensal.bin"))
  load(paste0("/mnt/externo/mestrado_note/evapotranspiration_basin/data/xavier/df_data/df_xavier_", cod_bacia, ".bin"))
  
  df_xavier_mensal <- df_xavier %>%
    mutate(Data_Mes = floor_date(data, unit = "month")) %>%
    group_by(Data_Mes) %>%
    summarise(
      tmin = mean(tmin, na.rm = TRUE),
      tmax = mean(tmax, na.rm = TRUE),
      .groups = "drop"
    )
  
  df_balanco_mensal %>%
    select(Data_Mes, evapo) %>%
    left_join(df_xavier_mensal, by = "Data_Mes") %>%
    filter(!is.na(evapo), !is.na(tmin), !is.na(tmax)) %>%
    mutate(
      cod_bacia     = cod_bacia,
      nome_exibicao = nome_label
    )
}

# 2. Empilhar dados mantendo a ordem das bacias
ordem_niveis <- sapply(bacias_info, function(x) x$cod)

df_corr_bruto <- bind_rows(lapply(bacias_info, processar_correlacao)) %>%
  mutate(cod_bacia = factor(cod_bacia, levels = ordem_niveis))

# 3. Pivotar para formato longo (duas colunas: Tmin e Tmax)
df_corr_longo <- df_corr_bruto %>%
  pivot_longer(
    cols = c(tmin, tmax),
    names_to = "tipo_temp",
    values_to = "temp_valor"
  ) %>%
  mutate(
    tipo_temp = factor(
      tipo_temp,
      levels = c("tmin", "tmax"),
      labels = c("Temperatura Mínima (°C)", "Temperatura Máxima (°C)")
    )
  )

# 4. Cálculo dos coeficientes de correlação (R e R²) para os rótulos internos
df_stats_rotulo <- df_corr_longo %>%
  group_by(cod_bacia, nome_exibicao, tipo_temp) %>%
  summarise(
    r_val  = cor(temp_valor, evapo, use = "complete.obs"),
    r2_val = r_val^2,
    x_pos  = min(temp_valor, na.rm = TRUE),
    y_pos  = max(evapo, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    # Rótulo interno com nome da bacia apenas na 1ª coluna (Tmin) para não poluir
    texto_label = ifelse(
      grepl("Mínima", tipo_temp),
      sprintf("%s\nr = %.2f (R² = %.2f)", nome_exibicao, r_val, r2_val),
      sprintf("r = %.2f (R² = %.2f)", r_val, r2_val)
    )
  )

# 5. Gráfico com 6 linhas (bacias) e 2 colunas (Tmin e Tmax)
p_correlacao_6x2 <- ggplot(df_corr_longo, aes(x = temp_valor, y = evapo)) +
  
  # Pontos de dispersão
  geom_point(color = "#7570B3", alpha = 0.5, size = 1.3) +
  
  # Reta de tendência linear
  geom_smooth(method = "lm", se = FALSE, color = "#d95f02", linewidth = 0.8) +
  
  # Rótulo de texto dentro de cada painel
  geom_text(
    data = df_stats_rotulo,
    aes(x = x_pos, y = y_pos, label = texto_label),
    hjust = 0,
    vjust = 1,
    size = 3.2,
    fontface = "bold",
    color = "#222222",
    lineheight = 0.9
  ) +
  
  # Matriz: linhas = bacias, colunas = tipo_temp
  facet_grid(
    rows = vars(cod_bacia),
    cols = vars(tipo_temp),
    scales = "free"
  ) +
  
  scale_y_continuous(
    name = "ET Balanço (mm/mês)",
    expand = expansion(mult = c(0.05, 0.18))
  ) +
  scale_x_continuous(
    name = "Temperatura Média Mensal (°C)",
    expand = expansion(mult = c(0.05, 0.05))
  ) +
  
  theme_minimal(base_size = 11) +
  theme(
    # Mantém cabeçalho apenas no topo das 2 colunas (Tmin e Tmax)
    strip.text.x = element_text(face = "bold", size = 11, margin = margin(b = 6)),
    strip.text.y = element_blank(), # Remove a faixa lateral das bacias
    strip.background = element_blank(),
    panel.spacing.y = unit(0.3, "lines"),
    panel.spacing.x = unit(0.8, "lines"),
    axis.title = element_text(color = "#333333", face = "bold"),
    panel.grid.minor = element_blank()
  )

print(p_correlacao_6x2)

# 6. Salvar imagem com proporção vertical para acomodar as 6 linhas
ggsave(
  filename = file.path(pasta_saida, "correlacao_et_temp_6x2.png"),
  plot     = p_correlacao_6x2,
  width    = 9,
  height   = 16,
  dpi      = 300
)

#%% correlacao e rmse
# 1. Função para carregar e alinhar os dados mensais
# 1. Função para carregar e alinhar os dados mensais
carregar_dados_metricas <- function(info) {
  cod_bacia  <- info$cod
  nome_label <- info$nome_exibicao
  
  load(paste0("/mnt/externo/mestrado_note/evapotranspiration_basin/results/produto_evapo/", cod_bacia, "/df_produtos/df_balanco_mensal.bin"))
  df_MODIS_raw <- read.csv(paste0("/mnt/externo/mestrado_note/evapotranspiration_basin/data/modis_ET/ET_8dias_", cod_bacia, ".csv")) %>%
    mutate(date = as.Date(date))
  load(paste0("/mnt/externo/mestrado_note/evapotranspiration_basin/data/xavier/df_data/df_xavier_", cod_bacia, ".bin"))
  
  df_modis_diario <- df_MODIS_raw %>%
    arrange(date) %>%
    mutate(
      et_modis = mean / 8,
      date_end = lead(date, default = max(date) + days(8)) - days(1)
    ) %>%
    rowwise() %>%
    mutate(data = list(seq(date, date_end, by = "day"))) %>%
    unnest(data) %>%
    ungroup() %>%
    select(data, et_modis)
  
  df_xavier_mensal <- df_xavier %>%
    mutate(Data_Mes = floor_date(data, unit = "month")) %>%
    group_by(Data_Mes) %>%
    summarise(
      eto_xavier = sum(eto, na.rm = TRUE),
      .groups = "drop"
    )
  
  df_modis_mensal <- df_modis_diario %>%
    mutate(Data_Mes = floor_date(data, unit = "month")) %>%
    group_by(Data_Mes) %>%
    summarise(
      et_modis_tot = sum(et_modis, na.rm = TRUE),
      .groups = "drop"
    )
  
  df_balanco_mensal %>%
    select(Data_Mes, evapo) %>%
    left_join(df_xavier_mensal, by = "Data_Mes") %>%
    left_join(df_modis_mensal,  by = "Data_Mes") %>%
    mutate(
      cod_bacia = cod_bacia,
      nome_exibicao = nome_label
    )
}

# 2. Consolidação de todas as observações
df_metricas_bruto <- bind_rows(lapply(bacias_info, carregar_dados_metricas))

# 3. Função de cálculo sem as colunas N
calcular_estatisticas <- function(df, rotulo) {
  dados_modis  <- df %>% filter(!is.na(evapo) & !is.na(et_modis_tot))
  dados_xavier <- df %>% filter(!is.na(evapo) & !is.na(eto_xavier))
  
  tibble(
    Bacia = rotulo,
    `r (Evapo x MODIS)` = cor(dados_modis$evapo, dados_modis$et_modis_tot, method = "pearson"),
    `RMSE (Evapo x MODIS) [mm]` = sqrt(mean((dados_modis$evapo - dados_modis$et_modis_tot)^2)),
    `r (Evapo x Xavier)` = cor(dados_xavier$evapo, dados_xavier$eto_xavier, method = "pearson"),
    `RMSE (Evapo x Xavier) [mm]` = sqrt(mean((dados_xavier$evapo - dados_xavier$eto_xavier)^2))
  )
}

# 4. Cálculo por bacia individual
tabela_por_bacia <- df_metricas_bruto %>%
  group_split(cod_bacia) %>%
  lapply(function(sub_df) {
    nome <- unique(sub_df$nome_exibicao)
    calcular_estatisticas(sub_df, nome)
  }) %>%
  bind_rows()

# Garantir a mesma sequência definida na lista
ordem_bacias <- sapply(bacias_info, function(x) x$nome_exibicao)
tabela_por_bacia <- tabela_por_bacia %>%
  arrange(match(Bacia, ordem_bacias))

# 5. Cálculo para a Série Geral (todas as bacias)
tabela_serie_geral <- calcular_estatisticas(df_metricas_bruto, "Série Geral (Todas as Bacias)")

# 6. Unificação e arredondamento
tabela_final <- bind_rows(tabela_por_bacia, tabela_serie_geral) %>%
  mutate(across(where(is.numeric), ~ round(., 2)))

# 7. Exibição e salvamento
print(kable(tabela_final, align = "lcccc"))

write.csv(
  tabela_final,
  file = file.path(pasta_saida, "tabela_rmse_correlacao_et_modis_xavier.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)


#%%