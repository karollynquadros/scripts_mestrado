library(sf)
library(dplyr)
library(tidyr)
library(lubridate)
library(ggplot2)
library(purrr)
library(patchwork)

# ==============================================================================
# 1. CAMINHOS E CONFIGURAÇÕES
# ==============================================================================

dir_results   <- "/mnt/externo/mestrado_note/evapotranspiration_basin/results"
caminho_base  <- file.path(dir_results, "produto_evapo")
dir_out       <- file.path(dir_results, "plots_gerais")
caminho_rimas <- "/mnt/externo/mestrado_note/evapotranspiration_basin/data/POCOS/20261227_00-22-14_rimas_nivel_agua.csv"

# Bacias que possuem poços RIMAS
info_bacias_rimas <- tribble(
  ~cod,           ~est,                        ~nome,
  "Ivai",         "estacao_64693000_conv_flu", "Ivaí",
  "Piquiri",      "estacao_64830000_conv_flu", "Piquiri",
  "Medio_Iguacu", "estacao_65883051_conv_flu", "Médio Iguaçu"
)

# ==============================================================================
# 2. LEITURA ÚNICA DO CSV DO RIMAS
# ==============================================================================

df_rimas_raw <- read.csv(caminho_rimas, sep = ";", dec = ",", stringsAsFactors = FALSE, check.names = FALSE)
if (ncol(df_rimas_raw) == 1) {
  df_rimas_raw <- read.csv(caminho_rimas, sep = ",", dec = ".", stringsAsFactors = FALSE, check.names = FALSE)
}
df_rimas_raw <- df_rimas_raw[, !is.na(names(df_rimas_raw)) & names(df_rimas_raw) != ""]

nomes_r  <- tolower(names(df_rimas_raw))
col_id   <- names(df_rimas_raw)[grepl("id", nomes_r)][1]
col_lat  <- names(df_rimas_raw)[grepl("lat", nomes_r)][1]
col_lon  <- names(df_rimas_raw)[grepl("lon", nomes_r)][1]
col_data <- names(df_rimas_raw)[grepl("data", nomes_r)][1]
col_na   <- names(df_rimas_raw)[grepl("nivel|nível", nomes_r)][1]

df_rimas <- df_rimas_raw %>%
  transmute(
    id_ponto = as.character(.data[[col_id]]),
    lat      = as.numeric(gsub(",", ".", .data[[col_lat]])),
    lon      = as.numeric(gsub(",", ".", .data[[col_lon]])),
    data     = dmy(.data[[col_data]]),
    na_m     = as.numeric(.data[[col_na]])
  ) %>%
  filter(!is.na(lat), !is.na(lon), !is.na(data), !is.na(na_m))

sf_pocos_unicos <- df_rimas %>%
  distinct(id_ponto, lon, lat) %>%
  st_as_sf(coords = c("lon", "lat"), crs = 4326)

# ==============================================================================
# 3. PROCESSAMENTO POR BACIA (GRÁFICOS + TABELA DE CORRELAÇÃO COM LAG)
# ==============================================================================

plots_lista <- list()
tabela_corr <- tibble()

for (i in seq_len(nrow(info_bacias_rimas))) {
  cod  <- info_bacias_rimas$cod[i]
  est  <- info_bacias_rimas$est[i]
  nome <- info_bacias_rimas$nome[i]
  
  path_shp   <- file.path(caminho_base, cod, "whitebox_output", est, "delimitada.shp")
  path_grace <- file.path(caminho_base, cod, "df_data", "df_grace_bacia.bin")
  
  if (!file.exists(path_shp) || !file.exists(path_grace)) {
    warning("Arquivos não encontrados para: ", nome)
    next
  }
  
  # Carrega limite da bacia e GRACE já pronto
  bacia <- suppressWarnings(st_read(path_shp, quiet = TRUE)) %>%
    st_make_valid() %>%
    st_transform(4326)
  
  env_g <- new.env()
  load(path_grace, envir = env_g)
  df_grace <- env_g$df_grace_bacia %>% mutate(data = as.Date(data))
  
  # Filtra poços dentro da bacia
  pocos_bacia <- st_filter(sf_pocos_unicos, bacia)
  if (nrow(pocos_bacia) == 0) next
  
  # Dados diretos dos poços (para o gráfico)
  df_p_direto <- df_rimas %>%
    filter(id_ponto %in% pocos_bacia$id_ponto) %>%
    arrange(id_ponto, data) %>%
    group_by(id_ponto) %>%
    mutate(
      na_anom_inv = -(na_m - mean(na_m, na.rm = TRUE)),
      z_rimas     = as.numeric(scale(na_anom_inv))
    ) %>%
    ungroup()
  
  # Recorta GRACE para o mesmo período dos poços
  df_g_pad <- df_grace %>%
    filter(data >= min(df_p_direto$data) & data <= max(df_p_direto$data)) %>%
    mutate(z_grace = as.numeric(scale(grace)))
  
  # Calcula correlação mensal (lag 0 e melhor lag entre 0 e 3 meses)
  df_g_mes <- df_grace %>%
    mutate(data_mes = floor_date(data, "month")) %>%
    group_by(data_mes) %>%
    summarise(grace_mes = mean(grace, na.rm = TRUE), .groups = "drop")
  
  for (p_id in unique(df_p_direto$id_ponto)) {
    df_p_mes <- df_p_direto %>%
      filter(id_ponto == p_id) %>%
      mutate(data_mes = floor_date(data, "month")) %>%
      group_by(data_mes) %>%
      summarise(na_anom = mean(na_anom_inv, na.rm = TRUE), .groups = "drop") %>%
      inner_join(df_g_mes, by = "data_mes") %>%
      arrange(data_mes)
    
    # Testa lag de 0 a 3 meses (poço atrasado em relação ao GRACE)
    lags <- 0:3
    rs <- map_dbl(lags, function(l) {
      if (l == 0) {
        cor(df_p_mes$grace_mes, df_p_mes$na_anom, use = "complete.obs")
      } else {
        cor(dplyr::lag(df_p_mes$grace_mes, l), df_p_mes$na_anom, use = "complete.obs")
      }
    })
    
    melhor_idx <- which.max(rs)
    tabela_corr <- bind_rows(
      tabela_corr,
      tibble(
        Bacia      = nome,
        Poco       = p_id,
        N_meses    = nrow(df_p_mes),
        Periodo    = sprintf("%d--%d", year(min(df_p_mes$data_mes)), year(max(df_p_mes$data_mes))),
        r_lag0     = rs[1],
        Melhor_lag = lags[melhor_idx],
        r_melhor   = rs[melhor_idx]
      )
    )
  }
  
  # Cria subplot da bacia
  ids_unicos <- unique(df_p_direto$id_ponto)
  p <- ggplot() +
    geom_hline(yintercept = 0, linetype = "dashed", color = "gray65") +
    geom_line(
      data = df_p_direto,
      aes(x = data, y = z_rimas, color = paste0("Poço ", id_ponto)),
      linewidth = 0.5, alpha = 0.85
    ) +
    geom_line(
      data = df_g_pad,
      aes(x = data, y = z_grace, color = "GRACE (TWSA)"),
      linewidth = 0.85
    ) +
    scale_color_manual(
      values = c("GRACE (TWSA)" = "black",
                 setNames(scales::hue_pal()(length(ids_unicos)), paste0("Poço ", ids_unicos)))
    ) +
    labs(title = nome, x = NULL, y = "Z-score", color = NULL) +
    theme_minimal(base_size = 10) +
    theme(
      plot.title      = element_text(face = "bold", hjust = 0),
      legend.position = "bottom",
      legend.text     = element_text(size = 8)
    )
  
  plots_lista[[cod]] <- p
}

# ==============================================================================
# 4. SALVA PAINEL ÚNICO E IMPRIME TABELA DE CORRELAÇÃO
# ==============================================================================

painel_final <- wrap_plots(plots_lista, ncol = 1)


print(painel_final)
ggsave(
  filename = file.path(dir_out, "painel_validacao_grace_rimas_3_bacias.png"),
  plot     = painel_final,
  width    = 11,
  height   = 9.5,
  dpi      = 300
)

cat("\n=== TABELA DE CORRELAÇÃO GRACE vs. POÇOS RIMAS ===\n")
print(tabela_corr)
library(ggrepel)

# ==============================================================================
# 5. VERIFICAÇÃO DE DATAS (INCLUINDO TIBAGI) + MAPA GERAL COM ID DOS POÇOS
# ==============================================================================

dir_shapes <- "/mnt/externo/mestrado_note/evapotranspiration_basin/data/shapes"

# 1. Lê o estado do Paraná
uf_pr <- st_read(file.path(dir_shapes, "BR_UF_2022/BR_UF_2022.shp"), quiet = TRUE) %>%
  filter(SIGLA_UF == "PR") %>%
  st_transform(4326)

# 2. Lê os shapefiles de TODAS as 6 bacias
info_6_bacias <- tribble(
  ~cod,           ~est,                        ~nome,
  "Ivai",         "estacao_64693000_conv_flu", "Ivaí",
  "Piquiri",      "estacao_64830000_conv_flu", "Piquiri", # Confirme se é 64830000 ou 64890000
  "Tibagi",       "estacao_64506000_conv_flu", "Tibagi",
  "Alto_Iguacu",  "estacao_26025035_tele_flu", "Alto Iguaçu",
  "Medio_Iguacu", "estacao_65883051_conv_flu", "Médio Iguaçu",
  "Baixo_Iguacu", "estacao_25345435_tele_flu", "Baixo Iguaçu"
)

bacias_6_sf <- pmap_dfr(info_6_bacias, function(cod, est, nome) {
  path_shp <- file.path(caminho_base, cod, "whitebox_output", est, "delimitada.shp")
  if (!file.exists(path_shp)) return(NULL)
  suppressWarnings(st_read(path_shp, quiet = TRUE)) %>%
    st_make_valid() %>%
    st_transform(4326) %>%
    mutate(cod = cod, nome = nome)
})

# 3. Cruza todos os poços do CSV com as 6 bacias
pocos_6_bacias <- st_join(sf_pocos_unicos, bacias_6_sf %>% select(nome), left = TRUE)

# 4. DIAGNÓSTICO DE DATAS: verifica todos os poços que caem dentro das 6 bacias
# (especialmente para entender por que o do Tibagi não coincidiu com o GRACE)
resumo_datas_pocos <- df_rimas %>%
  inner_join(
    pocos_6_bacias %>% st_drop_geometry() %>% filter(!is.na(nome)),
    by = "id_ponto"
  ) %>%
  group_by(nome, id_ponto) %>%
  summarise(
    data_min = min(data, na.rm = TRUE),
    data_max = max(data, na.rm = TRUE),
    n_obs    = n(),
    .groups  = "drop"
  ) %>%
  arrange(nome, id_ponto)

cat("\n=== DIAGNÓSTICO DE DATAS DOS POÇOS DENTRO DAS 6 BACIAS ===\n")
print(resumo_datas_pocos)

# Também verifica se algum poço do Tibagi ficou sem data válida no dmy()
cat("\n=== POÇOS NO CSV COM DATA = NA (SE HOUVER) ===\n")
df_rimas_na_data <- df_rimas_raw %>%
  transmute(
    id_ponto = as.character(.data[[col_id]]),
    data_txt = .data[[col_data]],
    data_ok  = suppressWarnings(dmy(.data[[col_data]]))
  ) %>%
  filter(is.na(data_ok)) %>%
  count(id_ponto, name = "n_datas_invalidas")
print(df_rimas_na_data)

# 5. Prepara coordenadas dos poços dentro das 6 bacias para os rótulos do mapa
coords_pocos_dentro <- pocos_6_bacias %>%
  filter(!is.na(nome)) %>%
  mutate(
    lon = st_coordinates(.)[, 1],
    lat = st_coordinates(.)[, 2]
  ) %>%
  st_drop_geometry()

# 6. Mapa geral com as 6 bacias, todos os poços e ID dos poços dentro das bacias
p_mapa_final <- ggplot() +
  geom_sf(data = uf_pr, fill = "gray97", color = "gray60", linewidth = 0.4) +
  geom_sf(data = bacias_6_sf, aes(fill = nome), color = "gray30", linewidth = 0.5, alpha = 0.45) +
  # Poços fora das 6 bacias (cinza)
  geom_sf(
    data = pocos_6_bacias %>% filter(is.na(nome)),
    color = "gray55", size = 1.6, alpha = 0.55
  ) +
  # Poços dentro das 6 bacias (destacados)
  geom_sf(
    data = pocos_6_bacias %>% filter(!is.na(nome)),
    fill = "#d95f02", color = "black", shape = 21, size = 2.8, stroke = 0.4
  ) +
  # Rótulo com o ID do poço (sem sobreposição)
  geom_text_repel(
    data = coords_pocos_dentro,
    aes(x = lon, y = lat, label = id_ponto),
    size = 2.6,
    fontface = "bold",
    color = "black",
    bg.color = "white",
    bg.r = 0.15,
    box.padding = 0.35,
    point.padding = 0.25,
    max.overlaps = Inf
  ) +
  labs(
    title    = "Localização dos Poços RIMAS nas 6 Bacias do Paraná",
    subtitle = sprintf("Total no CSV: %d | Dentro das 6 bacias: %d",
                       nrow(sf_pocos_unicos), nrow(coords_pocos_dentro)),
    fill     = "Bacia",
    x = "Longitude", y = "Latitude"
  ) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "right")

print(p_mapa_final)

ggsave(
  filename = file.path(dir_out, "mapa_geral_pocos_rimas_6_bacias_com_id.png"),
  plot     = p_mapa_final,
  width    = 11,
  height   = 7,
  dpi      = 300
)