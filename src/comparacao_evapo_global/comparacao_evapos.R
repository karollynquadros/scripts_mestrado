library(dplyr)
library(tidyr)
library(lubridate)
library(ggplot2)
library(knitr)

#%% # 1. DEFINIÇÃO DAS BACIAS E DIRETÓRIOS
bacias_info <- list(
  list(cod = "Alto_Iguacu",   est = "shape", nome_exibicao = "Alto Iguaçu"),
  list(cod = "Ivai",          est = "estacao_64693000_conv_flu", nome_exibicao = "Ivaí"),
  list(cod = "Piquiri",       est = "estacao_64890000_conv_flu", nome_exibicao = "Piquiri"),
  list(cod = "Tibagi",        est = "estacao_64506000_conv_flu", nome_exibicao = "Tibagi"),
  list(cod = "Medio_Iguacu",  est = "shape", nome_exibicao = "Médio Iguaçu"),
  list(cod = "Baixo_Iguacu",  est = "shape", nome_exibicao = "Baixo Iguaçu")
)

pasta_saida <- "/mnt/externo/mestrado_note/evapotranspiration_basin/results/comparacao_evapo_global/"

#%% # 2. CARREGAMENTO E UNIFICAÇÃO DOS DADOS MENSAIS (TODAS AS BACIAS)
carregar_bacia <- function(info) {
  cod_bacia  <- info$cod
  nome_label <- info$nome_exibicao
  
  load(paste0("/mnt/externo/mestrado_note/evapotranspiration_basin/results/produto_evapo/", cod_bacia, "/df_produtos/df_balanco_mensal.bin"))
  df_MODIS <- read.csv(paste0("/mnt/externo/mestrado_note/evapotranspiration_basin/data/modis_ET/ET_MODIS_mensal_", cod_bacia, ".csv")) %>%
    mutate(date = as.Date(date))
  df_ERA5 <- read.csv(paste0("/mnt/externo/mestrado_note/evapotranspiration_basin/data/ERA5/ET_ERA5_mensal_", cod_bacia, ".csv")) %>%
    mutate(date = as.Date(date))
  load(paste0("/mnt/externo/mestrado_note/evapotranspiration_basin/results/comparacao_evapo_global/xavier/df_data/df_xavier_", cod_bacia, ".bin"))
  
  df_xavier_mensal <- df_xavier %>%
    mutate(Data_Mes = floor_date(Data, unit = "month")) %>%
    group_by(Data_Mes) %>%
    summarise(
      tmax_xavier = mean(tmax, na.rm = TRUE),
      tmed_xavier = mean(tmed, na.rm = TRUE),
      tmin_xavier = mean(tmin, na.rm = TRUE),
      eto_xavier  = sum(eto, na.rm = TRUE),
      .groups     = "drop"
    )
  
  df_balanco_mensal %>%
    inner_join(df_xavier_mensal, by = "Data_Mes") %>%
    inner_join(df_MODIS %>% select(Data_Mes = date, evapo_modis = mean), by = "Data_Mes") %>%
    inner_join(df_ERA5  %>% select(Data_Mes = date, evapo_era5  = mean), by = "Data_Mes") %>%
    mutate(
      cod_bacia     = cod_bacia,
      nome_exibicao = nome_label
    )
}

ordem_niveis <- sapply(bacias_info, function(x) x$cod)

df_todas_bacias <- bind_rows(lapply(bacias_info, carregar_bacia)) %>%
  mutate(cod_bacia = factor(cod_bacia, levels = ordem_niveis))

#%% # 3. PARTE 1: GRÁFICO UNIFICADO (6 LINHAS x 1 COLUNA)
cols_produtos <- intersect(
  c("evapo_modis", "evapo_era5", "evapo_fldas", "eto_xavier"),
  names(df_todas_bacias)
)

df_balanco_todas <- df_todas_bacias %>%
  select(cod_bacia, nome_exibicao, Data_Mes, evapo) %>%
  filter(!is.na(evapo))

df_linhas_todas <- df_todas_bacias %>%
  select(cod_bacia, nome_exibicao, Data_Mes, all_of(cols_produtos)) %>%
  pivot_longer(
    cols = all_of(cols_produtos),
    names_to = "variavel",
    values_to = "valor"
  ) %>%
  mutate(variavel = factor(variavel, levels = cols_produtos))

# Coordenadas internas para o nome da bacia no canto superior esquerdo
df_rotulos <- df_todas_bacias %>%
  group_by(cod_bacia, nome_exibicao) %>%
  summarise(
    x_pos = min(Data_Mes, na.rm = TRUE) + days(45),
    y_pos = max(c(evapo, evapo_modis, evapo_era5, eto_xavier), na.rm = TRUE) * 0.94,
    .groups = "drop"
  )

cores_et <- c(
  "evapo_modis" = "#d95f02", # Laranja Queimado (ET MODIS)
  "evapo_era5"  = "#084081", # Azul Marinho Profundo (ET ERA5-Land)
  "evapo_fldas" = "#e7298a", # Magenta Escuro (ET FLDAS)
  "eto_xavier"  = "#009E73", # Verde Teal (ETo Xavier)
  "evapo"       = "#7570B3"  # Roxo Sóbrio (ET Balanço)
)

labels_et <- c(
  "evapo_modis" = "ET MODIS",
  "evapo_era5"  = "ET ERA5-Land",
  "evapo_fldas" = "ET FLDAS",
  "eto_xavier"  = "ETo Xavier",
  "evapo"       = "ET Balanço"
)

p_painel_6_bacias <- ggplot() +
  geom_area(
    data = df_balanco_todas,
    aes(x = Data_Mes, y = evapo),
    fill  = "#7570B3",
    alpha = 0.25
  ) +
  geom_line(
    data = df_balanco_todas,
    aes(x = Data_Mes, y = evapo, color = "evapo"),
    linewidth = 0.7
  ) +
  geom_line(
    data = df_linhas_todas,
    aes(x = Data_Mes, y = valor, color = variavel),
    linewidth = 0.8,
    alpha = 0.9
  ) +
  geom_text(
    data = df_rotulos,
    aes(x = x_pos, y = y_pos, label = nome_exibicao),
    hjust = 0,
    vjust = 1,
    fontface = "bold",
    size = 3.3,
    color = "#222222"
  ) +
  facet_wrap(~ cod_bacia, ncol = 1, scales = "free_y") +
  scale_y_continuous(
    name = "Evapotranspiração (mm/mês)",
    expand = expansion(mult = c(0, 0.14))
  ) +
  scale_x_date(
    date_breaks = "2 years",
    date_labels = "%Y"
  ) +
  scale_color_manual(
    values = cores_et[c(cols_produtos, "evapo")],
    labels = labels_et[c(cols_produtos, "evapo")],
    breaks = c(cols_produtos, "evapo")
  ) +
  labs(
    x = NULL,
    color = NULL
  ) +
  theme_minimal(base_size = 11) +
  theme(
    legend.position  = "bottom",
    legend.text      = element_text(size = 10.5),
    strip.text       = element_blank(),
    strip.background = element_blank(),
    panel.spacing.y  = unit(0.2, "lines"),
    axis.title.y     = element_text(color = "#333333", face = "bold"),
    axis.text        = element_text(color = "gray25"),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(color = "gray92", linewidth = 0.3)
  )

print(p_painel_6_bacias)

ggsave(
  filename = file.path(pasta_saida, "series_todas_bacias_unificado.png"),
  plot     = p_painel_6_bacias,
  width    = 12,
  height   = 16,
  dpi      = 300,
  bg       = "white"
)

#%% # 5. PARTE 3: DIAGRAMA DE TAYLOR (1 LINHA x 2 COLUNAS: MENSAL vs. CLIMATOLOGIA)
library(lubridate)
library(patchwork)

# 1. Preparar os dados da Série Mensal Completa
df_mensal_long <- df_todas_bacias %>%
  select(Bacia = nome_exibicao, Data_Mes, obs = evapo, evapo_modis, evapo_era5) %>%
  filter(!is.na(obs)) %>%
  pivot_longer(
    cols = c(evapo_modis, evapo_era5),
    names_to = "Produto",
    values_to = "mod"
  ) %>%
  mutate(
    Escala  = "Série Mensal Completa",
    Produto = recode(
      Produto,
      "evapo_modis" = "MODIS (MOD16A2GF)",
      "evapo_era5"  = "ERA5-Land"
    )
  ) %>%
  filter(!is.na(mod))

# 2. Preparar os dados da Climatologia Mensal (Ciclo Médio - 12 meses por bacia)
df_clim_long <- df_todas_bacias %>%
  mutate(Mes = month(Data_Mes)) %>%
  group_by(Bacia = nome_exibicao, Mes) %>%
  summarise(
    obs         = mean(evapo,       na.rm = TRUE),
    evapo_modis = mean(evapo_modis, na.rm = TRUE),
    evapo_era5  = mean(evapo_era5,  na.rm = TRUE),
    .groups     = "drop"
  ) %>%
  pivot_longer(
    cols = c(evapo_modis, evapo_era5),
    names_to = "Produto",
    values_to = "mod"
  ) %>%
  mutate(
    Escala  = "Climatologia Mensal (12 meses)",
    Produto = recode(
      Produto,
      "evapo_modis" = "MODIS (MOD16A2GF)",
      "evapo_era5"  = "ERA5-Land"
    )
  ) %>%
  filter(!is.na(mod))

# 3. Função para gerar cada painel do Diagrama de Taylor
criar_painel_taylor <- function(df_escala, titulo_painel) {
  
  # Calcula coordenadas exatas (x, y) normalizadas por bacia
  dados_pontos <- df_escala %>%
    group_by(Bacia, Produto) %>%
    summarise(
      r       = cor(obs, mod, use = "complete.obs"),
      sd_norm = sd(mod, na.rm = TRUE) / sd(obs, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      x = sd_norm * r,
      y = sd_norm * sin(acos(pmin(pmax(r, -1), 1)))
    )
  
  # Gera o fundo polar original do openair
  res_taylor <- TaylorDiagram(
    mydata    = df_escala,
    obs       = "obs",
    mod       = "mod",
    group     = "Produto",
    normalise = TRUE,
    plot      = FALSE
  )
  
  p_base <- res_taylor$plot
  
  # Remove os pontos cinzas padrão do openair
  p_base$layers <- Filter(function(layer) !inherits(layer$geom, "GeomPoint"), p_base$layers)
  
  # Edita camadas de texto: apaga "Centered RMS error" e traduz "Correlation"
  p_base$layers <- lapply(p_base$layers, function(layer) {
    if (inherits(layer$geom, c("GeomText", "GeomLabel"))) {
      if (!is.null(layer$data) && "label" %in% names(layer$data)) {
        layer$data <- layer$data %>%
          filter(!grepl("Centered|RMS", label, ignore.case = TRUE)) %>%
          mutate(label = gsub("Correlation", "Correlação", label, ignore.case = TRUE))
      }
      if (!is.null(layer$aes_params$label)) {
        if (grepl("Centered|RMS", layer$aes_params$label, ignore.case = TRUE)) {
          return(NULL)
        }
        layer$aes_params$label <- gsub("Correlation", "Correlação", layer$aes_params$label, ignore.case = TRUE)
      }
    }
    layer
  })
  p_base$layers <- Filter(Negate(is.null), p_base$layers)
  
  cores_bacias <- c(
    "Alto Iguaçu"  = "#1b9e77",
    "Médio Iguaçu" = "#d95f02",
    "Baixo Iguaçu" = "#7570b3",
    "Ivaí"         = "#e7298a",
    "Piquiri"      = "#66a61e",
    "Tibagi"       = "#e6ab02"
  )
  
  # Adiciona os pontos sem alterar o sistema polar do openair
  p_base +
    geom_point(
      data  = dados_pontos,
      aes(x = x, y = y, color = Bacia, shape = Produto),
      size  = 2.1,
      alpha = 0.80
    ) +
    scale_color_manual(values = cores_bacias, name = "Bacia:") +
    scale_shape_manual(
      values = c("MODIS (MOD16A2GF)" = 17, "ERA5-Land" = 15),
      name   = "Produto:"
    ) +
    guides(
      color = guide_legend(nrow = 2, byrow = TRUE, override.aes = list(shape = 19, size = 2.4, alpha = 1)),
      shape = guide_legend(nrow = 2, byrow = TRUE, override.aes = list(size = 2.4, alpha = 1))
    ) +
    labs(
      title = titulo_painel,
      x     = "Desvio Padrão Normalizado",
      y     = "Desvio Padrão Normalizado"
    ) +
    theme(
      plot.title      = element_text(face = "bold", size = 10.5, hjust = 0, color = "#222222"),
      plot.margin     = margin(5, 8, 5, 8),
      legend.title    = element_text(face = "bold", size = 9),
      legend.text     = element_text(size = 8.5),
      legend.key.size = unit(0.4, "cm"),
      legend.spacing.x = unit(0.3, "cm")
    )
}

# 4. Cria os dois gráficos individuais
p_taylor_mensal <- criar_painel_taylor(df_mensal_long, "(a) Série Mensal Completa")
p_taylor_clim   <- criar_painel_taylor(df_clim_long,   "(b) Climatologia Mensal (Ciclo Médio)")

# 5. Une em 1 linha x 2 colunas com legendas lado a lado na parte inferior
p_taylor_duplo <- (p_taylor_mensal + p_taylor_clim) +
  plot_layout(ncol = 2, guides = "collect") &
  theme(
    legend.position   = "bottom",
    legend.box        = "horizontal",
    legend.box.just   = "center",
    legend.box.spacing = unit(0.2, "cm"),
    legend.margin     = margin(0, 0, 0, 0)
  )

# 6. Salva em alta resolução (proporção mais compacta: 10.5 x 5.4 in)
ggsave(
  filename = file.path(pasta_saida, "diagrama_taylor_mensal_e_climatologia.png"),
  plot     = p_taylor_duplo,
  width    = 10.5,
  height   = 5.4,
  dpi      = 300,
  bg       = "white"
)
#%%  ###################### tabela de taylor

library(dplyr)
library(tidyr)
library(lubridate)
library(ggplot2)
library(openair)
library(patchwork)
library(knitr)

#%% # 4. PARTE 2: TABELA DE MÉTRICAS (RMSE, CORRELAÇÃO DE PEARSON E PBIAS)
calc_rmse <- function(sim, obs) {
  validos <- !is.na(sim) & !is.na(obs)
  sqrt(mean((sim[validos] - obs[validos])^2))
}

calc_r <- function(sim, obs) {
  cor(sim, obs, use = "complete.obs", method = "pearson")
}

calc_pbias <- function(sim, obs) {
  validos <- !is.na(sim) & !is.na(obs)
  100 * sum(sim[validos] - obs[validos]) / sum(obs[validos])
}

calcular_tabela_bacia <- function(df, rotulo_bacia) {
  
  # A. Série Mensal Completa
  metricas_serie <- tibble(
    Bacia      = rotulo_bacia,
    Escala     = "Série Mensal Completa",
    Comparacao = c("Balanço vs Xavier", "Balanço vs MODIS", "Balanço vs ERA5"),
    RMSE       = c(
      calc_rmse(df$eto_xavier,  df$evapo),
      calc_rmse(df$evapo_modis, df$evapo),
      calc_rmse(df$evapo_era5,  df$evapo)
    ),
    Correlacao = c(
      calc_r(df$eto_xavier,  df$evapo),
      calc_r(df$evapo_modis, df$evapo),
      calc_r(df$evapo_era5,  df$evapo)
    ),
    PBIAS      = c(
      calc_pbias(df$eto_xavier,  df$evapo),
      calc_pbias(df$evapo_modis, df$evapo),
      calc_pbias(df$evapo_era5,  df$evapo)
    )
  )
  
  # B. Climatologia Mensal (Ciclo Médio - 12 meses)
  df_clim <- df %>%
    mutate(Mes = month(Data_Mes)) %>%
    group_by(Mes) %>%
    summarise(
      balanco_clim = mean(evapo,       na.rm = TRUE),
      xavier_clim  = mean(eto_xavier,  na.rm = TRUE),
      modis_clim   = mean(evapo_modis, na.rm = TRUE),
      era5_clim    = mean(evapo_era5,  na.rm = TRUE),
      .groups      = "drop"
    )
  
  metricas_clim <- tibble(
    Bacia      = rotulo_bacia,
    Escala     = "Climatologia Mensal (12 meses)",
    Comparacao = c("Balanço vs Xavier", "Balanço vs MODIS", "Balanço vs ERA5"),
    RMSE       = c(
      calc_rmse(df_clim$xavier_clim, df_clim$balanco_clim),
      calc_rmse(df_clim$modis_clim,  df_clim$balanco_clim),
      calc_rmse(df_clim$era5_clim,   df_clim$balanco_clim)
    ),
    Correlacao = c(
      calc_r(df_clim$xavier_clim, df_clim$balanco_clim),
      calc_r(df_clim$modis_clim,  df_clim$balanco_clim),
      calc_r(df_clim$era5_clim,   df_clim$balanco_clim)
    ),
    PBIAS      = c(
      calc_pbias(df_clim$xavier_clim, df_clim$balanco_clim),
      calc_pbias(df_clim$modis_clim,  df_clim$balanco_clim),
      calc_pbias(df_clim$era5_clim,   df_clim$balanco_clim)
    )
  )
  
  bind_rows(metricas_serie, metricas_clim)
}

# Calcular para cada bacia na ordem da lista
tabela_por_bacia <- lapply(bacias_info, function(info) {
  sub_df <- df_todas_bacias %>% filter(cod_bacia == info$cod)
  calcular_tabela_bacia(sub_df, info$nome_exibicao)
}) %>%
  bind_rows()

# Calcular para a Série Geral (todas as bacias unificadas)
tabela_serie_geral <- calcular_tabela_bacia(df_todas_bacias, "Série Geral (Todas as Bacias)")

# Consolidar, arredondar e salvar CSV
tabela_metricas_final <- bind_rows(tabela_por_bacia, tabela_serie_geral) %>%
  mutate(
    RMSE       = round(RMSE, 2),
    Correlacao = round(Correlacao, 3),
    PBIAS      = round(PBIAS, 2)
  )

print(kable(tabela_metricas_final, align = "lllccc"))

write.csv(
  tabela_metricas_final,
  file = file.path(pasta_saida, "tabela_metricas_mensal_e_climatologia.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

#%% # 5. PARTE 3: DIAGRAMA DE TAYLOR (1 LINHA x 2 COLUNAS: MENSAL vs. CLIMATOLOGIA)

# 1. Preparar os dados da Série Mensal Completa
df_mensal_long <- df_todas_bacias %>%
  select(Bacia = nome_exibicao, Data_Mes, obs = evapo, evapo_modis, evapo_era5) %>%
  filter(!is.na(obs)) %>%
  pivot_longer(
    cols = c(evapo_modis, evapo_era5),
    names_to = "Produto",
    values_to = "mod"
  ) %>%
  mutate(
    Escala  = "Série Mensal Completa",
    Produto = recode(
      Produto,
      "evapo_modis" = "MODIS (MOD16A2GF)",
      "evapo_era5"  = "ERA5-Land"
    )
  ) %>%
  filter(!is.na(mod))

# 2. Preparar os dados da Climatologia Mensal (Ciclo Médio - 12 meses por bacia)
df_clim_long <- df_todas_bacias %>%
  mutate(Mes = month(Data_Mes)) %>%
  group_by(Bacia = nome_exibicao, Mes) %>%
  summarise(
    obs         = mean(evapo,       na.rm = TRUE),
    evapo_modis = mean(evapo_modis, na.rm = TRUE),
    evapo_era5  = mean(evapo_era5,  na.rm = TRUE),
    .groups     = "drop"
  ) %>%
  pivot_longer(
    cols = c(evapo_modis, evapo_era5),
    names_to = "Produto",
    values_to = "mod"
  ) %>%
  mutate(
    Escala  = "Climatologia Mensal (12 meses)",
    Produto = recode(
      Produto,
      "evapo_modis" = "MODIS (MOD16A2GF)",
      "evapo_era5"  = "ERA5-Land"
    )
  ) %>%
  filter(!is.na(mod))

# 3. Função para gerar cada painel do Diagrama de Taylor
criar_painel_taylor <- function(df_escala, titulo_painel) {
  
  # Calcula coordenadas exatas (x, y) normalizadas por bacia
  dados_pontos <- df_escala %>%
    group_by(Bacia, Produto) %>%
    summarise(
      r       = cor(obs, mod, use = "complete.obs"),
      sd_norm = sd(mod, na.rm = TRUE) / sd(obs, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      x = sd_norm * r,
      y = sd_norm * sin(acos(pmin(pmax(r, -1), 1)))
    )
  
  # Gera o fundo polar original do openair
  res_taylor <- TaylorDiagram(
    mydata    = df_escala,
    obs       = "obs",
    mod       = "mod",
    group     = "Produto",
    normalise = TRUE,
    plot      = FALSE
  )
  
  p_base <- res_taylor$plot
  
  # Remove os pontos cinzas padrão do openair
  p_base$layers <- Filter(function(layer) !inherits(layer$geom, "GeomPoint"), p_base$layers)
  
  # Edita camadas de texto: apaga "Centered RMS error" e traduz "Correlation"
  p_base$layers <- lapply(p_base$layers, function(layer) {
    if (inherits(layer$geom, c("GeomText", "GeomLabel"))) {
      if (!is.null(layer$data) && "label" %in% names(layer$data)) {
        layer$data <- layer$data %>%
          filter(!grepl("Centered|RMS", label, ignore.case = TRUE)) %>%
          mutate(label = gsub("Correlation", "Correlação", label, ignore.case = TRUE))
      }
      if (!is.null(layer$aes_params$label)) {
        if (grepl("Centered|RMS", layer$aes_params$label, ignore.case = TRUE)) {
          return(NULL)
        }
        layer$aes_params$label <- gsub("Correlation", "Correlação", layer$aes_params$label, ignore.case = TRUE)
      }
    }
    layer
  })
  p_base$layers <- Filter(Negate(is.null), p_base$layers)
  
  cores_bacias <- c(
    "Alto Iguaçu"  = "#1b9e77",
    "Médio Iguaçu" = "#d95f02",
    "Baixo Iguaçu" = "#7570b3",
    "Ivaí"         = "#e7298a",
    "Piquiri"      = "#66a61e",
    "Tibagi"       = "#e6ab02"
  )
  
  # Adiciona os pontos sem alterar o sistema polar do openair
  p_base +
    geom_point(
      data  = dados_pontos,
      aes(x = x, y = y, color = Bacia, shape = Produto),
      size  = 2.3,
      alpha = 0.80
    ) +
    scale_color_manual(values = cores_bacias, name = "Bacia Hidrográfica") +
    scale_shape_manual(
      values = c("MODIS (MOD16A2GF)" = 17, "ERA5-Land" = 15),
      name   = "Produto"
    ) +
    guides(
      color = guide_legend(override.aes = list(shape = 19, size = 2.6, alpha = 1)),
      shape = guide_legend(override.aes = list(size = 2.6, alpha = 1))
    ) +
    labs(
      title = titulo_painel,
      x     = "Desvio Padrão Normalizado",
      y     = "Desvio Padrão Normalizado"
    ) +
    theme(
      plot.title   = element_text(face = "bold", size = 12, hjust = 0.5, color = "#222222"),
      legend.title = element_text(face = "bold", size = 10),
      legend.text  = element_text(size = 9.5)
    )
}

# 4. Cria os dois painéis individuais
p_taylor_mensal <- criar_painel_taylor(df_mensal_long, "(a) Série Mensal Completa")
p_taylor_clim   <- criar_painel_taylor(df_clim_long,   "(b) Climatologia Mensal (Ciclo Médio)")

# 5. Une em 1 linha x 2 colunas com legenda compartilhada na base
p_taylor_duplo <- (p_taylor_mensal + p_taylor_clim) +
  plot_layout(ncol = 2, guides = "collect") &
  theme(legend.position = "bottom", legend.box = "vertical")

print(p_taylor_duplo)

# 6. Salva em alta resolução (300 DPI)
ggsave(
  filename = file.path(pasta_saida, "diagrama_taylor_mensal_e_climatologia.png"),
  plot     = p_taylor_duplo,
  width    = 12,
  height   = 6.8,
  dpi      = 300,
  bg       = "white"
)



#%% # 6. PARTE 4: CORRELAÇÃO EVAPO BALANÇO x TEMPERATURA MÉDIA XAVIER (POR BACIA)

# 1. Filtrar pares válidos e calcular estatísticas por bacia
df_disp_tmed <- df_todas_bacias %>%
  filter(!is.na(evapo), !is.na(tmed_xavier)) %>%
  mutate(
    nome_exibicao = factor(
      nome_exibicao,
      levels = sapply(bacias_info, function(x) x$nome_exibicao)
    )
  )

df_stats_tmed <- df_disp_tmed %>%
  group_by(cod_bacia, nome_exibicao) %>%
  summarise(
    r_val  = cor(tmed_xavier, evapo, method = "pearson"),
    r2_val = r_val^2,
    p_val  = cor.test(tmed_xavier, evapo)$p.value,
    x_pos  = min(tmed_xavier, na.rm = TRUE),
    y_pos  = max(evapo, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    sig = ifelse(p_val < 0.001, "p < 0.001", sprintf("p = %.3f", p_val)),
    label_corr = sprintf("r = %.2f (R² = %.2f)\n%s", r_val, r2_val, sig)
  )

# 2. Gráfico painel com 1 subplot por bacia (grid 3 colunas x 2 linhas)
p_corr_tmed_todas <- ggplot(df_disp_tmed, aes(x = tmed_xavier, y = evapo)) +
  
  # Pontos de dispersão
  geom_point(color = "#7570B3", alpha = 0.55, size = 1.8) +
  
  # Linha de ajuste linear (tendência)
  geom_smooth(method = "lm", se = TRUE, color = "#d95f02", fill = "#d95f02", alpha = 0.15, linewidth = 0.9) +
  
  # Caso queira forçar a linha identidade literal (y = x), descomente a linha abaixo:
  # geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "gray40", linewidth = 0.7) +
  
  # Rótulo com r, R² e p-valor no canto superior esquerdo de cada painel
  geom_text(
    data = df_stats_tmed,
    aes(x = x_pos, y = y_pos, label = label_corr),
    hjust = 0,
    vjust = 1,
    size = 3.4,
    fontface = "bold",
    color = "#222222",
    lineheight = 0.95
  ) +
  
  facet_wrap(~ nome_exibicao, ncol = 3, scales = "free") +
  
  scale_y_continuous(
    name = "ET Balanço (mm/mês)",
    expand = expansion(mult = c(0.05, 0.18))
  ) +
  scale_x_continuous(
    name = "Temperatura Média Mensal — Xavier (°C)",
    expand = expansion(mult = c(0.05, 0.05))
  ) +
  
  theme_minimal(base_size = 12) +
  theme(
    strip.text       = element_text(face = "bold", size = 11.5, color = "#222222"),
    strip.background = element_rect(fill = "#f4f4f4", color = NA),
    axis.title       = element_text(face = "bold", color = "#333333"),
    panel.grid.minor = element_blank(),
    panel.spacing    = unit(1, "lines")
  )

print(p_corr_tmed_todas)

ggsave(
  filename = file.path(pasta_saida, "correlacao_evapo_tmed_painel.png"),
  plot     = p_corr_tmed_todas,
  width    = 13,
  height   = 8,
  dpi      = 300,
  bg       = "white"
)

# 3. Opcional: salvar 1 arquivo PNG individual por bacia
for (info in bacias_info) {
  df_sub   <- df_disp_tmed  %>% filter(cod_bacia == info$cod)
  stat_sub <- df_stats_tmed %>% filter(cod_bacia == info$cod)
  
  p_ind <- ggplot(df_sub, aes(x = tmed_xavier, y = evapo)) +
    geom_point(color = "#7570B3", alpha = 0.6, size = 2.2) +
    geom_smooth(method = "lm", se = TRUE, color = "#d95f02", fill = "#d95f02", alpha = 0.15, linewidth = 1) +
    geom_text(
      data = stat_sub,
      aes(x = x_pos, y = y_pos, label = label_corr),
      hjust = 0, vjust = 1, size = 4, fontface = "bold", color = "#222222"
    ) +
    scale_y_continuous(name = "ET Balanço (mm/mês)", expand = expansion(mult = c(0.05, 0.16))) +
    scale_x_continuous(name = "Temperatura Média Mensal — Xavier (°C)") +
    labs(title = paste("Bacia", info$nome_exibicao)) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title       = element_text(face = "bold", size = 13, hjust = 0.5),
      axis.title       = element_text(face = "bold", color = "#333333"),
      panel.grid.minor = element_blank()
    )
  
  ggsave(
    filename = file.path(pasta_saida, paste0("disp_evapo_tmed_", info$cod, ".png")),
    plot     = p_ind,
    width    = 7,
    height   = 5.5,
    dpi      = 300,
    bg       = "white"
  )
}


#%% # BUDYKO MENSAL COM INCORPORAÇÃO DO GRACE (W = P - dS)
df_budyko_mensal_grace <- df_todas_bacias %>%
  filter(!is.na(evapo), !is.na(plu_med), !is.na(grace), !is.na(eto_xavier)) %>%
  mutate(
    nome_exibicao = factor(
      nome_exibicao,
      levels = sapply(bacias_info, function(x) x$nome_exibicao)
    ),
    # Água efetiva disponível no mês descontando a variação de armazenamento do GRACE
    W_disponivel = plu_med - grace
  ) %>%
  # Filtra meses fisicamente consistentes (onde há água disponível > 10 mm e ET > 0)
  filter(W_disponivel > 10, evapo > 0) %>%
  mutate(
    # Índices mensais corrigidos pelo GRACE
    phi_grace    = eto_xavier / W_disponivel,
    IE_obs_grace = evapo / W_disponivel
  )

# Curva teórica contínua de Budyko (1974)
df_curva_mensal <- tibble(phi = seq(0.01, 4.0, by = 0.02)) %>%
  mutate(et_p = sqrt(phi * tanh(1 / phi) * (1 - exp(-phi))))

# Plot no Espaço de Budyko Mensal (com GRACE)
p_budyko_mensal_grace <- ggplot() +
  # Limites físicos usando annotate() em vez de geom_segment()
  annotate("segment", x = 0, y = 0, xend = 1, yend = 1, linetype = "dotted", color = "gray45", linewidth = 0.7) +
  annotate("segment", x = 1, y = 1, xend = 4, yend = 1, linetype = "dotted", color = "gray45", linewidth = 0.7) +
  
  # Curva teórica de Budyko
  geom_line(data = df_curva_mensal, aes(x = phi, y = et_p), color = "#111111", linewidth = 0.9) +
  
  # Pontos mensais observados corrigidos pelo GRACE
  geom_point(
    data = df_budyko_mensal_grace,
    aes(x = phi_grace, y = IE_obs_grace),
    color = "#084081", alpha = 0.45, size = 1.7
  ) +
  
  facet_wrap(~ nome_exibicao, ncol = 3) +
  coord_cartesian(xlim = c(0, 4), ylim = c(0, 1.25)) +
  labs(
    title    = "Curva de Budyko na Escala Mensal Incorporando o GRACE (W = P - ΔS)",
    subtitle = "Eixo X = ETo / (P - ΔS) | Eixo Y = ET Balanço / (P - ΔS)",
    x        = "Índice de Aridez Efetivo [ETo / (P - ΔS)]",
    y        = "Índice Evaporativo Efetivo [ET / (P - ΔS)]"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title       = element_text(face = "bold", size = 13, hjust = 0.5, color = "#084081"),
    plot.subtitle    = element_text(size = 10.5, hjust = 0.5, color = "gray35"),
    axis.title       = element_text(face = "bold", color = "#222222"),
    strip.text       = element_text(face = "bold", size = 11.5),
    strip.background = element_rect(fill = "#f4f4f4", color = NA),
    panel.grid.minor = element_blank()
  )

print(p_budyko_mensal_grace)

ggsave(
  filename = file.path(pasta_saida, "budyko_mensal_com_grace.png"),
  plot     = p_budyko_mensal_grace,
  width    = 13,
  height   = 8,
  dpi      = 300,
  bg       = "white"
)

#%% # grafico evapos resultado
library(dplyr)
library(lubridate)
library(ggplot2)

# Dicionário de cores e rótulos herdado do seu gráfico original
cores_vars <- c(
  "evapo_modis" = "#d95f02", # Laranja Queimado
  "evapo_era5"  = "#084081", # Azul Marinho Profundo
  "evapo_fldas" = "#e7298a", # Magenta Escuro
  "eto_xavier"  = "#009E73", # Verde Teal
  "evapo"       = "#7570B3", # Roxo Sóbrio
  "plu_med"     = "#1f78b4", # Azul Precipitação
  "exult"       = "#33a02c", # Verde Vazão
  "grace"       = "#6a3d9a", # Roxo GRACE
  "tmed_xavier" = "#e31a1c"  # Vermelho Temperatura
)

meses_pt <- c("Jan", "Fev", "Mar", "Abr", "Mai", "Jun", 
              "Jul", "Ago", "Set", "Out", "Nov", "Dez")

plot_boxplot_bacias <- function(df, var_nome, titulo_y) {
  
  # Prepara os dados mensais
  df_plot <- df %>%
    filter(!is.na(.data[[var_nome]])) %>%
    mutate(
      Mes = factor(meses_pt[month(Data_Mes)], levels = meses_pt)
    )
  
  # Calcula posição interna do rótulo da bacia (canto superior esquerdo)
  # Como o eixo X é discreto (1 a 12), x = 0.65 posiciona logo à esquerda de "Jan"
  df_rotulos <- df_plot %>%
    group_by(cod_bacia, nome_exibicao) %>%
    summarise(
      x_pos = 0.65,
      y_pos = max(.data[[var_nome]], na.rm = TRUE) * 1.12,
      .groups = "drop"
    )
  
  # Define a cor com base no dicionário (ou usa cinza escuro como fallback)
  cor_atual <- ifelse(var_nome %in% names(cores_vars), cores_vars[[var_nome]], "#333333")
  
  ggplot(df_plot, aes(x = Mes, y = .data[[var_nome]])) +
    geom_boxplot(
      fill          = cor_atual,
      color         = "#222222",
      alpha         = 0.75,
      linewidth     = 0.4,
      outlier.size  = 1.1,
      outlier.alpha = 0.6
    ) +
    geom_text(
      data     = df_rotulos,
      aes(x = x_pos, y = y_pos, label = nome_exibicao),
      hjust    = 0,
      vjust    = 1,
      fontface = "bold",
      size     = 3.3,
      color    = "#222222",
      inherit.aes = FALSE
    ) +
    facet_wrap(~ cod_bacia, ncol = 1, scales = "free_y") +
    scale_y_continuous(
      name   = titulo_y,
      expand = expansion(mult = c(0.05, 0.18)) # Margem superior extra para o texto não tocar no outlier
    ) +
    labs(x = NULL) +
    theme_minimal(base_size = 11) +
    theme(
      strip.text       = element_blank(),
      strip.background = element_blank(),
      panel.spacing.y  = unit(0.2, "lines"),
      axis.title.y     = element_text(color = "#333333", face = "bold"),
      axis.text        = element_text(color = "gray25"),
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(color = "gray92", linewidth = 0.3)
    )
}

# Exemplos de uso:
p_box_evapo <- plot_boxplot_bacias(df_todas_bacias, "evapo", "Evapotranspiração - Balanço (mm/mês)")

print(p_box_evapo)
ggsave(
  filename = file.path(pasta_saida, "evapo_todas_bacias.png"),
  plot     = p_box_evapo,
  width    = 12,
  height   = 16,
  dpi      = 300,
  bg       = "white"
)

#%% plot anual comparação 

library(dplyr)
library(tidyr)
library(lubridate)
library(ggplot2)

# 1. Produtos globais (sem FLDAS)
cols_produtos <- intersect(
  c("evapo_modis", "evapo_era5", "eto_xavier"),
  names(df_todas_bacias)
)

# 2. Agregação anual (soma dos mm/mês para obter mm/ano)
df_anual <- df_todas_bacias %>%
  mutate(Ano = year(Data_Mes)) %>%
  group_by(cod_bacia, nome_exibicao, Ano) %>%
  summarise(
    n_meses = sum(!is.na(evapo)),
    across(all_of(c("evapo", cols_produtos)), ~ sum(.x, na.rm = TRUE)),
    .groups = "drop"
  ) %>%
  filter(n_meses == 12) # Remove anos incompletos (como 2002)

# 3. Separação para barras (ET Balanço) e linhas (Produtos Globais)
df_barras_anual <- df_anual %>%
  select(cod_bacia, nome_exibicao, Ano, evapo)

df_linhas_anual <- df_anual %>%
  select(cod_bacia, nome_exibicao, Ano, all_of(cols_produtos)) %>%
  pivot_longer(
    cols      = all_of(cols_produtos),
    names_to  = "variavel",
    values_to = "valor"
  ) %>%
  mutate(variavel = factor(variavel, levels = cols_produtos))

# 4. Coordenadas internas fixas no topo esquerdo de cada painel
df_rotulos_anual <- df_anual %>%
  distinct(cod_bacia, nome_exibicao) %>%
  mutate(
    x_pos = min(df_anual$Ano, na.rm = TRUE) - 0.4,
    y_pos = 1460
  )

# 5. Paleta e rótulos (sem FLDAS)
cores_et <- c(
  "evapo_modis" = "#d95f02", # Laranja Queimado (ET MODIS)
  "evapo_era5"  = "#084081", # Azul Marinho Profundo (ET ERA5-Land)
  "eto_xavier"  = "#009E73", # Verde Teal (ETo Xavier)
  "evapo"       = "#7570B3"  # Roxo Sóbrio (ET Balanço)
)

labels_et <- c(
  "evapo_modis" = "ET MODIS",
  "evapo_era5"  = "ET ERA5-Land",
  "eto_xavier"  = "ETo Xavier",
  "evapo"       = "ET Balanço"
)

# 6. Construção do gráfico
p_anual_6_bacias <- ggplot() +
  geom_col(
    data  = df_barras_anual,
    aes(x = Ano, y = evapo, fill = "evapo"),
    alpha = 0.35,
    width = 0.72
  ) +
  geom_line(
    data      = df_linhas_anual,
    aes(x = Ano, y = valor, color = variavel),
    linewidth = 0.85,
    alpha     = 0.95
  ) +
  geom_point(
    data  = df_linhas_anual,
    aes(x = Ano, y = valor, color = variavel),
    size  = 1.6,
    alpha = 0.95
  ) +
  geom_text(
    data     = df_rotulos_anual,
    aes(x = x_pos, y = y_pos, label = nome_exibicao),
    hjust    = 0,
    vjust    = 1,
    fontface = "bold",
    size     = 3.3,
    color    = "#222222"
  ) +
  facet_wrap(~ cod_bacia, ncol = 1) + # Escala fixa entre todas as bacias
  scale_y_continuous(
    name   = "Evapotranspiração Anual (mm/ano)",
    limits = c(0, 1500),
    breaks = seq(0, 1500, by = 500),
    expand = expansion(mult = c(0, 0.04))
  ) +
  scale_x_continuous(
    breaks = seq(min(df_anual$Ano), max(df_anual$Ano), by = 2)
  ) +
  scale_fill_manual(
    values = c("evapo" = cores_et[["evapo"]]),
    labels = c("evapo" = labels_et[["evapo"]])
  ) +
  scale_color_manual(
    values = cores_et[cols_produtos],
    labels = labels_et[cols_produtos],
    breaks = cols_produtos
  ) +
  labs(
    x     = NULL,
    color = NULL,
    fill  = NULL
  ) +
  theme_minimal(base_size = 11) +
  theme(
    legend.position  = "bottom",
    legend.text      = element_text(size = 10.5),
    strip.text       = element_blank(),
    strip.background = element_blank(),
    panel.spacing.y  = unit(0.25, "lines"),
    axis.title.y     = element_text(color = "#333333", face = "bold"),
    axis.text        = element_text(color = "gray25"),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(color = "gray92", linewidth = 0.3)
  )

print(p_anual_6_bacias)

ggsave(
  filename = file.path(pasta_saida, "evapo_todas_bacias_anual.png"),
  plot     = p_anual_6_bacias,
  width    = 12,
  height   = 16,
  dpi      = 300,
  bg       = "white"
)
#%% taylor 
# Define o caminho do arquivo de saída
caminho_taylor <- paste0(pasta_saida, "diagrama_taylor_bacias.png")

# 1. Abre o dispositivo gráfico em alta resolução (300 DPI)
png(
  filename = caminho_taylor,
  width    = 10,        # Largura em polegadas (ideal para 2 painéis lado a lado)
  height   = 5.5,       # Altura em polegadas
  units    = "in",
  res      = 300        # Resolução padrão para dissertações e artigos
)

# 2. Gera o gráfico
TaylorDiagram(
  mydata    = df_taylor,
  obs       = "evapo",
  mod       = "mod",
  group     = "Bacias",
  type      = "Produto",
  normalise = TRUE,
  cols      = c("#1b9e77", "#d95f02", "#7570b3", "#e7298a", "#66a61e", "#e6ab02"),
  pch       = 19,
  cex       = 0.3,
  key       = list(cex = 0.3),
  xlab      = "Desvio Padrão Normalizado",
  ylab      = "Desvio Padrão Normalizado",
  main      = ""
)

# 3. Fecha o dispositivo e grava o arquivo no disco
dev.off()
