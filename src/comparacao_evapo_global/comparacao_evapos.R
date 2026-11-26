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

#%% # 4. PARTE 2: TABELA DE MÉTRICAS (RMSE E CORRELAÇÃO DE PEARSON)
calc_rmse <- function(sim, obs) {
  validos <- !is.na(sim) & !is.na(obs)
  sqrt(mean((sim[validos] - obs[validos])^2))
}

calc_r <- function(sim, obs) {
  cor(sim, obs, use = "complete.obs", method = "pearson")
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
    Correlacao = round(Correlacao, 3)
  )

print(kable(tabela_metricas_final, align = "lllcc"))

write.csv(
  tabela_metricas_final,
  file = file.path(pasta_saida, "tabela_metricas_mensal_e_climatologia.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)
#%% # 5. PARTE 3: GRÁFICOS DAS MÉTRICAS (SÉRIE COMPLETA vs. CLIMATOLOGIA)

# Ordem das bacias no eixo Y (de cima para baixo, terminando na Série Geral)
ordem_bacias_plot <- c(
  sapply(bacias_info, function(x) x$nome_exibicao),
  "Série Geral (Todas as Bacias)"
)

# Preparar dados em formato longo para plotar RMSE e Correlação lado a lado
df_plot_metricas <- tabela_metricas_final %>%
  mutate(
    Bacia = factor(Bacia, levels = rev(ordem_bacias_plot)), # rev() coloca Alto Iguaçu no topo
    Comparacao = factor(
      Comparacao,
      levels = c("Balanço vs MODIS", "Balanço vs ERA5", "Balanço vs Xavier")
    )
  ) %>%
  pivot_longer(
    cols = c(RMSE, Correlacao),
    names_to = "Metrica",
    values_to = "Valor"
  ) %>%
  mutate(
    Metrica = factor(
      Metrica,
      levels = c("RMSE", "Correlacao"),
      labels = c("RMSE (mm/mês)", "Correlação de Pearson (r)")
    )
  )

# Mesma paleta de cores das séries temporais para manter consistência visual
cores_comparacao <- c(
  "Balanço vs MODIS"  = "#d95f02", # Laranja Queimado
  "Balanço vs ERA5"   = "#084081", # Azul Marinho
  "Balanço vs Xavier" = "#009E73"  # Verde Teal
)

# Função geradora do gráfico para cada escala
plotar_metricas <- function(escala_alvo, titulo_grafico) {
  df_sub <- df_plot_metricas %>%
    filter(Escala == escala_alvo)
  
  ggplot(df_sub, aes(x = Valor, y = Bacia, fill = Comparacao)) +
    geom_col(
      position = position_dodge(width = 0.78),
      width = 0.7,
      alpha = 0.92
    ) +
    # Rótulos numéricos na ponta de cada barra
    geom_text(
      aes(
        label = ifelse(grepl("RMSE", Metrica), sprintf("%.1f", Valor), sprintf("%.2f", Valor)),
        hjust = ifelse(Valor < 0, 1.15, -0.15) # Ajusta lado se houver correlação negativa
      ),
      position = position_dodge(width = 0.78),
      size = 3.1,
      fontface = "bold",
      color = "#222222"
    ) +
    facet_wrap(~ Metrica, scales = "free_x") +
    scale_fill_manual(values = cores_comparacao) +
    scale_x_continuous(expand = expansion(mult = c(0.05, 0.18))) +
    labs(
      title = titulo_grafico,
      x = NULL,
      y = NULL,
      fill = NULL
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title       = element_text(face = "bold", size = 13, color = "#222222", hjust = 0.5),
      legend.position  = "bottom",
      legend.text      = element_text(size = 10.5),
      strip.text       = element_text(face = "bold", size = 11.5, color = "#333333"),
      strip.background = element_rect(fill = "#f4f4f4", color = NA),
      axis.text.y      = element_text(face = "bold", color = "#222222", size = 10.5),
      panel.grid.minor = element_blank(),
      panel.grid.major.y = element_blank(),
      panel.spacing.x  = unit(1.5, "lines")
    )
}

# --- GRÁFICO 1: Série Mensal Completa ---
p_metricas_serie <- plotar_metricas(
  escala_alvo    = "Série Mensal Completa",
  titulo_grafico = "Desempenho Estatístico — Série Mensal Completa"
)

print(p_metricas_serie)

ggsave(
  filename = file.path(pasta_saida, "grafico_metricas_serie_completa.png"),
  plot     = p_metricas_serie,
  width    = 12,
  height   = 6.5,
  dpi      = 300,
  bg       = "white"
)

# --- GRÁFICO 2: Climatologia Mensal (12 meses) ---
p_metricas_clim <- plotar_metricas(
  escala_alvo    = "Climatologia Mensal (12 meses)",
  titulo_grafico = "Desempenho Estatístico — Climatologia Mensal (Ciclo Médio)"
)

print(p_metricas_clim)

ggsave(
  filename = file.path(pasta_saida, "grafico_metricas_climatologia.png"),
  plot     = p_metricas_clim,
  width    = 12,
  height   = 6.5,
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
