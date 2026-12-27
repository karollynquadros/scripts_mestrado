# ==============================================================================
# 0. PACOTES 
# ==============================================================================
library(dplyr)
library(tidyr)
library(lubridate)
library(ggplot2)
library(purrr)
library(zoo)
library(openair)
library(patchwork)
library(ggrepel)
library(knitr)

# ==============================================================================
# 1. DEFINIÇÕES, DIRETÓRIOS E IDENTIDADE VISUAL PADRONIZADA
# ==============================================================================
dir_base    <- "/mnt/externo/mestrado_note/evapotranspiration_basin"
pasta_saida <- file.path(dir_base, "results/comparacao_evapo_global")
dir_plots   <- pasta_saida # Unificado

bacias_info <- list(
  list(cod = "Ivai",         est = "estacao_64693000_conv_flu", nome_exibicao = "Ivaí"),
  list(cod = "Piquiri",      est = "estacao_64890000_conv_flu", nome_exibicao = "Piquiri"),
  list(cod = "Tibagi",       est = "estacao_64506000_conv_flu", nome_exibicao = "Tibagi"),
  list(cod = "Alto_Iguacu",  est = "estacao_26025035_tele_flu", nome_exibicao = "Alto Iguaçu"),
  list(cod = "Medio_Iguacu", est = "estacao_65883051_conv_flu", nome_exibicao = "Médio Iguaçu"),
  list(cod = "Baixo_Iguacu", est = "estacao_25345435_tele_flu", nome_exibicao = "Baixo Iguaçu")
)

ordem_cod   <- sapply(bacias_info, `[[`, "cod")
ordem_nomes <- sapply(bacias_info, `[[`, "nome_exibicao")

# Paleta única para PRODUTOS DE ET
cores_et <- c(
  "evapo_modis" = "#d95f02", # Laranja queimado (MODIS)
  "evapo_era5"  = "#084081", # Azul marinho (ERA5-Land)
  "eto_xavier"  = "#009E73", # Verde teal (Xavier)
  "evapo"       = "#7570B3"  # Roxo sóbrio (ET Balanço)
)

labels_et <- c(
  "evapo_modis" = "ET MODIS",
  "evapo_era5"  = "ET ERA5-Land",
  "eto_xavier"  = "ETo BR-DWGD",
  "evapo"       = "ET Balanço"
)

# Paleta única para BACIAS (Dark2 padronizada em todos os gráficos)
cores_bacias <- c(
  "Alto Iguaçu"  = "#1b9e77",
  "Médio Iguaçu" = "#d95f02",
  "Baixo Iguaçu" = "#7570b3",
  "Ivaí"         = "#e7298a",
  "Piquiri"      = "#66a61e",
  "Tibagi"       = "#e6ab02"
)

# Tema base único para manter consistência visual em toda a dissertação
tema_padrao <- function(base_size = 11) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title       = element_text(face = "bold", size = base_size + 1, color = "#222222", hjust = 0),
      legend.position  = "bottom",
      legend.box       = "horizontal",
      legend.title     = element_text(face = "bold", size = base_size - 1, color = "gray20"),
      legend.text      = element_text(size = base_size - 1, color = "gray20"),
      strip.text       = element_text(face = "bold", size = base_size - 0.5, color = "#222222"),
      strip.background = element_blank(),
      axis.title       = element_text(face = "bold", color = "#222222"),
      axis.text        = element_text(color = "gray25"),
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(color = "gray92", linewidth = 0.35)
    )
}

# ==============================================================================
# 2. FUNÇÕES DE CARREGAMENTO (MENSAL, SAZONAL E ANUAL)
# ==============================================================================
ler_bin_isolado <- function(caminho) {
  env  <- new.env()
  objs <- load(caminho, envir = env)
  dfs  <- Filter(is.data.frame, mget(objs, envir = env))
  if (length(dfs) == 0) stop("Nenhum data.frame encontrado em: ", caminho)
  dfs[[1]]
}

carregar_bacias_et <- function(bacias_info, escala = c("mensal", "sazonal", "anual")) {
  escala <- match.arg(escala)
  col_data <- switch(escala, mensal = "Data_Mes", sazonal = "Data_Estacao", anual = "Data_Ano")
  
  map_dfr(bacias_info, function(info) {
    cod <- info$cod
    
    df_bal <- ler_bin_isolado(file.path(dir_base, "results/produto_evapo", cod, "df_produtos", paste0("df_balanco_", escala, ".bin"))) %>%
      rename(Data_Eixo = all_of(col_data)) %>%
      mutate(
        Data_Eixo = as.Date(Data_Eixo),
        evapo_min = if ("evapo_min" %in% names(.)) evapo_min else evapo - incerteza_evapo,
        evapo_max = if ("evapo_max" %in% names(.)) evapo_max else evapo + incerteza_evapo
      )
    
    df_modis <- read.csv(file.path(dir_base, "data/modis_ET", paste0("ET_MODIS_mensal_", cod, ".csv"))) %>%
      transmute(Data_Mes = as.Date(date), evapo_modis = mean)
    
    df_era5 <- read.csv(file.path(dir_base, "data/ERA5", paste0("ET_ERA5_mensal_", cod, ".csv"))) %>%
      transmute(Data_Mes = as.Date(date), evapo_era5 = mean)
    
    df_xav <- ler_bin_isolado(file.path(dir_base, "results/comparacao_evapo_global/xavier/df_data", paste0("df_xavier_", cod, ".bin"))) %>%
      group_by(Data_Mes = floor_date(as.Date(Data), unit = "month")) %>%
      summarise(eto_xavier = sum(eto, na.rm = TRUE), .groups = "drop")
    
    df_ext <- df_xav %>%
      inner_join(df_modis, by = "Data_Mes") %>%
      inner_join(df_era5,  by = "Data_Mes")
    
    if (escala == "sazonal") {
      df_ext <- df_ext %>%
        mutate(Data_Eixo = floor_date(Data_Mes + months(1), unit = "quarter")) %>%
        group_by(Data_Eixo) %>%
        filter(n() == 3) %>%
        summarise(across(c(evapo_modis, evapo_era5, eto_xavier), ~ sum(.x, na.rm = TRUE)), .groups = "drop")
    } else if (escala == "anual") {
      df_ext <- df_ext %>%
        mutate(Data_Eixo = floor_date(Data_Mes, unit = "year")) %>%
        group_by(Data_Eixo) %>%
        filter(n() == 12) %>%
        summarise(across(c(evapo_modis, evapo_era5, eto_xavier), ~ sum(.x, na.rm = TRUE)), .groups = "drop")
    } else {
      df_ext <- rename(df_ext, Data_Eixo = Data_Mes)
    }
    
    df_bal %>%
      inner_join(df_ext, by = "Data_Eixo") %>%
      mutate(cod_bacia = cod, nome_exibicao = info$nome_exibicao)
  }) %>%
    mutate(
      cod_bacia     = factor(cod_bacia, levels = ordem_cod),
      nome_exibicao = factor(nome_exibicao, levels = ordem_nomes)
    )
}

df_mensal  <- carregar_bacias_et(bacias_info, "mensal")
df_sazonal <- carregar_bacias_et(bacias_info, "sazonal")
df_anual   <- carregar_bacias_et(bacias_info, "anual")

# ==============================================================================
# 3. PAINÉIS TEMPORAIS (MENSAL, SAZONAL E ANUAL)
# ==============================================================================
plotar_painel_et <- function(df_dados, escala = c("mensal", "sazonal", "anual"),
                             col_grupo = NULL, date_breaks = "1 year",
                             ncol_facet = 1, arquivo_saida = NULL, width = 14, height = 11) {
  escala <- match.arg(escala)
  unidade <- switch(escala, mensal = "mm/mês", sazonal = "mm/estação", anual = "mm/ano")
  cols_produtos <- c("evapo_modis", "evapo_era5", "eto_xavier")
  tem_grupo <- !is.null(col_grupo) && (col_grupo %in% names(df_dados))
  
  datas_vec <- as.Date(df_dados$Data_Eixo)
  ano_min   <- year(min(datas_vec, na.rm = TRUE))
  ano_max   <- year(max(datas_vec, na.rm = TRUE))
  anos_seq  <- seq(ano_min, ano_max)
  
  faixas_anos <- data.frame(
    xmin = make_date(anos_seq, 1, 1),
    xmax = make_date(anos_seq + 1L, 1, 1),
    par  = anos_seq %% 2 == 0
  ) %>% filter(par)
  
  cols_keep  <- unique(c("cod_bacia", "nome_exibicao", "Data_Eixo", if (tem_grupo) col_grupo))
  df_balanco <- df_dados %>% select(all_of(cols_keep), evapo, evapo_min, evapo_max) %>% filter(!is.na(evapo))
  df_linhas  <- df_dados %>%
    select(all_of(cols_keep), all_of(cols_produtos)) %>%
    pivot_longer(all_of(cols_produtos), names_to = "variavel", values_to = "valor") %>%
    mutate(variavel = factor(variavel, levels = cols_produtos))
  
  df_rotulos <- df_dados %>%
    group_by(cod_bacia, nome_exibicao) %>%
    summarise(
      x_pos = min(Data_Eixo, na.rm = TRUE) + days(30),
      y_pos = max(c(evapo_max, evapo_modis, evapo_era5, eto_xavier), na.rm = TRUE) * 1.08,
      .groups = "drop"
    )
  
  p <- ggplot() +
    geom_rect(data = faixas_anos, aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf),
              inherit.aes = FALSE, fill = "gray92", alpha = 0.55)
  
  if (escala != "anual") {
    p <- p + geom_hline(yintercept = 0, color = "gray45", linetype = "dashed", linewidth = 0.4)
  }
  
  p <- p +
    geom_ribbon(data = df_balanco, aes(x = Data_Eixo, ymin = evapo_min, ymax = evapo_max, fill = "Incerteza ET Balanço"), alpha = 0.25) +
    geom_line(data = df_linhas, aes(x = Data_Eixo, y = valor, color = variavel), linewidth = 0.65, alpha = 0.9) +
    geom_line(data = df_balanco, aes(x = Data_Eixo, y = evapo, color = "evapo"), linewidth = 0.75)
  
  if (tem_grupo) {
    p <- p +
      geom_point(data = df_balanco, aes(x = Data_Eixo, y = evapo, shape = .data[[col_grupo]], color = "evapo"), size = 2.1, alpha = 0.95) +
      geom_point(data = df_linhas,  aes(x = Data_Eixo, y = valor, shape = .data[[col_grupo]], color = variavel), size = 1.8, alpha = 0.85) +
      scale_shape_manual(name = NULL, values = c(16, 17, 15, 18)) +
      guides(
        shape = guide_legend(override.aes = list(color = "gray25", size = 2.7), order = 2),
        color = guide_legend(order = 1),
        fill  = guide_legend(order = 3)
      )
  } else if (escala == "anual") {
    p <- p +
      geom_point(data = df_balanco, aes(x = Data_Eixo, y = evapo, color = "evapo"), size = 1.9) +
      geom_point(data = df_linhas,  aes(x = Data_Eixo, y = valor, color = variavel), size = 1.6, alpha = 0.85)
  }
  
  p <- p +
    geom_text(data = df_rotulos, aes(x = x_pos, y = y_pos, label = nome_exibicao),
              hjust = 0, vjust = 1, fontface = "bold", size = 3.4, color = "#222222") +
    facet_wrap(~ cod_bacia, ncol = ncol_facet, scales = "free_y") +
    scale_y_continuous(name = paste0("ET (", unidade, ")"), expand = expansion(mult = c(0.05, 0.16))) +
    scale_x_date(
      limits      = range(datas_vec, na.rm = TRUE),
      breaks      = seq(make_date(ano_min, 1, 1), make_date(ano_max + 1L, 1, 1), by = date_breaks),
      date_labels = "%Y",
      expand      = expansion(mult = c(0.015, 0.015))
    ) +
    scale_color_manual(values = cores_et, labels = labels_et, breaks = c(cols_produtos, "evapo")) +
    scale_fill_manual(values = c("Incerteza ET Balanço" = "#7570B3")) +
    labs(x = NULL, color = NULL, fill = NULL, shape = NULL) +
    tema_padrao() +
    theme(
      strip.text         = element_blank(),
      panel.spacing.y    = unit(0.35, "lines"),
      axis.text.x        = element_text(angle = 45, hjust = 1),
      panel.grid.major.x = element_line(color = "gray85", linewidth = 0.3)
    )
  
  if (!is.null(arquivo_saida)) ggsave(arquivo_saida, p, width = width, height = height, dpi = 600, bg = "white")
  p
}

p_mensal  <- plotar_painel_et(df_mensal,  "mensal",  arquivo_saida = file.path(dir_plots, "painel_6_bacias_et_mensal.png"))
p_sazonal <- plotar_painel_et(df_sazonal, "sazonal", col_grupo = "Estacao", arquivo_saida = file.path(dir_plots, "painel_6_bacias_et_sazonal.png"))
p_anual   <- plotar_painel_et(df_anual,   "anual",   arquivo_saida = file.path(dir_plots, "painel_6_bacias_et_anual.png"))

# ==============================================================================
# 4. BOXPLOTS (MENSAL EM 1 COLUNA PARA LEGIBILIDADE + SAZONAL EM 2 COLUNAS)
# ==============================================================================
gerar_boxplot_et <- function(dados, escala = c("mensal", "sazonal"), col_data = "Data_Eixo",
                             col_inc_e = "incerteza_evapo", ncol_facet = 1,
                             pasta_saida = NULL, nome_arquivo = NULL, width = 14, height = 12) {
  escala     <- match.arg(escala)
  unidade    <- if (escala == "mensal") "mm/mês" else "mm/estação"
  rotulo_x   <- if (escala == "mensal") "Mês" else "Estação"
  ordem_vars <- c("evapo_modis", "evapo_era5", "eto_xavier", "evapo")
  n_vars     <- length(ordem_vars)
  
  df_clim <- if (escala == "mensal") {
    dados %>% mutate(grupo_x = month(.data[[col_data]], label = TRUE, abbr = TRUE))
  } else {
    dados %>% mutate(grupo_x = factor(Estacao,
                                      levels = c("Verão (DJF)", "Outono (MAM)", "Inverno (JJA)", "Primavera (SON)"),
                                      labels = c("DJF", "MAM", "JJA", "SON")))
  }
  
  df_long <- df_clim %>%
    select(cod_bacia, nome_exibicao, grupo_x, all_of(ordem_vars)) %>%
    pivot_longer(all_of(ordem_vars), names_to = "variavel", values_to = "valor") %>%
    filter(!is.na(valor)) %>%
    mutate(variavel = factor(variavel, levels = ordem_vars))
  
  largura_dodge <- 0.78
  offset_evapo  <- largura_dodge * ((which(ordem_vars == "evapo") - (n_vars + 1) / 2) / n_vars)
  tem_inc       <- !is.null(col_inc_e) && (col_inc_e %in% names(df_clim))
  
  if (tem_inc) {
    resumo_inc <- df_clim %>%
      filter(!is.na(evapo)) %>%
      group_by(cod_bacia, nome_exibicao, grupo_x) %>%
      summarise(
        mediana_val = median(evapo, na.rm = TRUE),
        mediana_inc = median(.data[[col_inc_e]], na.rm = TRUE),
        .groups     = "drop"
      ) %>%
      mutate(x_pos_inc = as.numeric(grupo_x) + offset_evapo)
  }
  
  df_rotulos <- df_long %>%
    group_by(cod_bacia, nome_exibicao) %>%
    summarise(y_max_val = max(valor, na.rm = TRUE), .groups = "drop") %>%
    left_join(
      if (tem_inc) resumo_inc %>% group_by(cod_bacia) %>% summarise(y_max_inc = max(mediana_val + mediana_inc, na.rm = TRUE), .groups = "drop")
      else tibble(cod_bacia = unique(df_long$cod_bacia), y_max_inc = -Inf),
      by = "cod_bacia"
    ) %>%
    mutate(x_pos = levels(df_clim$grupo_x)[1], y_pos = pmax(y_max_val, y_max_inc, na.rm = TRUE) * 1.12)
  
  p <- ggplot(df_long, aes(x = grupo_x, y = valor, fill = variavel)) +
    geom_boxplot(position = position_dodge(width = largura_dodge), width = 0.65, alpha = 0.65, outlier.size = 0.6, linewidth = 0.35)
  
  if (tem_inc) {
    p <- p + geom_errorbar(data = resumo_inc, aes(x = x_pos_inc, ymin = mediana_val - mediana_inc, ymax = mediana_val + mediana_inc),
                           inherit.aes = FALSE, width = 0.14, linewidth = 0.7, color = "gray15")
    if (min(resumo_inc$mediana_val - resumo_inc$mediana_inc, na.rm = TRUE) <= 0) {
      p <- p + geom_hline(yintercept = 0, linetype = "dashed", color = "gray45", linewidth = 0.4)
    }
  }
  
  p <- p +
    geom_text(data = df_rotulos, aes(x = x_pos, y = y_pos, label = nome_exibicao),
              inherit.aes = FALSE, hjust = 0.15, vjust = 1, fontface = "bold", size = 3.4, color = "#222222") +
    facet_wrap(~ cod_bacia, ncol = ncol_facet, scales = "free_y") +
    scale_fill_manual(values = cores_et, labels = labels_et, breaks = ordem_vars) +
    scale_y_continuous(name = paste0("ET (", unidade, ")"), expand = expansion(mult = c(0.05, 0.16))) +
    labs(x = rotulo_x, fill = NULL) +
    tema_padrao() +
    theme(
      strip.text         = element_blank(),
      panel.spacing.x    = unit(0.8, "lines"),
      panel.spacing.y    = unit(0.45, "lines"),
      axis.text.x        = element_text(face = "bold"),
      panel.grid.major.x = element_blank()
    )
  
  if (!is.null(pasta_saida) && !is.null(nome_arquivo)) {
    ggsave(file.path(pasta_saida, nome_arquivo), p, width = width, height = height, dpi = 300, bg = "white")
  }
  p
}

# Mensal em 1 ÚNICA COLUNA (maior largura e leitura muito mais limpa)
p_box_mensal  <- gerar_boxplot_et(df_mensal,  "mensal",  ncol_facet = 1, pasta_saida = dir_plots, nome_arquivo = "boxplot_mensal_et_6_bacias.png",  width = 13, height = 12)
# Sazonal em 2 colunas (apenas 4 grupos no eixo X)
p_box_sazonal <- gerar_boxplot_et(df_sazonal, "sazonal", ncol_facet = 2, pasta_saida = dir_plots, nome_arquivo = "boxplot_sazonal_et_6_bacias.png", width = 14, height = 9.5)

# ==============================================================================
# 5. DIAGRAMA DE TAYLOR (1x2: MENSAL vs. CLIMATOLOGIA)
# ==============================================================================
df_mensal_long <- df_mensal %>%
  select(Bacia = nome_exibicao, Data_Eixo, obs = evapo, evapo_modis, evapo_era5) %>%
  filter(!is.na(obs)) %>%
  pivot_longer(c(evapo_modis, evapo_era5), names_to = "Produto", values_to = "mod") %>%
  mutate(Produto = recode(Produto, evapo_modis = "MODIS (MOD16A2GF)", evapo_era5 = "ERA5-Land")) %>%
  filter(!is.na(mod))

df_clim_long <- df_mensal %>%
  mutate(Mes = month(Data_Eixo)) %>%
  group_by(Bacia = nome_exibicao, Mes) %>%
  summarise(obs = mean(evapo, na.rm = TRUE), evapo_modis = mean(evapo_modis, na.rm = TRUE), evapo_era5 = mean(evapo_era5, na.rm = TRUE), .groups = "drop") %>%
  pivot_longer(c(evapo_modis, evapo_era5), names_to = "Produto", values_to = "mod") %>%
  mutate(Produto = recode(Produto, evapo_modis = "MODIS (MOD16A2GF)", evapo_era5 = "ERA5-Land")) %>%
  filter(!is.na(mod))

criar_painel_taylor <- function(df_escala, titulo_painel) {
  dados_pontos <- df_escala %>%
    group_by(Bacia, Produto) %>%
    summarise(r = cor(obs, mod, use = "complete.obs"), sd_norm = sd(mod, na.rm = TRUE) / sd(obs, na.rm = TRUE), .groups = "drop") %>%
    mutate(x = sd_norm * r, y = sd_norm * sin(acos(pmin(pmax(r, -1), 1))))
  
  p_base <- TaylorDiagram(mydata = df_escala, obs = "obs", mod = "mod", group = "Produto", normalise = TRUE, plot = FALSE)$plot
  p_base$layers <- Filter(function(layer) !inherits(layer$geom, "GeomPoint"), p_base$layers)
  p_base$layers <- lapply(p_base$layers, function(layer) {
    if (inherits(layer$geom, c("GeomText", "GeomLabel"))) {
      if (!is.null(layer$data) && "label" %in% names(layer$data)) {
        layer$data <- layer$data %>%
          filter(!grepl("Centered|RMS", label, ignore.case = TRUE)) %>%
          mutate(label = gsub("Correlation", "Correlação", label, ignore.case = TRUE))
      }
      if (!is.null(layer$aes_params$label)) {
        if (grepl("Centered|RMS", layer$aes_params$label, ignore.case = TRUE)) return(NULL)
        layer$aes_params$label <- gsub("Correlation", "Correlação", layer$aes_params$label, ignore.case = TRUE)
      }
    }
    layer
  })
  p_base$layers <- Filter(Negate(is.null), p_base$layers)
  
  p_base +
    geom_point(data = dados_pontos, aes(x = x, y = y, color = Bacia, shape = Produto), size = 2.2, alpha = 0.85) +
    scale_color_manual(values = cores_bacias, name = "Bacia:") +
    scale_shape_manual(values = c("MODIS (MOD16A2GF)" = 17, "ERA5-Land" = 15), name = "Produto:") +
    guides(
      color = guide_legend(nrow = 2, byrow = TRUE, override.aes = list(shape = 19, size = 2.4, alpha = 1)),
      shape = guide_legend(nrow = 2, byrow = TRUE, override.aes = list(size = 2.4, alpha = 1))
    ) +
    labs(title = titulo_painel, x = "Desvio Padrão Normalizado", y = "Desvio Padrão Normalizado") +
    theme(
      plot.title       = element_text(face = "bold", size = 10.5, hjust = 0, color = "#222222"),
      plot.margin      = margin(5, 8, 5, 8),
      legend.title     = element_text(face = "bold", size = 9),
      legend.text      = element_text(size = 8.5),
      legend.key.size  = unit(0.4, "cm"),
      legend.spacing.x = unit(0.3, "cm")
    )
}

p_taylor_duplo <- (criar_painel_taylor(df_mensal_long, "(a)") + criar_painel_taylor(df_clim_long, "(b)")) +
  plot_layout(ncol = 2, guides = "collect") &
  theme(legend.position = "bottom", legend.box = "horizontal", legend.box.just = "center", legend.margin = margin(0, 0, 0, 0))

ggsave(file.path(pasta_saida, "diagrama_taylor_mensal_e_climatologia.png"), p_taylor_duplo, width = 10.5, height = 5.4, dpi = 300, bg = "white")

# ==============================================================================
# 6. TABELA DE MÉTRICAS (RMSE, CORRELAÇÃO E PBIAS)
# ==============================================================================
calc_rmse  <- function(sim, obs) { v <- !is.na(sim) & !is.na(obs); sqrt(mean((sim[v] - obs[v])^2)) }
calc_r     <- function(sim, obs) cor(sim, obs, use = "complete.obs", method = "pearson")
calc_pbias <- function(sim, obs) { v <- !is.na(sim) & !is.na(obs); 100 * sum(sim[v] - obs[v]) / sum(obs[v]) }

calcular_tabela_bacia <- function(df, rotulo_bacia) {
  df_clim <- df %>%
    mutate(Mes = month(Data_Eixo)) %>%
    group_by(Mes) %>%
    summarise(bal = mean(evapo, na.rm = TRUE), xav = mean(eto_xavier, na.rm = TRUE),
              mod = mean(evapo_modis, na.rm = TRUE), era = mean(evapo_era5, na.rm = TRUE), .groups = "drop")
  
  bind_rows(
    tibble(
      Bacia = rotulo_bacia, Escala = "Série Mensal Completa",
      Comparacao = c("Balanço vs BR-DWGD", "Balanço vs MODIS", "Balanço vs ERA5"),
      RMSE       = c(calc_rmse(df$eto_xavier, df$evapo),  calc_rmse(df$evapo_modis, df$evapo),  calc_rmse(df$evapo_era5, df$evapo)),
      Correlacao = c(calc_r(df$eto_xavier, df$evapo),     calc_r(df$evapo_modis, df$evapo),     calc_r(df$evapo_era5, df$evapo)),
      PBIAS      = c(calc_pbias(df$eto_xavier, df$evapo), calc_pbias(df$evapo_modis, df$evapo), calc_pbias(df$evapo_era5, df$evapo))
    ),
    tibble(
      Bacia = rotulo_bacia, Escala = "Climatologia Mensal (12 meses)",
      Comparacao = c("Balanço vs BR-DWGD", "Balanço vs MODIS", "Balanço vs ERA5"),
      RMSE       = c(calc_rmse(df_clim$xav, df_clim$bal),  calc_rmse(df_clim$mod, df_clim$bal),  calc_rmse(df_clim$era, df_clim$bal)),
      Correlacao = c(calc_r(df_clim$xav, df_clim$bal),     calc_r(df_clim$mod, df_clim$bal),     calc_r(df_clim$era, df_clim$bal)),
      PBIAS      = c(calc_pbias(df_clim$xav, df_clim$bal), calc_pbias(df_clim$mod, df_clim$bal), calc_pbias(df_clim$era, df_clim$bal))
    )
  )
}

tabela_metricas_final <- bind_rows(
  map_dfr(bacias_info, ~ calcular_tabela_bacia(filter(df_mensal, cod_bacia == .x$cod), .x$nome_exibicao)),
  calcular_tabela_bacia(df_mensal, "Série Geral (Todas as Bacias)")
) %>%
  mutate(RMSE = round(RMSE, 2), Correlacao = round(Correlacao, 3), PBIAS = round(PBIAS, 2))

print(kable(tabela_metricas_final, align = "lllccc"))
write.csv(tabela_metricas_final, file.path(pasta_saida, "tabela_metricas_mensal_e_climatologia.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# ==============================================================================
# 7. CONVERGÊNCIA ΔS ≈ 0 (PADRONIZADO COM cores_bacias)
# ==============================================================================
df_anos_completos <- df_mensal %>%
  mutate(Ano = year(Data_Eixo)) %>%
  group_by(cod_bacia, nome_exibicao, Ano) %>%
  filter(n() == 12) %>%
  summarise(
    P_anual  = sum(plu_med, na.rm = TRUE),
    dS_anual = sum(grace, na.rm = TRUE),
    ET_grace = sum(evapo, na.rm = TRUE),
    .groups  = "drop"
  )

janelas <- 1:min(20, max(count(df_anos_completos, cod_bacia)$n))

df_3_metricas <- map_dfr(janelas, function(k) {
  df_anos_completos %>%
    arrange(cod_bacia, Ano) %>%
    group_by(cod_bacia, nome_exibicao) %>%
    reframe(
      janela_anos  = k,
      dS_abs_k     = abs(rollapply(dS_anual, width = k, FUN = mean, align = "left", partial = FALSE)),
      P_medio_ref  = mean(P_anual, na.rm = TRUE),
      ET_medio_ref = mean(ET_grace, na.rm = TRUE)
    )
}) %>%
  group_by(cod_bacia, nome_exibicao, janela_anos) %>%
  summarise(
    dS_mm  = mean(dS_abs_k, na.rm = TRUE),
    pct_P  = mean((dS_abs_k / P_medio_ref) * 100, na.rm = TRUE),
    pct_ET = mean((dS_abs_k / ET_medio_ref) * 100, na.rm = TRUE),
    .groups = "drop"
  )

plot_ds <- function(y_var, y_lab, x_lab = NULL) {
  ggplot(df_3_metricas, aes(x = janela_anos, y = .data[[y_var]], color = nome_exibicao)) +
    geom_line(linewidth = 0.85) +
    geom_point(size = 1.6) +
    scale_color_manual(values = cores_bacias, name = "Bacia") +
    scale_x_continuous(breaks = seq(1, max(janelas), by = 2)) +
    labs(x = x_lab, y = y_lab) +
    tema_padrao()
}

p_combinado <- (plot_ds("dS_mm", "|ΔS| (mm/ano)") /
                plot_ds("pct_P", "|ΔS| (% de P)") /
                plot_ds("pct_ET", "|ΔS| (% de ET)", "Duração do Período de Balanço (anos)")) +
  plot_layout(guides = "collect") &
  theme(legend.position = "bottom")

ggsave(file.path(dir_plots, "convergencia_dS_3_metricas.png"), p_combinado, width = 10, height = 11, dpi = 600, bg = "white")

# ==============================================================================
# 8. FRAGMENTOS MENSAIS (PARTICIPAÇÃO % NA ET ANUAL)
# ==============================================================================
parametros_mensais_et <- df_mensal %>%
  mutate(Ano = year(Data_Eixo), Mes_num = month(Data_Eixo), Mes_lab = month(Data_Eixo, label = TRUE, abbr = TRUE)) %>%
  group_by(cod_bacia, nome_exibicao, Ano) %>%
  filter(n() == 12) %>%
  mutate(ET_anual_total = sum(evapo, na.rm = TRUE), frac_ET = evapo / ET_anual_total, inc_frac_ET = incerteza_evapo / ET_anual_total) %>%
  ungroup() %>%
  group_by(cod_bacia, nome_exibicao, Mes_num, Mes_lab) %>%
  summarise(f_mes_media = mean(frac_ET, na.rm = TRUE), f_mes_sd = sd(frac_ET, na.rm = TRUE),
            Inc_balanco_pct = mean(inc_frac_ET, na.rm = TRUE) * 100, .groups = "drop") %>%
  group_by(cod_bacia) %>%
  mutate(
    Pct_anual    = (f_mes_media / sum(f_mes_media)) * 100,
    Pct_anual_sd = f_mes_sd * 100,
    rotulo_valor = paste0(formatC(Pct_anual, format = "f", digits = 1, decimal.mark = ","), "%")
  ) %>%
  ungroup()

p_parametros_12 <- ggplot(parametros_mensais_et, aes(x = Mes_lab, y = Pct_anual, group = nome_exibicao)) +
  geom_hline(yintercept = 100 / 12, linetype = "dashed", color = "gray55", linewidth = 0.45) +
  geom_ribbon(aes(ymin = pmax(0, Pct_anual - Inc_balanco_pct), ymax = Pct_anual + Inc_balanco_pct, fill = "Incerteza do Balanço Hídrico"), alpha = 0.20) +
  geom_ribbon(aes(ymin = pmax(0, Pct_anual - Pct_anual_sd), ymax = Pct_anual + Pct_anual_sd, fill = "Variação Natural Interanual (± 1 DP)"), alpha = 0.50) +
  geom_line(color = "#3f007d", linewidth = 0.9) +
  geom_point(color = "#3f007d", size = 2.1) +
  geom_text(aes(y = Pct_anual + Pct_anual_sd, label = rotulo_valor), vjust = -0.45, hjust = 0.5, size = 2.65, fontface = "bold", color = "#222222") +
  facet_wrap(~ nome_exibicao, ncol = 2) +
  scale_fill_manual(name = NULL, values = c("Incerteza do Balanço Hídrico" = "#54278f", "Variação Natural Interanual (± 1 DP)" = "#9e9ac8")) +
  guides(fill = guide_legend(override.aes = list(fill = c("#9c85be", "#dfddec"), alpha = 1, color = c("#6a51a3", "#bcbddc"), linewidth = 0.4))) +
  scale_y_continuous(name = "Participação Mensal na ET Anual (%)", labels = function(x) paste0(formatC(x, format = "f", digits = 0, decimal.mark = ","), "%"), expand = expansion(mult = c(0.06, 0.25))) +
  labs(x = "Mês") +
  tema_padrao() +
  theme(panel.grid.major.x = element_blank(), panel.spacing.x = unit(0.9, "lines"), panel.spacing.y = unit(0.7, "lines"))

ggsave(file.path(dir_plots, "curva_12_parametros_mensais_ET.png"), p_parametros_12, width = 13, height = 9.2, dpi = 600, bg = "white")

parametros_mensais_et %>%
  select(-rotulo_valor) %>%
  mutate(across(where(is.numeric), ~ round(.x, 4))) %>%
  write.table(file.path(dir_plots, "parametros_mensais_ET.txt"), sep = "\t", dec = ".", row.names = FALSE, quote = FALSE)

# ==============================================================================
# 9. CURVA DE BUDYKO CLÁSSICA — JANELAS DE 15 ANOS (ΔS ≈ 0)
# ==============================================================================
janela <- 15
df_budyko_15a <- df_mensal %>%
  mutate(Ano = year(Data_Eixo)) %>%
  filter(!is.na(evapo), !is.na(plu_med), !is.na(eto_xavier)) %>%
  group_by(cod_bacia, nome_exibicao, Ano) %>%
  filter(n() == 12) %>%
  summarise(P_anual = sum(plu_med), ET_anual = sum(evapo), ETo_anual = sum(eto_xavier), .groups = "drop") %>%
  arrange(cod_bacia, Ano) %>%
  group_by(cod_bacia, nome_exibicao) %>%
  filter(n() >= janela) %>%
  reframe(
    ano_fim = rollapply(Ano, width = janela, FUN = max, align = "left", partial = FALSE),
    P_med   = rollapply(P_anual, width = janela, FUN = mean, align = "left", partial = FALSE),
    ET_med  = rollapply(ET_anual, width = janela, FUN = mean, align = "left", partial = FALSE),
    ETo_med = rollapply(ETo_anual, width = janela, FUN = mean, align = "left", partial = FALSE)
  ) %>%
  mutate(phi = ETo_med / P_med, IE_obs = ET_med / P_med)

df_curva_budyko  <- tibble(phi = seq(0.01, 4.0, by = 0.02)) %>% mutate(et_p = sqrt(phi * tanh(1 / phi) * (1 - exp(-phi))))
df_labels_bacias <- df_budyko_15a %>% group_by(nome_exibicao) %>% summarise(phi_med = mean(phi), IE_obs_med = mean(IE_obs), .groups = "drop")

p_budyko_final <- ggplot() +
  annotate("segment", x = 0, y = 0, xend = 1, yend = 1, linetype = "dotted", color = "gray45", linewidth = 0.7) +
  annotate("segment", x = 1, y = 1, xend = 1.5, yend = 1, linetype = "dotted", color = "gray45", linewidth = 0.7) +
  geom_line(data = df_curva_budyko, aes(x = phi, y = et_p), color = "#111111", linewidth = 0.9) +
  geom_path(data = df_budyko_15a, aes(x = phi, y = IE_obs, group = nome_exibicao), color = "gray45", linewidth = 0.5, alpha = 0.7) +
  geom_point(data = df_budyko_15a, aes(x = phi, y = IE_obs, color = ano_fim), size = 3, alpha = 0.95) +
  geom_text_repel(data = df_labels_bacias, aes(x = phi_med, y = IE_obs_med, label = nome_exibicao),
                  size = 4.2, fontface = "bold", color = "#222222", box.padding = 0.5,
                  point.padding = 0.4, min.segment.length = 0.1, segment.color = "gray50", segment.size = 0.4) +
  coord_cartesian(xlim = c(0, 1.5), ylim = c(0, 1.15)) +
  scale_color_viridis_c(
    name   = "Ano final (janela 15 anos)",
    option = "plasma",
    # Escolhe de 2 em 2 anos (ou ajuste o 'by' para 3 se ainda ficar apertado)
    breaks = seq(min(df_budyko_15a$ano_fim), max(df_budyko_15a$ano_fim), by = 2),
    guide  = guide_colorbar(
      barwidth       = unit(9, "cm"),   # Aumenta o comprimento da barra de cores
      barheight      = unit(0.35, "cm"),
      title.position = "top",           # Título em cima da barra (dá mais espaço lateral)
      title.hjust    = 0.5,             # Centraliza o título
      label.theme    = element_text(size = 8.5) # Diminui o tamanho da fonte dos anos
    )  )+
  labs(x = "Índice de Aridez (ETo / P)", y = "Índice Evaporativo (ET / P)") +
  tema_padrao(base_size = 12)

ggsave(file.path(pasta_saida, "budyko_classico_15a_gradiente_labels.png"), p_budyko_final, width = 10, height = 7, dpi = 300, bg = "white")

# ==============================================================================
# 10. DISPERSÃO 1:1 (6 PAINÉIS — SIMPLIFICADO E PADRONIZADO)
# ==============================================================================
df_esc_mensal <- df_mensal %>%
  select(nome_exibicao, evapo, evapo_era5, evapo_modis) %>%
  filter(!is.na(evapo), !is.na(evapo_era5), !is.na(evapo_modis)) %>%
  mutate(Escala = "Mensal (mm/mês)")

df_esc_sazonal <- df_mensal %>%
  mutate(
    Mes = month(Data_Eixo),
    Ano = year(Data_Eixo),
    Estacao = case_when(Mes %in% c(12, 1, 2) ~ "DJF", Mes %in% c(3, 4, 5) ~ "MAM",
                        Mes %in% c(6, 7, 8) ~ "JJA", Mes %in% c(9, 10, 11) ~ "SON"),
    Ano_Sazonal = if_else(Mes == 12, Ano + 1L, Ano)
  ) %>%
  filter(!is.na(evapo), !is.na(evapo_era5), !is.na(evapo_modis)) %>%
  group_by(nome_exibicao, Ano_Sazonal, Estacao) %>%
  filter(n() == 3) %>%
  summarise(across(c(evapo, evapo_era5, evapo_modis), ~ sum(.x, na.rm = TRUE)), .groups = "drop") %>%
  mutate(Escala = "Sazonal (mm/estação)")

df_esc_anual <- df_mensal %>%
  mutate(Ano = year(Data_Eixo)) %>%
  filter(!is.na(evapo), !is.na(evapo_era5), !is.na(evapo_modis)) %>%
  group_by(nome_exibicao, Ano) %>%
  filter(n() == 12) %>%
  summarise(across(c(evapo, evapo_era5, evapo_modis), ~ sum(.x, na.rm = TRUE)), .groups = "drop") %>%
  mutate(Escala = "Anual (mm/ano)")

df_6plots <- bind_rows(
  select(df_esc_mensal,  Escala, nome_exibicao, evapo, evapo_era5, evapo_modis),
  select(df_esc_sazonal, Escala, nome_exibicao, evapo, evapo_era5, evapo_modis),
  select(df_esc_anual,   Escala, nome_exibicao, evapo, evapo_era5, evapo_modis)
) %>%
  pivot_longer(c(evapo_era5, evapo_modis), names_to = "Produto", values_to = "Valor_Y") %>%
  mutate(
    Produto = recode(Produto, evapo_era5 = "ET ERA5-Land", evapo_modis = "ET MODIS"),
    Escala  = factor(Escala, levels = c("Mensal (mm/mês)", "Sazonal (mm/estação)", "Anual (mm/ano)")),
    Painel  = paste0(Escala, " — ", Produto),
    Painel  = factor(Painel, levels = unique(Painel[order(Escala, Produto)]))
  )

df_stats_6 <- df_6plots %>%
  group_by(Painel) %>%
  summarise(
    n     = n(),
    r     = cor(evapo, Valor_Y, method = "pearson"),
    r2    = r^2,
    lbl   = paste0("r = ", formatC(r, format = "f", digits = 2, decimal.mark = ","),
                   "\nR² = ", formatC(r2, format = "f", digits = 2, decimal.mark = ","),
                   "\nn = ", n),
    x_pos = min(evapo, na.rm = TRUE),
    y_pos = max(Valor_Y, na.rm = TRUE),
    .groups = "drop"
  )

p_6plots <- ggplot(df_6plots, aes(x = evapo, y = Valor_Y)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "gray45", linewidth = 0.55) +
  geom_point(aes(color = nome_exibicao), alpha = 0.55, size = 1.6) +
  geom_smooth(method = "lm", se = TRUE, color = "#222222", fill = "gray70", alpha = 0.2, linewidth = 0.7) +
  geom_text(data = df_stats_6, aes(x = x_pos, y = y_pos, label = lbl),
            hjust = 0, vjust = 1, size = 3.1, fontface = "bold", color = "#222222") +
  facet_wrap(~ Painel, ncol = 2, scales = "free") +
  scale_color_manual(values = cores_bacias, name = "Bacia") +
  guides(color = guide_legend(override.aes = list(alpha = 1, size = 2.8))) +
  labs(x = "ET Balanço Hídrico (mm)", y = "ET dos Modelos (mm)") +
  tema_padrao() +
  theme(
    strip.text      = element_text(face = "bold", size = 10, color = "#222222", margin = margin(b = 4)),
    panel.spacing.x = unit(1.0, "lines"),
    panel.spacing.y = unit(0.9, "lines")
  )

print(p_6plots)
ggsave(file.path(dir_plots, "correlacao_6plots_mensal_sazonal_estacoes_anual.png"), p_6plots, width = 10.5, height = 11.5, dpi = 300, bg = "white")
