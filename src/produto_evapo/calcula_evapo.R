
#%% --------------------- subir as bibliotecas 

library(sf)
library(ggplot2)
library(cowplot)
library(purrr)
library(tidyr)
library(terra)
library(forcats)
library(ncdf4)
library(parallel)
library(patchwork)
library(whitebox)
library(lubridate)
library(dplyr)
library(zoo)

source("funcoes_balanco.R")


# %% # definindo a bacia

#args <- list("Ivai", "estacao_64693000_conv_flu")
#args <- list("Piquiri", "estacao_64890000_conv_flu")
#args <- list("Tibagi", "estacao_64506000_conv_flu")
#args <- list("Iguacu", "estacao_25345435_tele_flu") 
#args <- list("Alto_Iguacu","estacao_26025035_tele_flu" ) 
#args <- list("Baixo_Iguacu", "estacao_25345435_tele_flu") 
#args <- list("Medio_Iguacu", "estacao_65883051_conv_flu" )
#cod_bacia <- args[[1]]
if (!exists("modo_orquestrado")) {
  args_cli <- commandArgs(trailingOnly = TRUE)
  if (length(args_cli) >= 2) {
    args <- list(args_cli[1], args_cli[2])
  } else {
    args <- list("Alto_Iguacu","estacao_26025035_tele_flu" ) 
  }
}

cod_bacia <- args[[1]]
diretorio_bacia <- file.path("/mnt/externo/mestrado_note/evapotranspiration_basin/results/produto_evapo",cod_bacia,"df_data")
arquivos_bin <- list.files(path = diretorio_bacia,pattern = "\\.bin$",full.names = TRUE)
lapply(arquivos_bin, load, envir = .GlobalEnv)
pasta_saida <- file.path(paste0("/mnt/externo/mestrado_note/evapotranspiration_basin/results/produto_evapo/", cod_bacia))


#%%  ################################## definir grace diario

df_grace_diario <- df_grace_bacia %>%
  # 1. Converter para Date para garantir operações de data e fuso horário corretas
  mutate(Data = as.Date(data)) %>% 
  
  # 2. Ordenar por Data para garantir a ordem cronológica do lead()
  arrange(Data) %>% 
  mutate(
    proxima_data = lead(Data),
    proxima_twsa = lead(grace)
  ) %>% 
  
  # 3. Remover a última linha (terá NA pois não há próximo registro para fechar o intervalo)
  filter(!is.na(proxima_data)) %>% 
  
  # 4. Criar as sequências diárias e calcular a taxa diária
  mutate(
    # Gera a sequência de dias do intervalo: [Data_atual, proxima_Data - 1]
    dias = map2(Data, proxima_data - 1, ~ seq(.x, .y, by = "1 day")),
    
    # Quantidade de dias no intervalo
    n_dias = map_int(dias, length),
    
    # Divide a variação de TWSA (mm) igualmente pelos dias do intervalo
    grace = (proxima_twsa - grace) / n_dias
  ) %>%
  
  # 5. Expandir o data frame para formato diário e renomear
  select(dias, grace) %>%
  unnest(cols = c(dias)) %>%
  rename(Data = dias)

#%% #%% --------------------- Cálculo da Incerteza Mensal de Delta S (incerteza_dS)

df_grace_inc_bacia <- df_grace_inc_bacia %>%
  arrange(data) %>%
  mutate(id_obs = row_number())

# Espelha exatamente o intervalo [Data_atual, proxima_Data - 1] do seu df_grace_diario
df_grace_inc_diario <- df_grace_inc_bacia %>%
  mutate(
    proxima_data = lead(data),
    id_obs_prox  = lead(id_obs)
  ) %>%
  filter(!is.na(proxima_data)) %>%
  mutate(
    dias      = map2(data, proxima_data - 1, ~ seq(.x, .y, by = "1 day")),
    n_dias    = map_int(dias, length),
    peso_k    = -1 / n_dias,
    peso_prox =  1 / n_dias
  ) %>%
  select(dias, id_obs, id_obs_prox, peso_k, peso_prox) %>%
  unnest(cols = c(dias)) %>%
  rename(Data = dias)

# Agrupa os pesos líquidos de cada aquisição k dentro de cada mês civil
pesos_por_mes <- bind_rows(
  df_grace_inc_diario %>%
    mutate(AnoMes = floor_date(Data, "month")) %>%
    select(AnoMes, id_obs = id_obs, peso = peso_k),
  df_grace_inc_diario %>%
    mutate(AnoMes = floor_date(Data, "month")) %>%
    select(AnoMes, id_obs = id_obs_prox, peso = peso_prox)
) %>%
  group_by(AnoMes, id_obs) %>%
  summarise(coef_total = sum(peso), .groups = "drop")

# Calcula incerteza_dS (mm/mês) pronta para juntar com incerteza_plu e incerteza_flu
df_incerteza_grace_mensal <- pesos_por_mes %>%
  left_join(df_grace_inc_bacia %>% select(id_obs, incerteza_S), by = "id_obs") %>%
  group_by(AnoMes) %>%
  summarise(
    incerteza_dS = sqrt(sum((coef_total * incerteza_S)^2, na.rm = TRUE)),
    .groups      = "drop"
  )
#%%   ################################## df_balanco_diario

# 1. Unir os três data frames pelas datas em comum
df_balanco_diario <- df_flu_bacia %>%
  inner_join(df_plu_bacia, by = "Data") %>%
  inner_join(df_grace_diario, by = "Data") %>%
  mutate(evapo = plu_med - exut - grace)

# Remove todos os dias em que a vazão é NA 
df_balanco_diario <- df_balanco_diario %>%
  filter(!is.na(exut))

#%% plot grafico diario hietograma  
g_diario_pq <- gerar_grafico_chuva_vazao_diario(
  dados        = df_balanco_diario,
  pasta_saida  = pasta_saida,
  nome_arquivo = "chuva_vazao_diario.png"
)

#%%  ################################## PRODUTO MENSAL (df_balanco_mensal)

df_balanco_mensal <- df_balanco_diario %>%
  mutate(Data_Mes = floor_date(Data, unit = "month")) %>%
  group_by(Data_Mes) %>%
  summarise(
    dias_validos = n(),
    plu_med      = sum(plu_med, na.rm = TRUE),
    exut        = sum(exut, na.rm = TRUE),
    grace        = sum(grace, na.rm = TRUE),
    .groups      = "drop"
  ) %>%
  filter(dias_validos == days_in_month(Data_Mes)) %>%
  mutate(evapo = plu_med - exut - grace) %>%
  left_join(df_plu_mensal_bacia %>% select(Data_Mes = AnoMes, incerteza_plu), by = "Data_Mes") %>%
  left_join(df_incerteza_flu_mensal, by = "Data_Mes") %>%
  left_join(df_incerteza_grace_mensal %>% select(Data_Mes = AnoMes, incerteza_dS), by = "Data_Mes") %>%
  mutate(
    incerteza_evapo = sqrt(incerteza_plu^2 + incerteza_flu^2 + incerteza_dS^2),
    evapo_min       = evapo - incerteza_evapo,
    evapo_max       = evapo + incerteza_evapo
  ) %>%
  select(-dias_validos)

g_mensal <- gerar_grafico_balanco(
  dados        = df_balanco_mensal,
  col_data     = "Data_Mes",
  col_ds       = "grace",
  escala       = "mensal",
  pasta_saida  = pasta_saida,
  nome_arquivo = "balanco_mensal_sem_correcao.png"
)

#%%  ################################## PRODUTO MENSAL Correção dos negativos

#df_balanco_mensal <- corrigir_evapo_negativa(df_balanco_mensal, col_evapo = "evapo")

#g_mensal_corrigido <- gerar_grafico_balanco(
#  dados = df_balanco_mensal, col_data = "Data_Mes", col_ds = "grace",
#  escala = "mensal", pasta_saida = pasta_saida, nome_arquivo = "balanco_mensal.png")


#%% ################################## PRODUTO boxplot climatologia mensal
  
# 1. Preparar os dados para climatologia
df_climatologia <- df_balanco_mensal %>%
    mutate( mes = month(Data_Mes, label = TRUE, abbr = TRUE))
  
g_clima <- gerar_boxplot_climatologia(
  dados = df_balanco_mensal, col_data = "Data_Mes", col_ds = "grace",
  pasta_saida = pasta_saida, nome_arquivo = "climatologia_mensal_boxplots.png"
)

#%%  ################################## PRODUTO ANUAL --- #df_balanco_anual
df_balanco_anual <- df_balanco_mensal %>%
  mutate(Data_Ano = floor_date(Data_Mes, unit = "year")) %>%
  group_by(Data_Ano) %>%
  # Mantém apenas anos completos (12 meses civis válidos)
  filter(n() == 12) %>%
  summarise(
    plu_med         = sum(plu_med, na.rm = TRUE),
    exut           = sum(exut, na.rm = TRUE),
    grace           = sum(grace, na.rm = TRUE),
    evapo           = sum(evapo, na.rm = TRUE),
    # Propagação em quadratura dos erros mensais para o ano
    incerteza_plu   = sqrt(sum(incerteza_plu^2, na.rm = TRUE)),
    incerteza_flu   = sqrt(sum(incerteza_flu^2, na.rm = TRUE)),
    incerteza_dS    = sqrt(sum(incerteza_dS^2, na.rm = TRUE)),
    incerteza_evapo = sqrt(incerteza_plu^2 + incerteza_flu^2 + incerteza_dS^2),
    .groups         = "drop"
  )

# 2. Série Temporal Anual
g_anual <- gerar_grafico_balanco(
  dados = df_balanco_anual, col_data = "Data_Ano", col_ds = "grace",
  escala = "anual", pasta_saida = pasta_saida, nome_arquivo = "balanco_anual.png"
)
#%% ################################## PRODUTO SAZONAL (df_balanco_sazonal)
df_balanco_sazonal <- df_balanco_mensal %>%
  mutate(
    mes = month(Data_Mes),
    Estacao = case_when(
      mes %in% c(12, 1, 2)  ~ "Verão (DJF)",
      mes %in% c(3, 4, 5)   ~ "Outono (MAM)",
      mes %in% c(6, 7, 8)   ~ "Inverno (JJA)",
      mes %in% c(9, 10, 11) ~ "Primavera (SON)"
    ),
    Estacao     = factor(Estacao, levels = c("Verão (DJF)", "Outono (MAM)", "Inverno (JJA)", "Primavera (SON)")),
    Ano_Sazonal = if_else(mes == 12, year(Data_Mes) + 1L, year(Data_Mes)),
    Data_Estacao = case_when(
      mes %in% c(12, 1, 2)  ~ make_date(Ano_Sazonal, 1, 1),
      mes %in% c(3, 4, 5)   ~ make_date(Ano_Sazonal, 4, 1),
      mes %in% c(6, 7, 8)   ~ make_date(Ano_Sazonal, 7, 1),
      mes %in% c(9, 10, 11) ~ make_date(Ano_Sazonal, 10, 1)
    )
  ) %>%
  group_by(Ano_Sazonal, Estacao, Data_Estacao) %>%
  filter(n() == 3) %>%
  summarise(
    plu_med         = sum(plu_med),
    exut           = sum(exut),
    grace           = sum(grace),
    evapo           = sum(evapo),
    incerteza_plu   = sqrt(sum(incerteza_plu^2)),
    incerteza_flu   = sqrt(sum(incerteza_flu^2)),
    incerteza_dS    = sqrt(sum(incerteza_dS^2)),
    incerteza_evapo = sqrt(incerteza_plu^2 + incerteza_flu^2 + incerteza_dS^2),
    .groups         = "drop"
  ) %>%
  arrange(Data_Estacao)

g_sazonal <- gerar_grafico_balanco(
  dados         = df_balanco_sazonal,
  col_data      = "Data_Estacao",
  col_ds        = "grace",
  col_grupo     = "Estacao",
  escala        = "intervalo",
  rotulo_eixo_x = "Ano / Estação",
  pasta_saida   = pasta_saida,
  nome_arquivo  = "balanco_sazonal.png"
)
#%% ################################## PRODUTO boxplot climatologia sazonal

# 1. Climatologia Sazonal (Boxplot)
g_clima_sazonal <- gerar_boxplot_climatologia_sazonal(
  dados        = df_balanco_sazonal,
  col_estacao  = "Estacao",
  col_ds       = "grace",
  pasta_saida  = pasta_saida,
  nome_arquivo = "climatologia_sazonal_boxplots.png"
)

#%%  ################################# PRODUTO Media intervalo grace #grace_interv

  # 1. Calcula a variação REAL (grace_dif) e a quantidade de meses no intervalo original
  df_grace_interv <- df_grace_bacia %>%
    arrange(data) %>%
    mutate(
      data_prox = lead(data),
      grace_prox = lead(grace),
      dias_totais = as.numeric(data_prox - data),
      # Número de parcelas de ~30 dias
      n_intervalos = pmax(1, round(dias_totais / 30)),
      # A variação total dividida igualmente pelo número de meses
      grace_dif = (grace_prox - grace) / n_intervalos
    ) %>%
    filter(!is.na(data_prox)) %>%
    # Duplica as linhas para os meses intermediários
    uncount(n_intervalos, .id = "id_parcela", .remove = FALSE) %>%
    mutate(
      # Recalcula as datas de início (t1) e fim (t2) de cada parcela de 30 dias
      t1 = data + days(round((dias_totais / n_intervalos) * (id_parcela - 1))),
      t2 = data + days(round((dias_totais / n_intervalos) * id_parcela)),
      dias = as.numeric(t2 - t1)
    )
  
  # 2. Agora calcula o balanço de chuva (plu) e vazão (flu) para cada novo intervalo t1 -> t2
  df_grace_interv <- df_grace_interv %>%
    rowwise() %>%
    mutate(
      plu_sum = if (all(is.na(df_plu_bacia$plu_med[df_plu_bacia$Data >= t1 & df_plu_bacia$Data < t2]))) NA_real_ 
      else sum(df_plu_bacia$plu_med[df_plu_bacia$Data >= t1 & df_plu_bacia$Data < t2], na.rm = TRUE),
      
      flu_sum = if (all(is.na(df_flu_bacia$exut[df_flu_bacia$Data >= t1 & df_flu_bacia$Data < t2]))) NA_real_ 
      else sum(df_flu_bacia$exut[df_flu_bacia$Data >= t1 & df_flu_bacia$Data < t2], na.rm = TRUE),
      
      evapo_sum = plu_sum - flu_sum - grace_dif
    ) %>%
    ungroup() %>%
    select(t1, t2, dias, grace_dif, plu_sum, flu_sum, evapo_sum)
  
  

# 2. Para os intervalos do GRACE (coluna "evapo_sum")
df_grace_interv <- corrigir_evapo_negativa(df_grace_interv, col_evapo = "evapo_sum")

# AJEITAR DATAS 
  data_min <- min(df_grace_interv$t1[!is.na(df_grace_interv$evapo_sum)])
  data_max <- max(df_grace_interv$t1[!is.na(df_grace_interv$evapo_sum)])
  
  # 2. Filtra o dataframe para manter todo o intervalo de anos entre elas
  df_grace_interv<- df_grace_interv %>%
    filter(t1 >= data_min & t1 <= data_max)  


#grafico_interv <- gerar_grafico_balanco( dados         = df_grace_interv,col_data      = "t1",col_p         = "plu_sum",  col_q         = "flu_sum",  col_ds        = "grace_dif",  col_e         = "evapo_sum",  escala        = "intervalo",  rotulo_eixo_x = "Data de Início do Intervalo (t1)",  pasta_saida   = pasta_saida,  nome_arquivo  = "balanco_hidrico_grace_intervalos.png")


#%%  ################################## Ajeitando pra salvar
dir_dados <- file.path(pasta_saida, "df_produtos")
if (!dir.exists(dir_dados)) dir.create(dir_dados, recursive = TRUE)

# Salva o arquivo no destino
save(df_balanco_mensal, file = file.path(dir_dados, "df_balanco_mensal.bin"))
save(df_balanco_anual, file = file.path(dir_dados, "df_balanco_anual.bin"))
#save(df_grace_interv, file = file.path(dir_dados, "df_grace_interv.bin"))
save(df_balanco_sazonal, file = file.path(dir_dados, "df_balanco_sazonal.bin"))

#%% #### 




