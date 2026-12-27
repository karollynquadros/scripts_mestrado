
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


#%% --------------------- Importar arquivos espaciais

load("/mnt/externo/mestrado_note/evapotranspiration_basin/results/precipitacao_vazao/consistencia_e_interpolacao_plu/df_chuva_espacializada_v4.bin")
load("/mnt/externo/mestrado_note/evapotranspiration_basin/results/precipitacao_vazao/consistencia_e_interpolacao_plu/sf_grid_interpolado.bin")
inventario <- readRDS("/mnt/externo/mestrado_note/evapotranspiration_basin/results/precipitacao_vazao/consistencia_e_interpolacao_plu/inventario_final.rds")
load("/mnt/externo/mestrado_note/evapotranspiration_basin/results/precipitacao_vazao/consistencia_e_interpolacao_plu/df_plu_final.bin")

#%% definindo a bacia
#commandArgs(trailingOnly = TRUE)
#é a estação flu exutoria

#args <- 
#args <- list("Ivai", "estacao_64693000_conv_flu")
#args <- list("Piquiri", "estacao_64890000_conv_flu")
#args <- list("Tibagi", "estacao_64506000_conv_flu")
#args <- list("Medio_Iguacu", "estacao_65883051_conv_flu" )
#args <- list("Baixo_Iguacu", "estacao_25345435_tele_flu") 
#cod_bacia<-args[[1]]

# Exemplo para define_grace.R, define_plu.R e calcula_evapo.R:
if (!exists("modo_orquestrado")) {
  args_cli <- commandArgs(trailingOnly = TRUE)
  if (length(args_cli) >= 2) {
    args <- list(args_cli[1], args_cli[2])
  } else {
    args <- list("Piquiri", "estacao_64830000_conv_flu")
  }
}

cod_bacia <- args[[1]]
#%% --------------------- Ajeitando df_plu
bacia <- st_read(paste0("/mnt/externo/mestrado_note/evapotranspiration_basin/results/produto_evapo/", cod_bacia,"/whitebox_output/",args[2],"/delimitada.shp"))
bacia<- st_make_valid(bacia)
pontos_na_bacia <- sf_grid_interpolado %>%  st_filter(bacia, .predicate = st_intersects)
pasta_saida <- file.path(paste0("/mnt/externo/mestrado_note/evapotranspiration_basin/results/produto_evapo/", cod_bacia))


df_plu_bacia <- df_grid_interpolado[, c("Data", pontos_na_bacia$grid_id)]

#%% Calculando a media da bacia
media_bacia_plu <- data.frame(Data    = df_plu_bacia$Data, plu_med = apply(df_plu_bacia[, -1], 1, mean, na.rm = TRUE))
df_plu_bacia<- media_bacia_plu
#%% salvando
dir_dados <- file.path(pasta_saida, "df_data")
if (!dir.exists(dir_dados)) dir.create(dir_dados, recursive = TRUE)

# Salva o arquivo no destino
save(df_plu_bacia, file = paste0(dir_dados,"/df_plu_bacia.bin"))

#%% plot junto 
objs_necessarios <- c(
  "bacia",
  "sf_grid_interpolado",
  "pontos_na_bacia",
  "grid_poligonos_utm",
  "intersecao_grade"
)

if (all(sapply(objs_necessarios, exists))) {
  gerar_mapa_grades_plu_grace(
    bacia               = bacia,
    sf_grid_interpolado = sf_grid_interpolado,
    pontos_na_bacia     = pontos_na_bacia,
    grid_poligonos_utm  = grid_poligonos_utm,
    intersecao_grade    = intersecao_grade,
    cod_bacia           = cod_bacia,
    pasta_saida         = pasta_saida
  )
}


#%% --------------------- Cálculo da Incerteza Mensal via Propagação Diária (Alternativa A)
# 1. Converte o inventário em objeto espacial e reprojeta para o CRS da bacia
inventario_sf <- inventario %>%
  filter(Codigo %in% names(df_plu_final)) %>%
  distinct(Codigo, .keep_all = TRUE) %>%
  st_as_sf(coords = c("Longitude", "Latitude"), crs = 4326) %>%
  st_transform(st_crs(bacia))

# 2. Filtra apenas as estações estritamente dentro do contorno da bacia (sem buffer)
sf_use_s2(FALSE)
estacoes_na_bacia <- inventario_sf %>% st_filter(bacia, .predicate = st_intersects)
sf_use_s2(TRUE)

codigos_bacia <- estacoes_na_bacia$Codigo

# 3. Calcula o erro padrão espacial em CADA DIA (incerteza_dia = desvio_dia / sqrt(n_estacoes))
df_incerteza_diaria <- df_plu_final %>%
  select(Data, all_of(codigos_bacia)) %>%
  pivot_longer(
    cols      = -Data,
    names_to  = "Codigo",
    values_to = "chuva_dia"
  ) %>%
  filter(!is.na(chuva_dia)) %>%
  # Se a mesma estação física tiver conv e tele no mesmo dia, tira a média entre elas para não duplicar a contagem
  mutate(Cod_Base = sub("_.*", "", Codigo)) %>%
  group_by(Data, Cod_Base) %>%
  summarise(chuva_dia = mean(chuva_dia), .groups = "drop") %>%
  # Calcula dispersão espacial entre as estações ativas naquele dia
  group_by(Data) %>%
  summarise(
    n_estacoes    = n(),
    desvio_dia    = sd(chuva_dia),
    # Erro padrão diário (se houver apenas 1 estação ativa no dia, assume 15% da chuva registrada)
    incerteza_dia = ifelse(n_estacoes > 1, desvio_dia / sqrt(n_estacoes), 0.15 * mean(chuva_dia)),
    .groups       = "drop"
  )

# 4. Propaga a incerteza diária para o acumulado mensal por soma em quadratura
df_incerteza_plu_mensal <- df_incerteza_diaria %>%
  mutate(AnoMes = floor_date(as.Date(Data), "month")) %>%
  group_by(AnoMes) %>%
  summarise(
    n_estacoes_dia = mean(n_estacoes), # Média de estações ativas por dia no mês (informativo)
    incerteza_plu  = sqrt(sum(incerteza_dia^2, na.rm = TRUE)),
    .groups        = "drop"
  )

# 5. Junta com o acumulado mensal da chuva espacializada
df_plu_mensal_bacia <- df_plu_bacia %>%
  mutate(AnoMes = floor_date(as.Date(Data), "month")) %>%
  group_by(AnoMes) %>%
  summarise(plu_mensal = sum(plu_med, na.rm = TRUE), .groups = "drop") %>%
  left_join(df_incerteza_plu_mensal, by = "AnoMes")

#%% salvando
save(df_plu_mensal_bacia, file = file.path(dir_dados, "df_plu_mensal_bacia.bin"))