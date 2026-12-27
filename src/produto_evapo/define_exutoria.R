#commandArgs(trailingOnly = TRUE)

#args <- list("Alto_Iguacu", c("Alto_Iguacu", "Medio_Iguacu")) 
#args <- list("Ivai", "Ivai")
#args <- list("Piquiri", "Piquiri")
#args <- list("Tibagi", "Tibagi")
#args <- list("Medio_Iguacu", c("Alto_Iguacu","Medio_Iguacu", "Baixo_Iguacu")) 
#args <- list("Baixo_Iguacu", c("Alto_Iguacu","Medio_Iguacu", "Baixo_Iguacu"))
#args <- list("Iguacu", c("Alto_Iguacu", "Medio_Iguacu", "Baixo_Iguacu"))
#args<-  list("Itarare", "Itarare")
#args<-  list("Cinzas"df_codigos_flu_estacao , "Cinzas")

# Lê os argumentos passados pelo terminal (via Rscript)
args_cli <- commandArgs(trailingOnly = TRUE)

if (length(args_cli) >= 2) {
  # Converte "Alto_Iguacu,Medio_Iguacu" em c("Alto_Iguacu", "Medio_Iguacu")
  sub_bacias <- trimws(unlist(strsplit(args_cli[2], ",")))
  args <- list(args_cli[1], sub_bacias)
} else {
  # Padrão caso você rode direto no RStudio sem terminal
  args <- list("Medio_Iguacu", c("Alto_Iguacu","Medio_Iguacu", "Baixo_Iguacu")) }

cod_bacia <- args[[1]]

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


#%% --------------------- Importar arquivos para definir e consistir a exutoria da bacia

load("/mnt/externo/mestrado_note/evapotranspiration_basin/data/precipitacao_vazao/inventario.bin")
load("/mnt/externo/mestrado_note/evapotranspiration_basin/data/precipitacao_vazao/df_flu.bin")
UFs<- st_read("/mnt/externo/mestrado_note/mestrado_2026/shapes/BR_UF_2022/BR_UF_2022.shp")

### verificar na fonte do dado
names(df_flu) <- make.unique(names(df_flu))

inventario_sf <- st_as_sf(inventario,coords = c("Longitude", "Latitude"),crs = 4326)
# corrigir coordenada #Piquiri
idx <- which(inventario_sf$Codigo == "64830000_conv_flu")
# Lembrete: X = Longitude (-53.7458), Y = Latitude (-24.1871)
inventario_sf$geometry[idx] <- st_sfc(st_point(c(-53.7458, -24.1871)), crs = st_crs(inventario_sf))

# corrigir coordenada #Tibagi
idx <- which(inventario_sf$Codigo == "64506000_conv_flu")
# Lembrete: X = Longitude (-50.9950), 
inventario_sf$geometry[idx] <- st_sfc(st_point(c(-50.9950, st_coordinates(inventario_sf$geometry[idx])[, "Y"])), crs = st_crs(inventario_sf))


# Estações que serão a exutoria da bacia:
bacias <- st_read("/mnt/externo/mestrado_note/evapotranspiration_basin/data/shapes/bacias_parana/bacias_agregadas/bacias_agregadas.shp") %>% st_transform(4326)
r <- rast("/mnt/externo/mestrado_note/evapotranspiration_basin/data/shapes/mesclado.tiff")



#%% --------------------- Ajeitando df_flu
bacia <- bacias[bacias$bacia_nome %in% args[[2]], ]
df_codigos_flu <- st_transform(inventario_sf[inventario_sf$Tipo_Estacao == "Fluviométrica", ], st_crs(bacia))

#%% --------------------- REPROCESSAR pra cada bacia separando as estações flu na bacia  #pontos_na_bacia
#define a bacia

pasta_saida <- file.path(paste0("/mnt/externo/mestrado_note/evapotranspiration_basin/results/produto_evapo/", cod_bacia))
if (!dir.exists(pasta_saida)) {dir.create(pasta_saida, recursive = TRUE);  message("Pasta criada: ", pasta_saida)}
#bacia_buffer <- st_buffer(bacia, dist = 1000) # 5 km se projetado, ou 0.05 se WGS84
#r_recorte <- crop(r, vect(bacia_buffer))

r_recorte <- mask(crop(r, vect(bacia)), vect(bacia))

#Atribui cota ao pontos_na_bacia 
pontos_na_bacia <- df_codigos_flu %>%  st_join(bacia, join = st_within) %>% filter(!is.na(bacia_nome))
pontos_na_bacia$Cota <- (terra::extract(r_recorte, vect(pontos_na_bacia)))[[2]]

#Atribuir disponibilidade ao pontos_na_bacia 
df_flu_bacia <- df_flu[, c("Data", pontos_na_bacia$Codigo)]
df_flu_long <- df_flu_bacia %>%  pivot_longer(-Data, names_to = "estacao", values_to = "valor") %>% mutate(tem_dado = !is.na(valor))
disp_estacoes <- df_flu_long %>%  group_by(estacao) %>%  summarise(n_dias = sum(tem_dado, na.rm = TRUE)) %>% ungroup()
pontos_na_bacia <- pontos_na_bacia %>%  left_join(disp_estacoes, by = c("Codigo" = "estacao"))


#%% --------------------- REPROCESSAR escolher a estação exutoria po disponibilidade e cota
df_codigos_flu_estacao<- pontos_na_bacia %>%
  filter(!is.na(Cota), !is.na(n_dias)) %>%
   arrange(Cota, desc(n_dias)) 
#%% --------------------- REPROCESSAR para cada bacia 
if (cod_bacia == "Alto_Iguacu") {

# Estações que serão a exutoria da bacia:
df_estacao_35 <- df_codigos_flu_estacao %>% slice(35)
df_estacao_41 <- df_codigos_flu_estacao %>% slice(41)

estacao_escolhida <- df_estacao_35$Codigo

serie_alvo<- df_flu[,c("Data",df_estacao_35$Codigo ,df_estacao_41$Codigo) ]
serie_alvo <- serie_alvo %>%   mutate(`26025035_tele_flu` = coalesce(`26025035_tele_flu`, `65220001_conv_flu`), `65220001_conv_flu` = NULL)

###Como tem NA faremos o preenchimento com as afluentes
# --- Vertente 1 ---
{
  est_51 <- (df_codigos_flu_estacao %>% slice(51))$Codigo
df_51 <- df_flu[, c("Data", est_51)]

est_75 <- (df_codigos_flu_estacao %>% slice(75))$Codigo
df_75 <- df_flu[, c("Data", est_75)]

est_bacia1 <- est_75
df_bacia1 <- full_join(df_75, df_51, by = "Data")
val_b1 <- rowMeans(df_bacia1[, c(est_75, est_51)], na.rm = TRUE)
val_b1[is.nan(val_b1)] <- NA_real_

df_bacia1 <- data.frame(Data = df_bacia1$Data, check.names = FALSE)
df_bacia1[[est_bacia1]] <- val_b1
}
# --- Vertente 2 ---
{
est_50 <- (df_codigos_flu_estacao %>% slice(50))$Codigo

est_bacia2 <- est_50
val_b2 <- df_flu[[est_50]]
val_b2 <- if_else(val_b2 < 0, NA_real_, val_b2)

df_bacia2 <- data.frame(Data = df_flu$Data, check.names = FALSE)
df_bacia2[[est_bacia2]] <- val_b2
}
# --- Vertente 3 ---
{
est_42 <- (df_codigos_flu_estacao %>% slice(42))$Codigo
df_42 <- df_flu[, c("Data", est_42)]

est_46 <- (df_codigos_flu_estacao %>% slice(46))$Codigo
df_46 <- df_flu[, c("Data", est_46)]

est_bacia3 <- est_42
df_bacia3 <- full_join(df_42, df_46, by = "Data")
val_b3 <- rowMeans(df_bacia3[, c(est_42, est_46)], na.rm = TRUE)
val_b3[is.nan(val_b3)] <- NA_real_

df_bacia3 <- data.frame(Data = df_bacia3$Data, check.names = FALSE)
df_bacia3[[est_bacia3]] <- val_b3
}
# 4. Definição das estações de interesse
estacao_exutoria  <- estacao_escolhida
estacoes_vertente <- c(est_bacia1, est_bacia2, est_bacia3)  

# 5. Montar as séries auxiliares/vertentes (nomes das colunas iguais aos códigos de df_areas)
series_aux <- df_bacia1 %>%
  left_join(df_bacia2, by = "Data") %>%
  left_join(df_bacia3, by = "Data")

necessario_consistir <- TRUE
} 

if (cod_bacia == "Ivai") { ## vai até dia 2024-04-30

# Estações que serão a exutoria da bacia:
df_estacao_2 <- df_codigos_flu_estacao %>% slice(2)
estacao_escolhida <- df_estacao_2$Codigo
serie_alvo<- df_flu[, c('Data',df_estacao_2$Codigo)]

necessario_consistir <- FALSE
estacao_exutoria  <- estacao_escolhida
estacoes_vertente <- NULL 
series_aux <- NULL}

if (cod_bacia == "Piquiri") { 

# Estações que serão a exutoria da bacia:
df_estacao_1 <- df_codigos_flu_estacao %>% slice(1)
estacao_escolhida <- df_estacao_1$Codigo
serie_alvo<- df_flu[, c('Data',df_estacao_1$Codigo)]

necessario_consistir <- FALSE
estacao_exutoria  <- estacao_escolhida
estacoes_vertente <- NULL 
series_aux <- NULL
}

if (cod_bacia == "Tibagi") { 

df_estacao_4 <- df_codigos_flu_estacao %>% slice(4)
estacao_escolhida <- df_estacao_4$Codigo
serie_alvo<- df_flu[, c('Data',estacao_escolhida)]

necessario_consistir <- FALSE
estacao_exutoria  <- estacao_escolhida
estacoes_vertente <- NULL 
series_aux <- NULL
}

if (cod_bacia == "Medio_Iguacu") { 
#complementares
df_estacao_77 <- df_codigos_flu_estacao %>% slice(77)
serie_alvo_77<- df_flu[, c('Data',df_estacao_77$Codigo)]
estacao_escolhida<- df_estacao_77$Codigo

df_estacao_78 <- df_codigos_flu_estacao %>% slice(78)
cod_78  <- df_estacao_78$Codigo
serie_alvo_78<- df_flu[, c('Data',df_estacao_78$Codigo)]

serie_alvo <- tibble(Data = df_flu$Data,"65883051_tele_flu" = coalesce(df_flu[[cod_78]], df_flu[[estacao_escolhida]]))

###Como tem NA faremos o preenchimento com as afluentes
# --- Vertente 1 ---
{
est_51 <- (df_codigos_flu_estacao %>% slice(51))$Codigo
df_51 <- df_flu[, c("Data", est_51)]

est_52 <- (df_codigos_flu_estacao %>% slice(52))$Codigo
df_52 <- df_flu[, c("Data", est_52)]

est_bacia1 <- est_51
df_bacia1 <- full_join(df_51, df_52, by = "Data")
val_b1 <- rowMeans(df_bacia1[, c(est_51, est_52)], na.rm = TRUE)
val_b1[is.nan(val_b1)] <- NA_real_

df_bacia1 <- data.frame(Data = df_bacia1$Data, check.names = FALSE)
df_bacia1[[est_bacia1]] <- val_b1
}

# 4. Definição das estações de interesse
estacao_exutoria  <- estacao_escolhida
estacoes_vertente <- est_bacia1  

# 5. Montar as séries auxiliares/vertentes (nomes das colunas iguais aos códigos de df_areas)
series_aux <- df_bacia1

necessario_consistir <- TRUE
} 

if (cod_bacia == "Baixo_Iguacu") {

# Estações que serão a exutoria da bacia:
df_estacao_10 <- df_codigos_flu_estacao %>% slice(10)
estacao_escolhida <- df_estacao_10$Codigo
serie_alvo<- df_flu[, c('Data',df_estacao_10$Codigo)]

###Como tem NA faremos o preenchimento com as afluentes
# --- Vertente 1 ---
{
est_14 <- (df_codigos_flu_estacao %>% slice(14))$Codigo
df_14 <- df_flu[, c("Data", est_14)]

est_15 <- (df_codigos_flu_estacao %>% slice(15))$Codigo
df_15 <- df_flu[, c("Data", est_15)]

est_bacia1 <- est_14
df_bacia1 <- full_join(df_14, df_15, by = "Data")
val_b1 <- rowMeans(df_bacia1[, c(est_14, est_15)], na.rm = TRUE)
val_b1[is.nan(val_b1)] <- NA_real_

df_bacia1 <- data.frame(Data = df_bacia1$Data, check.names = FALSE)
df_bacia1[[est_bacia1]] <- val_b1
}

# 4. Definição das estações de interesse
estacao_exutoria  <- estacao_escolhida
estacoes_vertente <-est_bacia1  

# 5. Montar as séries auxiliares/vertentes (nomes das colunas iguais aos códigos de df_areas)
series_aux <- df_bacia1

necessario_consistir <- TRUE
serie_alvo %>%
  filter(!is.na(`25345435_tele_flu`), `25345435_tele_flu` == 0) %>%
  mutate(dia_semana = weekdays(Data)) %>%
  count(dia_semana, sort = TRUE)
# 1. Resumo geral (mínimo, quartis, média, máximo e NAs)
summary(serie_alvo)

# 2. Os 20 menores valores com o dia da semana
serie_alvo %>%
  filter(!is.na(`25345435_tele_flu`)) %>%
  arrange(`25345435_tele_flu`) %>%
  head(20) %>%
  mutate(dia_semana = weekdays(Data))
}

if (cod_bacia == "Cinza") { 

# Estações que serão a exutoria da bacia:
df_estacao_9 <- df_codigos_flu_estacao %>% slice(5)
estacao_escolhida <- df_estacao_9$Codigo
serie_alvo<- df_flu[, c('Data',df_estacao_9$Codigo)]

necessario_consistir <- FALSE
estacao_exutoria  <- estacao_escolhida
estacoes_vertente <- NULL 
series_aux <- NULL
}

{ #plots teste
#para teste:
library(ggplot2)
library(dplyr)

# Pega o nome da coluna de vazão automaticamente
col_vazao <- setdiff(names(serie_alvo), "Data")[1]

ggplot(serie_alvo, aes(x = Data)) +
  # Linha da série observada
  geom_line(aes(y = .data[[col_vazao]]), color = "#2c3e50", na.rm = TRUE) +
  # Linhas verticais vermelhas marcando cada dia com NA
  geom_linerange(
    data = serie_alvo %>% filter(is.na(.data[[col_vazao]])),
    aes(ymin = 0, ymax = max(serie_alvo[[col_vazao]], na.rm = TRUE)),
    color = "red", alpha = 0.5, linewidth = 0.5
  ) +
  labs(
    title = paste("Série Temporal com Destaque de Falhas (NAs):", col_vazao),
    subtitle = paste("Total de falhas:", sum(is.na(serie_alvo[[col_vazao]])), "dias"),
    x = "Ano",
    y = expression(Vazão~(m^3/s))
  ) +
  scale_x_date(date_labels = "%Y", date_breaks = "2 years") +
  theme_minimal(base_size = 12)
}

# 1. Corrige a coordenada diretamente em df_codigos_flu_estacao (usando st_geometry)
idx <- which(df_codigos_flu_estacao$Codigo == "65883051_conv_flu")
if (length(idx) > 0) {
  st_geometry(df_codigos_flu_estacao)[idx] <- st_sfc(
    st_point(c(-52.6067, -25.6198)),
    crs = st_crs(df_codigos_flu_estacao)
  )
}
# 1. Corrige a coordenada diretamente em df_codigos_flu_estacao (usando st_geometry)
idx <- which(df_codigos_flu_estacao$Codigo == "65883051_tele_flu")
if (length(idx) > 0) {
  st_geometry(df_codigos_flu_estacao)[idx] <- st_sfc(
    st_point(c(-52.6067, -25.6198)),
    crs = st_crs(df_codigos_flu_estacao)
  )
}

# %% --------------------------------  Volta generico
# 1. Definir a pasta do Whitebox dentro da pasta de saída da bacia atual
{
  dir_wbt <- file.path(pasta_saida, "whitebox_output")
  if (!dir.exists(dir_wbt)) dir.create(dir_wbt, recursive = TRUE)

  # 2. Recorte e salvamento do MDE dentro da pasta da bacia
  f_dem_recorte <- file.path(dir_wbt, "dem_recorte.tif")
  writeRaster(r_recorte, f_dem_recorte, overwrite = TRUE)
}

bacia_atual <- if (exists("cod_bacia")) cod_bacia else args[[1]]
bacia_norm  <- tolower(bacia_atual)
eh_iguacu   <- bacia_norm %in% c("iguacu", "alto_iguacu")
f_hidro_ref <- file.path(dir_wbt, "hidrografia_bacia_iguacu.shp")

# 3. Base hidrológica regional dentro da pasta da bacia
preparar_base_hidro(
  r_mde        = f_dem_recorte, 
  dir_base     = dir_wbt, 
  threshold    = 5000,
  shp_rios_ref = if (eh_iguacu && file.exists(f_hidro_ref)) f_hidro_ref else NULL
)

# 4. Definição das estações de interesse
todas_estacoes <- c(estacao_exutoria, estacoes_vertente)

# 5. Delimitação inicial e cálculo de área
df_areas <- obter_areas_lote(
  codigos     = todas_estacoes,
  df_estacoes = df_codigos_flu_estacao, 
  dir_base    = dir_wbt,
  cod_bacia   = bacia_atual,
  bacia_ref   = if (eh_iguacu && exists("bacia")) bacia else NULL
)

# 5B. CORREÇÃO GEOMÉTRICA PARA BACIAS COMPOSTAS (MEDIO_IGUACU E BAIXO_IGUACU)

dir_raiz_evapo <- dirname(pasta_saida) # .../results/produto_evapo

# Caminhos das bacias a montante já delimitadas
f_shp_alto  <- file.path(dir_raiz_evapo, "Alto_Iguacu",  "whitebox_output", "estacao_26025035_tele_flu", "delimitada.shp")
f_shp_medio <- file.path(dir_raiz_evapo, "Medio_Iguacu", "whitebox_output", "estacao_65883051_conv_flu", "delimitada.shp")

if (bacia_norm %in% c("medio_iguacu", "baixo_iguacu")) {
  message("[Geometria Incremental] Recortando área de montante para: ", bacia_atual)
  
  f_shp_atual <- file.path(dir_wbt, paste0("estacao_", estacao_exutoria), "delimitada.shp")
  shp_atual   <- st_read(f_shp_atual, quiet = TRUE) %>% st_make_valid()
  
  if (bacia_norm == "medio_iguacu") {
    if (!file.exists(f_shp_alto)) stop("Shape do Alto_Iguacu não encontrado em: ", f_shp_alto)
    shp_montante <- st_read(f_shp_alto, quiet = TRUE) %>%
      st_transform(st_crs(shp_atual)) %>%
      st_make_valid() %>%
      st_union()
    
  } else if (bacia_norm == "baixo_iguacu") {
    if (!file.exists(f_shp_alto) || !file.exists(f_shp_medio)) {
      stop("Shapes do Alto_Iguacu ou Medio_Iguacu não encontrados para recortar o Baixo_Iguacu!")
    }
    shp_alto <- st_read(f_shp_alto, quiet = TRUE) %>%
      st_transform(st_crs(shp_atual)) %>%
      st_make_valid()
    shp_medio <- st_read(f_shp_medio, quiet = TRUE) %>%
      st_transform(st_crs(shp_atual)) %>%
      st_make_valid()
    
    # Une Alto + Médio para remover tudo a montante sem deixar artefatos de borda
    shp_montante <- st_union(st_union(shp_alto), st_union(shp_medio)) %>% st_make_valid()
  }
  
  # Subtração espacial (buffer de 0.0001° / ~10m evita lascas geométricas na fronteira)
  shp_incremental <- suppressWarnings(st_difference(st_union(shp_atual), st_buffer(shp_montante, 0.0001))) %>%
    st_make_valid() %>%
    st_as_sf()

  #shp_incremental <- suppressWarnings(
  #st_difference(st_union(shp_atual), st_buffer(shp_montante, 0.0001))) %>%
  #st_make_valid() %>%
  #st_cast("POLYGON") %>%
  #st_as_sf()

  # Mantém apenas o polígono principal (descarta lascas soltas na fronteira)
  #shp_incremental <- shp_incremental %>%
  #mutate(area_tmp = as.numeric(st_area(.))) %>%
  #slice_max(area_tmp, n = 1) %>%
  #select(-area_tmp)

  # Sobrescreve o delimitada.shp da exutória com a bacia incremental já corrigida
  st_write(shp_incremental, f_shp_atual, delete_layer = TRUE, quiet = TRUE)
  
  # Atualiza a área da exutória em df_areas para refletir apenas a área incremental
  area_inc_geom_km2 <- as.numeric(sum(st_area(shp_incremental))) / 1e6
  df_areas$area_km2[df_areas$Codigo == as.character(estacao_exutoria)] <- area_inc_geom_km2
  
  message(sprintf("[Geometria Incremental] Nova área incremental da exutória: %.2f km²", area_inc_geom_km2))
}


# 6. CONSISTÊNCIA E PREENCHIMENTO DE FALHAS (EM m³/s)

if (necessario_consistir) {
  message("[Consistência] Executando preenchimento de falhas por vazão específica...")
  dados_finais <- preencher_falhas_regressao_generica(
    df_alvo       = serie_alvo,
    df_auxiliares = series_aux,
    df_areas      = df_areas,
    cod_alvo      = estacao_exutoria
  )
} else {
  message("[Consistência] Bacia sem necessidade de consistência. Mantendo série original.")
  
  col_val <- setdiff(names(serie_alvo), "Data")[1]
  val_original <- serie_alvo[[col_val]]
  
  dados_finais <- data.frame(
    Data       = serie_alvo$Data,
    original   = val_original,
    preenchido = val_original,
    completo   = val_original
  )
}


# 7. SALVAMENTO DO DADO BRUTO (m³/s) E CONVERSÃO INCREMENTAL PARA LÂMINA (mm/dia)

area_exut_km2 <- df_areas$area_km2[df_areas$Codigo == as.character(estacao_exutoria)]
if (length(area_exut_km2) == 0 || is.na(area_exut_km2)) {
  stop("Área da exutória ", estacao_exutoria, " não encontrada em df_areas!")
}

dir_dados <- file.path(pasta_saida, "df_data")
if (!dir.exists(dir_dados)) dir.create(dir_dados, recursive = TRUE)

# 7.1 Salva SEMPRE a vazão bruta TOTAL na exutória atual (em m³/s)
# (Necessário para que a próxima bacia a jusante possa subtrair a vazão inteira de montante)
df_flu_bruto <- dados_finais %>%
  transmute(
    Data      = Data,
    vazao_m3s = completo,
    area_km2  = area_exut_km2
  )

save(df_flu_bruto, file = file.path(dir_dados, "df_flu_bruto.bin"))

# 7.2 Subtração da vazão de montante (se composta) + conversão para lâmina (mm/dia)
# ATENÇÃO: para medio_iguacu e baixo_iguacu, area_exut_km2 JÁ é a área incremental,
# pois o recorte geométrico foi feito na seção 5B!
fator_mm_dia <- (86400 / (area_exut_km2 * 1e6)) * 1000

if (bacia_norm %in% c("medio_iguacu", "baixo_iguacu")) {
  
  bacia_montante_nome <- if (bacia_norm == "medio_iguacu") "Alto_Iguacu" else "Medio_Iguacu"
  f_bruto_montante    <- file.path(dir_raiz_evapo, bacia_montante_nome, "df_data", "df_flu_bruto.bin")
  
  if (!file.exists(f_bruto_montante)) {
    stop("Arquivo df_flu_bruto.bin de montante não encontrado em: ", f_bruto_montante)
  }
  
  message("[Vazão Incremental] Subtraindo vazão bruta de ", bacia_montante_nome,
          " e dividindo pela área incremental (", round(area_exut_km2, 2), " km²)...")
  
  env_mon <- new.env()
  load(f_bruto_montante, envir = env_mon)
  df_montante <- env_mon$df_flu_bruto
  
  # Junta série bruta de jusante e montante antes da subtração
  dados_juntos <- left_join(
    dados_finais,
    df_montante %>% select(Data, vazao_mon = vazao_m3s),
    by = "Data"
  )
  
  # Calcula a incerteza mensal propagada da subtração: 0.10 * sqrt(Q_jus^2 + Q_mon^2)
  df_incerteza_flu_mensal <- dados_juntos %>%
    filter(!is.na(completo), !is.na(vazao_mon)) %>%
    mutate(Data_Mes = floor_date(as.Date(Data), "month")) %>%
    group_by(Data_Mes) %>%
    summarise(
      Q_jus_mm      = sum(completo * fator_mm_dia),
      Q_mon_mm      = sum(vazao_mon * fator_mm_dia),
      incerteza_flu = 0.10 * sqrt(Q_jus_mm^2 + Q_mon_mm^2),
      .groups       = "drop"
    ) %>%
    select(Data_Mes, incerteza_flu)
  
  # Atualiza dados_finais com as séries incrementais (m³/s e mm/dia)
  dados_finais <- dados_juntos %>%
    mutate(
      original      = original - vazao_mon,
      preenchido    = preenchido - vazao_mon,
      completo      = completo - vazao_mon,
      original_mm   = original * fator_mm_dia,
      preenchido_mm = preenchido * fator_mm_dia,
      completo_mm   = completo * fator_mm_dia
    ) %>%
    select(-vazao_mon)
  
} else {
  # Bacias simples (Alto_Iguacu, Ivai, Piquiri, Tibagi, Iguacu total)
  dados_finais <- dados_finais %>%
    mutate(
      original_mm   = original * fator_mm_dia,
      preenchido_mm = preenchido * fator_mm_dia,
      completo_mm   = completo * fator_mm_dia
    )

  # Incerteza mensal direta: 0.10 * Q_mensal
  df_incerteza_flu_mensal <- dados_finais %>%
    filter(!is.na(completo_mm)) %>%
    mutate(Data_Mes = floor_date(as.Date(Data), "month")) %>%
    group_by(Data_Mes) %>%
    summarise(
      incerteza_flu = 0.10 * sum(completo_mm),
      .groups       = "drop"
    )
}

df_flu_bacia <- dados_finais %>%
  select(Data, exut = completo_mm)

# Salva a série diária de vazão e a série mensal de incerteza da vazão
save(df_flu_bacia, file = file.path(dir_dados, "df_flu_bacia.bin"))
save(df_incerteza_flu_mensal, file = file.path(dir_dados, "df_incerteza_flu_mensal.bin"))


## preenchido é com vazão especifica e completo é com a regressao linear simples POR CIMA de tudo
#%% --------------------- Executa a geração dos 2 mapas, o gráfico temporal e a exportação CSV

dados_mm <- gerar_produtos_hidro_e_plots(
  nome_bacia             = cod_bacia,
  estacao_exutoria       = estacao_exutoria,
  todas_estacoes         = todas_estacoes,
  dados_finais           = dados_finais,
  df_areas               = df_areas,
  df_codigos_flu_estacao = df_codigos_flu_estacao,
  pontos_na_bacia        = pontos_na_bacia,
  bacia_limite           = bacia,
  dir_wbt                = dir_wbt,
  pasta_saida            = pasta_saida,
  bacias_shape           = bacias,
  ufs_shape              = UFs
)

