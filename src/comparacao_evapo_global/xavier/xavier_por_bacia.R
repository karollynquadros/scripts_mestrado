library(sf)
library(terra)
library(dplyr)
library(lubridate)

# 1. Carrega os rasters NetCDF com terra::rast()
r_eto  <- rast("/mnt/externo/mestrado_note/evapotranspiration_basin/data/xavier/ETo_20010101_20251231_BR-DWGD_UFES_UTEXAS_v_3.2.4.nc")
r_tmax <- rast("/mnt/externo/mestrado_note/evapotranspiration_basin/data/xavier/Tmax_20010101_20251231_BR-DWGD_UFES_UTEXAS_v_3.2.4.nc")
r_tmin <- rast("/mnt/externo/mestrado_note/evapotranspiration_basin/data/xavier/Tmin_20010101_20251231_BR-DWGD_UFES_UTEXAS_v_3.2.4.nc")

# 2. Definição da bacia atual
#args <- list("Alto_Iguacu",  "shape")
#args <- list("Ivai",         "estacao_64693000_conv_flu")
#args <- list("Piquiri",      "estacao_64830000_conv_flu")
#args <- list("Tibagi",       "estacao_64506000_conv_flu")
#args <- list("Medio_Iguacu", "shape")
#args <- list("Baixo_Iguacu", "shape")

#%% 
cod_bacia <- args[[1]]

# 3. Leitura e reprojeção do polígono da bacia para o CRS do NetCDF
path_shp <- file.path(
  "/mnt/externo/mestrado_note/evapotranspiration_basin/results/produto_evapo",
  cod_bacia, "whitebox_output", args[[2]], "delimitada.shp"
)

bacia <- st_read(path_shp, quiet = TRUE) %>%
  st_make_valid() %>%
  st_transform(crs(r_eto))

bacia_vect <- vect(bacia)

# 4. Função auxiliar para extrair a média espacial diária da bacia
extrair_serie_media <- function(r_nc, poligono_vect, nome_col) {
  # Recorta antes de extrair para acelerar drasticamente o processamento
  r_crop <- crop(r_nc, poligono_vect, snap = "out")
  
  # Extrai a média ponderada pela fração da célula dentro da bacia
  vals <- terra::extract(r_crop, poligono_vect, fun = mean, na.rm = TRUE, weights = TRUE)
  
  # Remove a coluna ID (primeira coluna) e monta o data.frame com as datas do NetCDF
  df_out <- data.frame(
    Data  = as.Date(time(r_nc)),
    valor = as.numeric(vals[1, -1])
  )
  names(df_out)[2] <- nome_col
  return(df_out)
}

# 5. Extração das séries e cálculo direto de tmed
df_eto  <- extrair_serie_media(r_eto,  bacia_vect, "eto")
df_tmax <- extrair_serie_media(r_tmax, bacia_vect, "tmax")
df_tmin <- extrair_serie_media(r_tmin, bacia_vect, "tmin")

df_xavier <- df_eto %>%
  left_join(df_tmax, by = "Data") %>%
  left_join(df_tmin, by = "Data") %>%
  mutate(tmed = (tmax + tmin) / 2)

#%%  6. Salvamento em .bin com o nome padronizado da bacia
pasta_saida <- "/mnt/externo/mestrado_note/evapotranspiration_basin/results/comparacao_evapo_global/xavier/df_data"
if (!dir.exists(pasta_saida)) dir.create(pasta_saida, recursive = TRUE)

arquivo_saida <- file.path(pasta_saida, paste0("df_xavier_", cod_bacia, ".bin"))

save(df_xavier, file = arquivo_saida)

message("Arquivo gerado com sucesso: ", arquivo_saida)







