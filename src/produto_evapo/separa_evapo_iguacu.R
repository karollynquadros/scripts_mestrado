# %% subir coisas
iguacu_delimitada <- st_read("/mnt/externo/mestrado_note/evapotranspiration_basin/results/produto_evapo/Iguacu/whitebox_output/estacao_25345435_tele_flu/delimitada.shp")
iguacu_delimitada<- st_make_valid(iguacu_delimitada)

Alto_Iguacu_delimitada<-st_read("/mnt/externo/mestrado_note/evapotranspiration_basin/results/produto_evapo/Alto_Iguacu/whitebox_output/estacao_26025035_tele_flu/delimitada.shp")
Alto_Iguacu_delimitada<- st_make_valid(Alto_Iguacu_delimitada)


bacias <- st_read("/mnt/externo/mestrado_note/evapotranspiration_basin/data/shapes/bacias_parana/bacias_agregadas/bacias_agregadas.shp") %>% st_transform(4326)
Alto_Iguacu <- bacias[bacias$bacia_nome %in% "Alto_Iguacu", ]
Medio_Iguacu <- bacias[bacias$bacia_nome %in% "Medio_Iguacu", ]
Baixo_Iguacu <- bacias[bacias$bacia_nome %in% "Baixo_Iguacu", ]

# %% definir baixo iguacu
library(sf)
library(dplyr)
library(ggplot2)

# 1. Une apenas as geometrias de Alto e Médio Iguaçu
geom_alto_medio <- st_union(
  st_geometry(st_make_valid(Alto_Iguacu)),
  st_geometry(st_make_valid(Medio_Iguacu))
) %>% st_make_valid()

# 2. Subtrai da geometria da bacia delimitada e limpa lascas (< 1 km²)
geom_baixo <- st_difference(
  st_geometry(st_make_valid(iguacu_delimitada)),
  geom_alto_medio
) %>%
  st_make_valid() %>%
  st_cast("POLYGON")

# Filtra apenas polígonos com área maior que 1 km²
areas_km2 <- as.numeric(st_area(geom_baixo)) / 1e6
geom_baixo_limpo <- st_union(geom_baixo[areas_km2 > 1])

# 3. Reconstrói o objeto sf final limpo
baixo_iguacu_limpo <- st_sf(
  bacia_nome = "Baixo_Iguacu",
  geometry   = geom_baixo_limpo
)

# Une as 3 sub-bacias em um único objeto sf para plotagem uniforme
iguacu_3_partes <- bind_rows(
  Alto_Iguacu %>% select(bacia_nome, geometry),
  Medio_Iguacu %>% select(bacia_nome, geometry),
  baixo_iguacu_limpo %>% select(bacia_nome, geometry)
)
# %% plot das bacias separadas
p_iguacu<- ggplot() +
  geom_sf(data = iguacu_3_partes, aes(fill = bacia_nome), color = "#084081", linewidth = 0.6, alpha = 0.7) +
  scale_fill_brewer(palette = "Blues", name = "Sub-bacia") +
  labs(
    title = "Subdivisão da Bacia do Rio Iguaçu (até a Exutória)",
    x = "Longitude",
    y = "Latitude"
  ) +
  theme_minimal()
ggsave(
  filename = file.path("/mnt/externo/mestrado_note/evapotranspiration_basin/results/produto_evapo/Iguacu/mapa_subdivisao_iguacu.png"),
  plot = p_iguacu,
  width = 10,
  height = 5,
  dpi = 300,
  bg = "white"
)
#%% salvar os shapes 

# Diretório base
base_dir <- "/mnt/externo/mestrado_note/evapotranspiration_basin/results/produto_evapo"

# Lista mapeando os nomes das pastas e os respectivos objetos sf
lista_shapes <- list(
  "Alto_Iguacu"  = Alto_Iguacu,
  "Medio_Iguacu" = Medio_Iguacu,
  "Baixo_Iguacu" = baixo_iguacu_limpo
)

# Loop para criar as pastas (se não existirem) e salvar delimitada.shp + auxiliares (.shx, .dbf, .prj)
for (nome_sub in names(lista_shapes)) {
  pasta_shape <- file.path(base_dir, nome_sub, "whitebox_output", "shape")
  
  if (!dir.exists(pasta_shape)) {
    dir.create(pasta_shape, recursive = TRUE)
  }
  
  arquivo_shp <- file.path(pasta_shape, "delimitada.shp")
  
  st_write(
    obj          = lista_shapes[[nome_sub]],
    dsn          = arquivo_shp,
    delete_layer = TRUE,
    quiet        = TRUE
  )
  
  message("Salvo com sucesso: ", arquivo_shp)
}

#%% produtos pra cada -- manter a mesma

base_dir <- "/mnt/externo/mestrado_note/evapotranspiration_basin/results/produto_evapo"
arquivos_bin <- list.files(path = file.path(base_dir, "Iguacu", "df_produtos"), pattern = "\\.bin$", full.names = TRUE)

sub_bacias <- c("Alto_Iguacu", "Medio_Iguacu", "Baixo_Iguacu")

for (sub in sub_bacias) {
  pasta_df <- file.path(base_dir, sub, "df_produtos")
  if (!dir.exists(pasta_df)) dir.create(pasta_df, recursive = TRUE)
  
  file.copy(from = arquivos_bin, to = pasta_df, overwrite = TRUE)
  message("Arquivos .bin copiados para: ", pasta_df)
}
