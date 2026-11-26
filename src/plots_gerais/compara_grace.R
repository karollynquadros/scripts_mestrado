library(terra)
library(sf)
library(dplyr)
library(tidyr)
library(lubridate)
library(ggplot2)
library(patchwork)
library(ggspatial)

# =============================================================
# 1. Carregamento dos dados
# =============================================================
grace_global <- rast("/mnt/externo/mestrado_note/evapotranspiration_basin/data/grace/grace_lwe_2021_05_parana/grace_lwe_2021_05_parana.lwe_thickness.tif")
load("/mnt/externo/mestrado_note/evapotranspiration_basin/data/grace/2026_recortado.bin")
bacias <- st_read("/mnt/externo/mestrado_note/evapotranspiration_basin/data/shapes/bacias_parana/bacias_agregadas")
UF     <- st_read("/mnt/externo/mestrado_note/evapotranspiration_basin/data/shapes/BR_UF_2022/BR_UF_2022.shp")

library(dplyr)
library(tidyr)
library(purrr)


# Conferência da estrutura
str(df_grid_coords)
dim(df_grid_historico)

# =============================================================
# 2. Preparação dos dados espaciais e tabulares
# =============================================================
# 2.1 Raster GRACE Global para data.frame
df_grace_global <- as.data.frame(grace_global, xy = TRUE, na.rm = TRUE)
colnames(df_grace_global) <- c("lon", "lat", "valor")

# 2.2 Filtrar Downscaling para Maio de 2021
linha_maio_2021 <- df_grid_historico %>%
  filter(year(data) == 2021 & month(data) == 5)

if (nrow(linha_maio_2021) == 0) {
  linha_maio_2021 <- df_grid_historico %>%
    slice(which.min(abs(data - as.Date("2021-05-15"))))
}

df_grace_downscaling <- linha_maio_2021 %>%
  select(-data) %>%
  pivot_longer(cols = everything(), names_to = "grid_id", values_to = "valor") %>%
  inner_join(df_grid_coords, by = "grid_id")

# =============================================================
# 3. Configurações de escala, extensão e paleta
# =============================================================
lim_min <- min(c(df_grace_global$valor, df_grace_downscaling$valor), na.rm = TRUE)
lim_max <- max(c(df_grace_global$valor, df_grace_downscaling$valor), na.rm = TRUE)

# Extensão do recorte usando terra::ext()
ext_g <- ext(grace_global)

paleta_cores <- c("#d73027", "#f46d43", "#fdae61", "#fee08b", 
                  "#d9ef8b", "#a6d96a", "#66bd63", "#1a9850")

# =============================================================
# 4. Construção dos Mapas
# =============================================================

# Plot (a): Grace TWSA
p1 <- ggplot() +
  geom_raster(data = df_grace_global, aes(x = lon, y = lat, fill = valor)) +
  geom_sf(data = UF, fill = NA, color = "gray30", linewidth = 0.4) +
  geom_sf(data = bacias, fill = NA, color = "black", linewidth = 0.6) +
  coord_sf(xlim = c(ext_g$xmin, ext_g$xmax), 
           ylim = c(ext_g$ymin, ext_g$ymax), 
           expand = FALSE) +
  scale_fill_gradientn(
    colors = paleta_cores, 
    limits = c(lim_min, lim_max), 
    name = "(cm)"
  ) +
  labs(title = "(a) Grace TWSA", x = "Longitude", y = "Latitude") +
  theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold", size = 12),
    panel.grid.major = element_line(color = "gray90", linetype = "dashed", linewidth = 0.2)
  )

# Plot (b): Downscaled TWSA (com escala gráfica e seta de norte discreta)
p2 <- ggplot() +
  geom_tile(data = df_grace_downscaling, aes(x = lon, y = lat, fill = valor)) +
  geom_sf(data = UF, fill = NA, color = "gray30", linewidth = 0.4) +
  geom_sf(data = bacias, fill = NA, color = "black", linewidth = 0.6) +
  coord_sf(xlim = c(ext_g$xmin, ext_g$xmax), 
           ylim = c(ext_g$ymin, ext_g$ymax), 
           expand = FALSE) +
  scale_fill_gradientn(
    colors = paleta_cores, 
    limits = c(lim_min, lim_max), 
    name = "(cm)"
  ) +
  labs(title = "(b) Downscaled TWSA", x = "Longitude", y = "") +
  # Escala gráfica no canto inferior direito
  annotation_scale(
    location = "br", 
    width_hint = 0.25, 
    style = "ticks", 
    text_cex = 0.75,
    line_width = 0.6,
    pad_x = unit(0.5, "cm"),
    pad_y = unit(0.3, "cm")
  ) +
    # Seta preenchida toda preta e sem o "N"
  annotation_north_arrow(
    location = "br", 
    which_north = "true",
    height = unit(0.7, "cm"), 
    width = unit(0.5, "cm"),
    pad_x = unit(0.9, "cm"),
    pad_y = unit(1.1, "cm"),
    style = north_arrow_orienteering(
      fill = c("black", "black"),
      line_col = "black",
      text_size = 0
    )  )+
  theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold", size = 12),
    axis.text.y = element_blank(),
    panel.grid.major = element_line(color = "gray90", linetype = "dashed", linewidth = 0.2)
  )

# =============================================================
# 5. Arranjo final: Barra de cores horizontal abaixo
# =============================================================
p_final <- (p1 | p2) +
  plot_layout(guides = "collect") &
  theme(
    legend.position = "bottom",
    legend.title = element_text(vjust = 0.85, face = "bold", size = 10),
    legend.key.width = unit(2.2, "cm"),
    legend.key.height = unit(0.35, "cm")
  )

#print(p_final)

# Para salvar em alta resolução:
 ggsave("/mnt/externo/mestrado_note/evapotranspiration_basin/results/plots_gerais/mapa_comparativo_twsa_2021_05.png", plot = p_final, width = 11, height = 6, dpi = 300)
