library(sf)
library(dplyr)
library(terra)
library(whitebox)
library(zoo)
library(ggplot2)
library(scales)
library(lubridate)
library(patchwork)

# ==============================================================================
# 0. NORMALIZAÇÃO DE VAZÃO (mm/dia)
# ==============================================================================
normalizar_vazao <- function(vazao_m3s, area_km2) {
  # (m³/s * 86400 s/dia) / (area_km² * 1.000.000 m²) * 1000 mm/m = (m³/s * 86.4) / area_km²
  vazao_mm_dia <- (vazao_m3s * 86.4) / area_km2
  return(vazao_mm_dia)
}


# ==============================================================================
# 1. PROCESSAMENTO DA BASE HIDROLÓGICA REGIONAL (EXECUTA 1 VEZ POR MDE)
# ==============================================================================
preparar_base_hidro <- function(r_mde, dir_base, threshold = 5000, shp_rios_ref = NULL) {
  if (!dir.exists(dir_base)) dir.create(dir_base, recursive = TRUE)
  
  f_streams <- file.path(dir_base, "streams.tif")
  f_pointer <- file.path(dir_base, "flow_output.tif")
  
  if (file.exists(f_streams) && file.exists(f_pointer)) {
    message("[Base] Hidrografia regional existente em: ", dir_base)
    return(invisible(dir_base))
  }
  
  dem_entrada <- r_mde
  
  # Stream Burning opcional (só executa se shp_rios_ref for informado e existir)
  if (!is.null(shp_rios_ref) && file.exists(shp_rios_ref)) {
    message("[Base] Aplicando Stream Burning com: ", shp_rios_ref)
    dem_entrada <- file.path(dir_base, "dem_burned.tif")
    wbt_fill_burn(
      dem     = r_mde,
      streams = shp_rios_ref,
      output  = dem_entrada
    )
  }
  
  message("[Base] Gerando hidrografia e acumulacao D8...")
  
  # Depressões
  wbt_breach_depressions_least_cost(
    dem    = dem_entrada,
    output = file.path(dir_base, "output_breached.tif"),
    dist   = 15,
    fill   = TRUE
  )
  wbt_fill_depressions_wang_and_liu(
    dem    = file.path(dir_base, "output_breached.tif"),
    output = file.path(dir_base, "filled_output.tif")
  )
  
  # Direção e Acumulação D8
  wbt_d8_pointer(
    dem    = file.path(dir_base, "filled_output.tif"),
    output = f_pointer
  )
  wbt_d8_flow_accumulation(
    input  = file.path(dir_base, "filled_output.tif"),
    output = file.path(dir_base, "flow_acumulation_output.tif")
  )
  
  # Drenagem
  wbt_extract_streams(
    flow_accum = file.path(dir_base, "flow_acumulation_output.tif"),
    output     = f_streams,
    threshold  = threshold
  )
  
  wbt_raster_streams_to_vector(
    streams = f_streams,
    d8_pntr = f_pointer,
    output  = file.path(dir_base, "streams_lines.shp")
  )
  
  wbt_smooth_vectors(
    input  = file.path(dir_base, "streams_lines.shp"),
    output = file.path(dir_base, "hidrografia_bacia.shp"),
    filter = 7
  )
  
  message("[Base] Finalizada com sucesso.")
  return(invisible(dir_base))
}


# ==============================================================================
# 2. DELIMITAÇÃO E CÁLCULO DE ÁREA (INDIVIDUAL)
# ==============================================================================
processar_bacia_estacao <- function(cod_estacao, df_estacoes, dir_base = "whitebox_base", 
                                    snap_dist = 20, cod_bacia = "", bacia_ref = NULL) {
  dir_estacao <- file.path(dir_base, paste0("estacao_", cod_estacao))
  if (!dir.exists(dir_estacao)) dir.create(dir_estacao, recursive = TRUE)
  
  f_bacia_shp <- file.path(dir_estacao, "delimitada.shp")
  f_exut_shp  <- file.path(dir_estacao, "ponto_no_rio.shp")
  f_bacia_tif <- file.path(dir_estacao, "delimitada.tif")
  
  est_sf <- df_estacoes %>% filter(Codigo == cod_estacao)
  if (nrow(est_sf) == 0) {
    stop(paste("Estação", cod_estacao, "não encontrada no conjunto de pontos!"))
  }
  
  # Verificação unificada para Iguaçu e Alto Iguaçu (ignora maiúsculas/minúsculas)
  eh_iguacu <- tolower(cod_bacia) %in% c("iguacu", "alto_iguacu")
  
  # Seleção da rede de drenagem (Padrão vs. Corrigida para Iguaçu / Alto Iguaçu)
  f_streams_padrao <- file.path(dir_base, "streams.tif")
  f_hidro_iguacu   <- file.path(dir_base, "hidrografia_bacia_iguacu.shp")
  f_streams_iguacu <- file.path(dir_base, "streams_iguacu.tif")
  
  if (eh_iguacu && file.exists(f_hidro_iguacu)) {
    if (!file.exists(f_streams_iguacu)) {
      message("[Hidrologia] Rasterizando hidrografia_bacia_iguacu.shp para snap...")
      wbt_rasterize_streams(
        streams = f_hidro_iguacu,
        base    = f_streams_padrao,
        output  = f_streams_iguacu,
        nodata  = 0
      )
    }
    f_streams_uso <- f_streams_iguacu
  } else {
    f_streams_uso <- f_streams_padrao
  }
  
  # Delimitação
  if (!file.exists(f_bacia_shp)) {
    message("[Delimitação] Processando estação: ", cod_estacao)
    
    ponto_shp <- file.path(dir_estacao, "station_point.shp")
    st_write(est_sf[, "Codigo"], ponto_shp, delete_layer = TRUE, quiet = TRUE)
    
    wbt_jenson_snap_pour_points(
      pour_pts  = ponto_shp,
      streams   = f_streams_uso,
      output    = f_exut_shp,
      snap_dist = snap_dist
    )
    
    wbt_watershed(
      d8_pntr  = file.path(dir_base, "flow_output.tif"),
      pour_pts = f_exut_shp,
      output   = f_bacia_tif
    )
    
    wbt_raster_to_vector_polygons(
      input  = f_bacia_tif, 
      output = f_bacia_shp
    )
    
    # Correção pontual para cabeceira isolada do Iguaçu / Alto Iguaçu (se bacia_ref for passada)
    if (eh_iguacu && !is.null(bacia_ref)) {
      bacia_wbt <- st_read(f_bacia_shp, quiet = TRUE) %>% 
        st_set_crs(st_crs(est_sf)) %>% 
        st_make_valid()
      
      bacia_ofc <- st_transform(bacia_ref, st_crs(est_sf)) %>% st_make_valid()
      
      # Restringe a recuperação APENAS à região da cabeceira sul (longitude > -50.2)
      bb_ofc <- st_bbox(bacia_ofc)
      caixa_cabeceira_sul <- st_as_sfc(st_bbox(c(
        xmin = -50.2,
        ymin = as.numeric(bb_ofc["ymin"]),
        xmax = as.numeric(bb_ofc["xmax"]),
        ymax = -26.3
      ), crs = st_crs(est_sf)))
      
      ofc_cabeceira <- st_intersection(st_union(bacia_ofc), caixa_cabeceira_sul)
      
      # Só aplica a recuperação se a bacia delimitada realmente encostar/intersectar
      # a região da cabeceira sul (evita colar nas sub-bacias do norte e gerar sobreposição)
      toca_cabeceira_sul <- any(lengths(st_intersects(bacia_wbt, st_buffer(ofc_cabeceira, 0.001))) > 0)
      
      if (toca_cabeceira_sul) {
        bacia_corrigida <- st_union(st_union(bacia_wbt), ofc_cabeceira) %>% 
          st_make_valid() %>% 
          st_as_sf()
        
        st_write(bacia_corrigida, f_bacia_shp, delete_layer = TRUE, quiet = TRUE)
      }
    }
  }
  
  bacia_sf <- st_read(f_bacia_shp, quiet = TRUE) %>% 
    st_set_crs(st_crs(est_sf)) %>% 
    st_make_valid()
  
  area_km2 <- as.numeric(sum(st_area(bacia_sf))) / 1e6
  
  return(data.frame(
    Codigo           = as.character(cod_estacao),
    area_km2         = area_km2,
    caminho_shp      = f_bacia_shp,
    stringsAsFactors = FALSE
  ))
}


# ==============================================================================
# 3. DELIMITAÇÃO EM LOTE PARA VETOR DE ESTAÇÕES
# ==============================================================================
obter_areas_lote <- function(codigos, df_estacoes, dir_base = "whitebox_base",
                             snap_dist = 20, cod_bacia = "", bacia_ref = NULL) {
  codigos <- unique(as.character(codigos))
  res <- lapply(codigos, function(cod) {
    processar_bacia_estacao(
      cod_estacao = cod,
      df_estacoes = df_estacoes,
      dir_base    = dir_base,
      snap_dist   = snap_dist,
      cod_bacia   = cod_bacia,
      bacia_ref   = bacia_ref
    )
  })
  do.call(rbind, res)
}


# ==============================================================================
# 4. PREENCHIMENTO GENÉRICO DE FALHAS (VAZÃO ESPECÍFICA PONDERADA PELA ÁREA)
# ==============================================================================
preencher_falhas_regressao_generica <- function(df_alvo, df_auxiliares, df_areas, cod_alvo, metodo_peso = "area") {
  
  # Função auxiliar para remover sufixos (ex: "_tele_flu") ao cruzar com df_areas
  limpar_cod <- function(x) sub("_.*$", "", as.character(x))
  
  cod_alvo_limpo <- limpar_cod(cod_alvo)
  df_areas$Codigo_limpo <- limpar_cod(df_areas$Codigo)
  
  area_alvo <- df_areas$area_km2[df_areas$Codigo_limpo == cod_alvo_limpo]
  
  if (length(area_alvo) == 0 || is.na(area_alvo[1])) {
    stop("Área do alvo ", cod_alvo_limpo, " não encontrada em df_areas!")
  }
  area_alvo <- area_alvo[1]
  
  # Padroniza o nome da coluna de vazão do alvo para 'exut'
  if (!"exut" %in% names(df_alvo)) {
    col_vazao <- setdiff(names(df_alvo), "Data")[1]
    df_alvo <- df_alvo %>% rename(exut = all_of(col_vazao))
  }
  
  # left_join garante que todas as datas originais da série alvo sejam preservadas
  df_completo <- left_join(df_alvo, df_auxiliares, by = "Data")
  colunas_aux <- setdiff(names(df_auxiliares), "Data")
  
  # 1. Calcula a matriz de vazões específicas (m³/s/km²) e extrai as áreas das auxiliares
  matriz_q_esp <- matrix(NA_real_, nrow = nrow(df_completo), ncol = length(colunas_aux))
  colnames(matriz_q_esp) <- colunas_aux
  areas_aux <- rep(NA_real_, length(colunas_aux))
  
  for (i in seq_along(colunas_aux)) {
    col <- colunas_aux[i]
    cod_aux_limpo <- limpar_cod(col)
    area_aux <- df_areas$area_km2[df_areas$Codigo_limpo == cod_aux_limpo]
    
    if (length(area_aux) == 0 || is.na(area_aux[1])) {
      warning("Área da auxiliar ", col, " não encontrada em df_areas. Estação ignorada.")
      next
    }
    
    areas_aux[i] <- area_aux[1]
    matriz_q_esp[, i] <- df_completo[[col]] / areas_aux[i]
  }
  
  # 2. Define os pesos físicos ou de aderência (padrão: área da sub-bacia -> balanço de massa)
  if (metodo_peso == "area") {
    pesos <- ifelse(is.na(areas_aux), 0, areas_aux)
    
  } else if (metodo_peso == "r2") {
    pesos <- sapply(colunas_aux, function(col) {
      r <- suppressWarnings(cor(df_completo$exut, df_completo[[col]], use = "complete.obs"))
      if (is.na(r) || r <= 0) return(0)
      return(r^2)
    })
    pesos[is.na(areas_aux)] <- 0
    
  } else if (metodo_peso == "igual") {
    pesos <- ifelse(is.na(areas_aux), 0, 1)
    
  } else {
    stop("metodo_peso inválido. Escolha entre 'area', 'r2' ou 'igual'.")
  }
  
  # 3. Estima a vazão específica diária do alvo considerando apenas as auxiliares válidas naquele dia
  q_esp_estimada <- apply(matriz_q_esp, 1, function(linha) {
    validos <- !is.na(linha) & pesos > 0
    if (!any(validos)) return(NA_real_)
    sum(linha[validos] * pesos[validos]) / sum(pesos[validos])
  })
  
  # Converte de volta para vazão bruta (m³/s)
  vazao_estimada   <- q_esp_estimada * area_alvo
  vazao_preenchida <- if_else(is.na(df_completo$exut), vazao_estimada, df_completo$exut)
  
  # 4. Fallback: interpolação linear caso todas as auxiliares falhem simultaneamente
  vazao_completa <- vazao_preenchida
  if (any(is.na(vazao_completa))) {
    vazao_completa <- zoo::na.approx(vazao_completa, na.rm = FALSE)
    vazao_completa <- zoo::na.locf(vazao_completa, na.rm = FALSE)
    vazao_completa <- zoo::na.locf(vazao_completa, fromLast = TRUE, na.rm = FALSE)
  }
  
  return(data.frame(
    Data       = df_completo$Data,
    original   = df_completo$exut,
    preenchido = vazao_preenchida,
    completo   = vazao_completa
  ))
}


# ==============================================================================
# 5. GERAÇÃO DE MAPAS, GRÁFICOS HIDROLÓGICOS E TABELA FINAL
# ==============================================================================
gerar_produtos_hidro_e_plots <- function(nome_bacia,
                                        estacao_exutoria,
                                        todas_estacoes,
                                        dados_finais,
                                        df_areas,
                                        df_codigos_flu_estacao,
                                        pontos_na_bacia,
                                        bacia_limite,
                                        dir_wbt,
                                        pasta_saida,
                                        bacias_shape = NULL,
                                        ufs_shape = NULL) {
  
  if (!dir.exists(pasta_saida)) dir.create(pasta_saida, recursive = TRUE)
  
  # --- 1. CARREGAR CAMADAS DO WHITEBOX ---
  f_filled  <- file.path(dir_wbt, "filled_output.tif")
  f_recorte <- file.path(dir_wbt, "dem_recorte.tif")
  dem_base  <- if (file.exists(f_filled)) rast(f_filled) else rast(f_recorte)
  
  f_hidro   <- file.path(dir_wbt, "hidrografia_bacia.shp")
  rivers_sf <- if (file.exists(f_hidro)) st_read(f_hidro, quiet = TRUE) else NULL
  
  # Carrega todas as delimitações existentes
  lista_bacias <- lapply(todas_estacoes, function(cod) {
    f_shp <- file.path(dir_wbt, paste0("estacao_", cod), "delimitada.shp")
    if (file.exists(f_shp)) {
      shp <- st_read(f_shp, quiet = TRUE) %>% st_make_valid()
      shp$Codigo <- as.character(cod)
      return(shp[, c("Codigo", "geometry")])
    }
    return(NULL)
  })
  bacias_todas_sf <- do.call(rbind, lista_bacias[!sapply(lista_bacias, is.null)])
  
  # Separação estrita entre bacia principal e sub-bacias auxiliares
  bacia_principal_sf <- bacias_todas_sf %>% filter(Codigo == as.character(estacao_exutoria))
  sub_bacias_sf      <- bacias_todas_sf %>% filter(Codigo != as.character(estacao_exutoria))
  
  f_exut_shp <- file.path(dir_wbt, paste0("estacao_", estacao_exutoria), "ponto_no_rio.shp")
  exut_sf    <- if (file.exists(f_exut_shp)) st_read(f_exut_shp, quiet = TRUE) else NULL
  
  area_exut_km2 <- df_areas$area_km2[df_areas$Codigo == as.character(estacao_exutoria)]
  area_exut_m2  <- area_exut_km2 * 1e6
  
  
  # --- 2. PLOT 1: DISPONIBILIDADE TEMPORAL DAS ESTAÇÕES ---
  message("[Plots] Gerando mapa de disponibilidade...")
  cex_min <- 0.6
  cex_max <- 3.0
  n_dias_scaled <- scales::rescale(pontos_na_bacia$n_dias, to = c(cex_min, cex_max))
  
  ponto_destaque  <- df_codigos_flu_estacao %>% filter(Codigo == as.character(estacao_exutoria))
  coords_destaque <- st_coordinates(ponto_destaque)
  
  bb <- st_bbox(bacia_limite)
  xlim_exp <- c(bb["xmin"] - 0.1, bb["xmax"] + 0.1)
  ylim_exp <- c(bb["ymin"] - 0.1, bb["ymax"] + 0.1)
  
  f_mapa_disp <- file.path(pasta_saida, paste0(estacao_exutoria, "_mapa_flu_disponibilidade.png"))
# --- 2 & 3. PLOT UNIFICADO: DELIMITAÇÃO, DISPONIBILIDADE E LOCALIZAÇÃO ---
  message("[Plots] Gerando mapa unificado da bacia...")
  
  cex_min <- 0.6
  cex_max <- 2.8
  n_dias_scaled <- scales::rescale(pontos_na_bacia$n_dias, to = c(cex_min, cex_max))
  
  ponto_destaque  <- df_codigos_flu_estacao %>% filter(Codigo == as.character(estacao_exutoria))
  coords_destaque <- st_coordinates(ponto_destaque)
  
  # Garante que o enquadramento abranja tanto o limite oficial quanto a bacia delimitada
  bb <- st_bbox(bacia_limite)
  if (nrow(bacia_principal_sf) > 0) {
    bb_p <- st_bbox(bacia_principal_sf)
    bb["xmin"] <- min(bb["xmin"], bb_p["xmin"])
    bb["ymin"] <- min(bb["ymin"], bb_p["ymin"])
    bb["xmax"] <- max(bb["xmax"], bb_p["xmax"])
    bb["ymax"] <- max(bb["ymax"], bb_p["ymax"])
  }
  xlim_exp <- c(bb["xmin"] - 0.12, bb["xmax"] + 0.12)
  ylim_exp <- c(bb["ymin"] - 0.12, bb["ymax"] + 0.12)
  
  f_mapa_unificado <- file.path(pasta_saida, paste0(estacao_exutoria, "_mapa_bacia_completo.png"))
  png(f_mapa_unificado, width = 2600, height = 1900, res = 300)
  
  # Grade de layout:
  # Coluna 1 (74% da largura): Mapa Principal (ocupa todas as 4 linhas: 1, 1, 1, 1)
  # Coluna 2 (26% da largura): Painéis empilhados à direita (2 = Elevação, 3 = Bacias, 4 = Disponibilidade, 5 = Inset PR)
  matriz_layout <- matrix(c(1, 2,
                            1, 3,
                            1, 4,
                            1, 5), nrow = 4, byrow = TRUE)
  layout(matriz_layout, widths = c(0.74, 0.26), heights = c(0.16, 0.28, 0.26, 0.30))
  
  # ============================================================================
  # PAINEL 1: MAPA PRINCIPAL (ESQUERDA)
  # ============================================================================
par(mar = c(3.5, 3.8, 1.0, 1.0))
  
  pal_dem <- adjustcolor(terrain.colors(25), alpha.f = 0.35)
  
  plot(
    dem_base,
    xlim   = xlim_exp,
    ylim   = ylim_exp,
    col    = pal_dem,
    legend = FALSE # A barra será desenhada na coluna da direita
  )
  
  # Limites administrativos e bacias de fundo
  if (!is.null(bacias_shape)) plot(st_geometry(bacias_shape), add = TRUE, col = NA, border = "gray60", lwd = 0.8)
  if (!is.null(ufs_shape))    plot(st_geometry(ufs_shape), add = TRUE, col = NA, border = "gray30", lwd = 1.1)
  
  # Sub-bacias auxiliares (se existirem)
  tem_subbacias <- !is.null(sub_bacias_sf) && nrow(sub_bacias_sf) > 0
  if (tem_subbacias) {
    plot(st_geometry(sub_bacias_sf), border = "#e67e22", lwd = 1.3, col = adjustcolor("#e67e22", 0.18), add = TRUE)
  }
  
  # Hidrografia
  if (!is.null(rivers_sf)) {
    plot(st_geometry(rivers_sf), col = adjustcolor("#2980b9", 0.75), lwd = 0.85, add = TRUE)
  }
  
  # Bacia Principal Delimitada
  if (nrow(bacia_principal_sf) > 0) {
    plot(st_geometry(bacia_principal_sf), border = "#1e8449", lwd = 2.4, col = NA, add = TRUE)
  }
  
  # Estações fluviométricas (tamanho proporcional à disponibilidade)
  plot(
    st_geometry(pontos_na_bacia),
    add = TRUE,
    pch = 21,
    bg  = adjustcolor("#1f78b4", 0.65),
    col = "white",
    lwd = 0.6,
    cex = n_dias_scaled
  )
  
  # Ponto da Exutória / Estação Alvo em destaque
  if (!is.null(exut_sf)) {
    plot(st_geometry(exut_sf), add = TRUE, pch = 21, bg = "red", col = "yellow", lwd = 1.5, cex = 1.8)
  } else if (nrow(ponto_destaque) > 0) {
    plot(st_geometry(ponto_destaque), add = TRUE, pch = 21, bg = "red", col = "yellow", lwd = 1.5, cex = 1.8)
  }
  
  if (nrow(ponto_destaque) > 0) {
    text(
      x      = coords_destaque[1],
      y      = coords_destaque[2],
      labels = paste0(ponto_destaque$Nome, " (", ponto_destaque$Codigo, ")"),
      pos    = 4,
      cex    = 0.78,
      font   = 2
    )
  }
  
  # ============================================================================
  # PAINEL 2: BARRA DE ELEVAÇÃO (DIREITA - TOPO)
  # ============================================================================
  par(mar = c(1.8, 1.0, 2.2, 1.5))
  z_range <- range(values(dem_base), na.rm = TRUE)
  image(
    x    = seq(z_range[1], z_range[2], length.out = 25),
    y    = 1,
    z    = matrix(1:25, ncol = 1),
    col  = pal_dem,
    axes = FALSE,
    xlab = "", ylab = ""
  )
  axis(1, cex.axis = 0.75, tcl = -0.3, mgp = c(3, 0.4, 0))
  mtext("Elevação (m)", side = 3, line = 0.4, cex = 0.75, font = 2)
  box(col = "gray60")
  
  # ============================================================================
  # PAINEL 3: LEGENDA DAS BACIAS E DRENAGEM (DIREITA - MEIO SUPERIOR)
  # ============================================================================
  par(mar = c(0.2, 0.5, 0.5, 0.5))
  plot.new()
  
  leg_text <- c("Bacia Principal")
  leg_col  <- c("#1e8449")
  leg_lwd  <- c(2.4)
  leg_lty  <- c(1)
  leg_pch  <- c(NA)
  leg_bg   <- c(NA)
  
  if (tem_subbacias) {
    leg_text <- c(leg_text, "Sub-bacias / Afluentes")
    leg_col  <- c(leg_col, "#e67e22")
    leg_lwd  <- c(leg_lwd, 1.4)
    leg_lty  <- c(leg_lty, 1)
    leg_pch  <- c(leg_pch, NA)
    leg_bg   <- c(leg_bg, NA)
  }
  
  if (!is.null(rivers_sf)) {
    leg_text <- c(leg_text, "Hidrografia")
    leg_col  <- c(leg_col, "#2980b9")
    leg_lwd  <- c(leg_lwd, 1.0)
    leg_lty  <- c(leg_lty, 1)
    leg_pch  <- c(leg_pch, NA)
    leg_bg   <- c(leg_bg, NA)
  }
  
  leg_text <- c(leg_text, "Exutória (Alvo)")
  leg_col  <- c(leg_col, "yellow")
  leg_lwd  <- c(leg_lwd, NA)
  leg_lty  <- c(leg_lty, NA)
  leg_pch  <- c(leg_pch, 21)
  leg_bg   <- c(leg_bg, "red")
  
  legend(
    "topleft",
    legend = leg_text,
    col    = leg_col,
    lwd    = leg_lwd,
    lty    = leg_lty,
    pch    = leg_pch,
    pt.bg  = leg_bg,
    pt.cex = 1.5,
    title  = "Elementos Hidrográficos",
    title.adj = 0,
    bty    = "n",
    cex    = 0.8
  )
  
  # ============================================================================
  # PAINEL 4: LEGENDA DE DISPONIBILIDADE (DIREITA - MEIO INFERIOR)
  # ============================================================================
  par(mar = c(0.2, 0.5, 0.2, 0.5))
  plot.new()
  
  val_leg <- c(min(pontos_na_bacia$n_dias, na.rm = TRUE),
               round(mean(pontos_na_bacia$n_dias, na.rm = TRUE)),
               max(pontos_na_bacia$n_dias, na.rm = TRUE))
  tam_leg <- scales::rescale(val_leg, to = c(cex_min, cex_max))
  
  legend(
    "topleft",
    legend    = paste(val_leg, "dias"),
    pt.cex    = tam_leg,
    pch       = 21,
    pt.bg     = adjustcolor("#1f78b4", 0.65),
    col       = "white",
    title     = "Disponibilidade Fluviométrica",
    title.adj = 0,
    bty       = "n",
    cex       = 0.8,
    y.intersp = 1.3
  )
  
  # ============================================================================
  # PAINEL 5: INSET DE LOCALIZAÇÃO NO PARANÁ (DIREITA - BASE)
  # ============================================================================
  par(mar = c(0.5, 0.5, 1.2, 0.8))
  if (!is.null(ufs_shape)) {
    PR <- ufs_shape %>% filter(SIGLA_UF == "PR")
    plot(st_geometry(PR), col = "grey92", border = "gray40", lwd = 0.8, main = "Localização", cex.main = 0.8)
    plot(st_geometry(bacia_limite), col = adjustcolor("#1e8449", 0.5), border = "#1e8449", lwd = 1.2, add = TRUE)
  } else {
    plot.new()
  }
  
  dev.off()
  
  
  # --- 4. CONVERSÃO PARA mm/dia E GRÁFICO DA SÉRIE TEMPORAL ---
  message("[Plots] Gerando gráfico e tabela da vazão em mm/dia...")
  fator_mm_dia <- (86400 / area_exut_m2) * 1000
  
  dados_convertidos <- dados_finais %>%
    mutate(
      original_mm   = original * fator_mm_dia,
      preenchido_mm = preenchido * fator_mm_dia,
      completo_mm   = completo * fator_mm_dia
    )
  
  houve_consistencia <- !identical(dados_convertidos$original_mm, dados_convertidos$completo_mm) &&
    any(!is.na(dados_convertidos$completo_mm) & is.na(dados_convertidos$original_mm))
  
  grafico_flu <- ggplot(dados_convertidos, aes(x = Data))
  
  if (houve_consistencia) {
    grafico_flu <- grafico_flu +
      geom_line(aes(y = completo_mm, color = "Preenchido / Interpolado"), linewidth = 0.6) +
      geom_line(aes(y = original_mm, color = "Observado"), linewidth = 0.7) +
      scale_color_manual(
        name   = "Série Fluviométrica",
        values = c("Observado" = "#1e824c", "Preenchido / Interpolado" = "#e67e22")
      )
  } else {
    grafico_flu <- grafico_flu +
      geom_line(aes(y = original_mm), color = "#1e824c", linewidth = 0.7, na.rm = TRUE)
  }
  
  grafico_flu <- grafico_flu +
    labs(
      #title    = paste0("Série de Vazão Específica - ", nome_bacia, " (Estação ", estacao_exutoria, ")"),
      #subtitle = paste0("Área de Drenagem: ", round(area_exut_km2, 2), " km²"),
      x        = "Ano",
      y        = "Escoamento (mm/dia)"
    ) +
    scale_x_date(date_labels = "%Y", date_breaks = "2 years") +
    theme_minimal(base_size = 12) +
    theme(
      legend.position  = "top",
      panel.grid.minor = element_blank(),
      #plot.title       = element_text(face = "bold", size = 14)
    )
  
  ggsave(
    filename = file.path(pasta_saida, paste0(estacao_exutoria, "_historico_flu.png")),
    plot     = grafico_flu,
    width    = 14,
    height   = 5,
    dpi      = 300,
    bg       = "white"
  )
  
  write.csv(
    dados_convertidos,
    file      = file.path(pasta_saida, paste0(estacao_exutoria, "_serie_flu_preenchida.csv")),
    row.names = FALSE
  )
  
  message("[Produtos] Concluído com sucesso na pasta: ", pasta_saida)
  return(invisible(dados_convertidos))
}


# ==============================================================================
# 6. CORREÇÃO DE EVAPOTRANSPIRAÇÃO NEGATIVA
# ==============================================================================
corrigir_evapo_negativa <- function(df, col_evapo = "evapo") {
  df %>%
    mutate(
      "{col_evapo}" := {
        vetor_evapo <- .data[[col_evapo]]
        idx_validos <- which(!is.na(vetor_evapo))
        vals <- vetor_evapo[idx_validos]
        
        while (any(vals < 0)) {
          total_negativo <- sum(abs(vals[vals < 0]))
          n_positivos    <- sum(vals > 0)
          
          if (n_positivos == 0) {
            vals[vals < 0] <- 0
            break
          }
          
          razao_desconto <- total_negativo / n_positivos
          vals[vals < 0] <- 0
          vals[vals > 0] <- vals[vals > 0] - razao_desconto
        }
        
        vetor_evapo[idx_validos] <- vals
        vetor_evapo
      }
    )
}


# ==============================================================================
# 7. GRÁFICO DO BALANÇO HÍDRICO (LINHA + FAIXA DE INCERTEZA + TRILHO + LEGENDA ÚNICA)
# ==============================================================================
gerar_grafico_balanco <- function(dados,
                                  col_data,
                                  col_p = "plu_med",
                                  col_q = "exut",
                                  col_ds = "grace",
                                  col_e = "evapo",
                                  col_inc_p = "incerteza_plu",
                                  col_inc_q = "incerteza_flu",
                                  col_inc_ds = "incerteza_dS",
                                  col_inc_e = "incerteza_evapo",
                                  col_grupo = NULL,
                                  escala = c("diario", "mensal", "anual", "intervalo"),
                                  tipo = c("linha", "barra"),
                                  rotulo_eixo_x = "Data",
                                  pasta_saida = NULL,
                                  nome_arquivo = NULL) {
  
  escala <- match.arg(escala)
  tipo   <- match.arg(tipo)
  
  unidade <- switch(escala,
    "diario"    = "mm/dia",
    "mensal"    = "mm/mês",
    "anual"     = "mm/ano",
    "intervalo" = "mm/intervalo"
  )
  
  # 1. Constrói faixas verticais alternadas por ano
  datas_vec <- as.Date(dados[[col_data]])
  ano_min   <- year(min(datas_vec, na.rm = TRUE))
  ano_max   <- year(max(datas_vec, na.rm = TRUE))
  anos_seq  <- seq(ano_min, ano_max)
  
  faixas_anos <- data.frame(
    xmin = make_date(anos_seq, 1, 1),
    xmax = make_date(anos_seq + 1L, 1, 1),
    par  = anos_seq %% 2 == 0
  ) %>%
    filter(par)
  
  limites_x <- c(min(datas_vec, na.rm = TRUE), max(datas_vec, na.rm = TRUE))
  quebras_x <- seq(make_date(ano_min, 1, 1), make_date(ano_max + 1L, 1, 1), by = "1 year")
  
  tem_grupo <- !is.null(col_grupo) && (col_grupo %in% names(dados))
  
  criar_subgrafico <- function(var_y, var_inc, cor, rotulo_y, eixo_x_visivel = FALSE, mostrar_legenda = FALSE) {
    tem_inc <- !is.null(var_inc) && (var_inc %in% names(dados))
    
    p <- ggplot(dados, aes(x = .data[[col_data]], y = .data[[var_y]])) +
      geom_rect(
        data        = faixas_anos,
        aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf),
        inherit.aes = FALSE,
        fill        = "gray92",
        alpha       = 0.55
      )
    
    if (tipo == "linha") {
      if (tem_inc) {
        p <- p +
          geom_ribbon(
            aes(
              ymin = .data[[var_y]] - .data[[var_inc]],
              ymax = .data[[var_y]] + .data[[var_inc]]
            ),
            fill  = cor,
            alpha = 0.28
          )
      }
      
      p <- p + geom_line(color = cor, linewidth = 0.65)
      
      if (tem_grupo) {
        p <- p +
          geom_point(
            aes(shape = .data[[col_grupo]]),
            color       = cor,
            size        = 2.3,
            show.legend = mostrar_legenda
          ) +
          scale_shape_manual(
            name   = NULL,
            values = c(16, 17, 15, 18) # Círculo, Triângulo, Quadrado, Losango
          ) +
          guides(
            shape = guide_legend(
              override.aes = list(color = "gray25", size = 2.7)
            )
          )
      } else if (escala %in% c("anual", "intervalo")) {
        p <- p + geom_point(color = cor, size = 1.6)
      }
      
    } else {
      if (tem_inc) {
        p <- p +
          geom_ribbon(
            aes(
              ymin = .data[[var_y]] - .data[[var_inc]],
              ymax = .data[[var_y]] + .data[[var_inc]]
            ),
            fill  = cor,
            alpha = 0.22
          )
      }
      p <- p + geom_col(fill = cor, alpha = 0.75)
    }
    
    if (var_y == col_ds || (var_y == col_e && escala != "anual")) {
  p <- p + geom_hline(yintercept = 0, linetype = "dashed", color = "gray40", linewidth = 0.45)
}
    
    p <- p +
      scale_x_date(
        limits      = limites_x,
        breaks      = quebras_x,
        date_labels = "%Y",
        expand      = expansion(mult = c(0.015, 0.015))
      ) +
      labs(y = rotulo_y, x = if (eixo_x_visivel) rotulo_eixo_x else NULL) +
      theme_minimal() +
      theme(
        panel.grid.minor.x = element_blank(),
        panel.grid.major.x = element_line(color = "gray85", linewidth = 0.3),
        plot.margin        = margin(t = 3, r = 10, b = 3, l = 5),
        legend.position    = "top",
        legend.text        = element_text(size = 10, color = "gray20")
      )
    
    if (!eixo_x_visivel) {
      p <- p + theme(axis.text.x = element_blank(), axis.ticks.x = element_blank())
    } else {
      p <- p + theme(axis.text.x = element_text(angle = 45, hjust = 1))
    }
    
    return(p)
  }
  
  p_plu   <- criar_subgrafico(col_p,  col_inc_p,  "#2980b9", paste0("P (", unidade, ")"),  mostrar_legenda = FALSE)
  p_flu   <- criar_subgrafico(col_q,  col_inc_q,  "#27ae60", paste0("Q (", unidade, ")"),  mostrar_legenda = FALSE)
  p_grace <- criar_subgrafico(col_ds, col_inc_ds, "#8e44ad", paste0("ΔS (", unidade, ")"), mostrar_legenda = FALSE)
  p_evapo <- criar_subgrafico(col_e,  col_inc_e,  "#e67e22", paste0("ET (", unidade, ")"),  eixo_x_visivel = TRUE, mostrar_legenda = TRUE)

  titulo_escala <- switch(escala,
    "diario"    = "Diário",
    "mensal"    = "Mensal",
    "anual"     = "Anual",
    "intervalo" = "por Estação do Ano"
  )
  
  subtitulo_escala <- switch(escala,
    "diario"    = "Diariamente",
    "mensal"    = "Mensalmente",
    "anual"     = "Anualmente",
    "intervalo" = "Sazonalmente"
  )
  
grafico_final <- (p_plu / p_flu / p_grace / p_evapo) +
    plot_layout(axes = "collect_x", guides = "collect") &
    theme(legend.position = "top")
  
  if (!is.null(pasta_saida) && !is.null(nome_arquivo)) {
    ggsave(
      filename = file.path(pasta_saida, nome_arquivo),
      plot     = grafico_final,
      width    = 12,
      height   = 10,
      dpi      = 300,
      bg       = "white"
    )
  }
  
  return(grafico_final)
}
# ==============================================================================
# 8. BOXPLOT CLIMATOLOGIA MENSAL (INCERTEZA TÍPICA CENTRADA NA MEDIANA)
# ==============================================================================
gerar_boxplot_climatologia <- function(dados,
                                       col_data = "Data_Mes",
                                       col_ds = "grace",
                                       col_inc_p = "incerteza_plu",
                                       col_inc_q = "incerteza_flu",
                                       col_inc_ds = "incerteza_dS",
                                       col_inc_e = "incerteza_evapo",
                                       pasta_saida = NULL,
                                       nome_arquivo = "climatologia_mensal_boxplots.png") {
  
  df_clim <- dados %>%
    mutate(mes = month(.data[[col_data]], label = TRUE, abbr = TRUE))
  
  criar_boxplot <- function(var_y, var_inc, cor, rotulo_y, eixo_x_visivel = FALSE) {
    tem_inc <- !is.null(var_inc) && (var_inc %in% names(df_clim))
    
    p <- ggplot(df_clim, aes(x = mes, y = .data[[var_y]])) +
      geom_boxplot(fill = cor, alpha = 0.65, outlier.size = 0.6, width = 0.55)
    
    # Sobrepõe a incerteza mensal mediana (± sigma_mediana) centrada na mediana do boxplot
    if (tem_inc) {
      resumo_mes <- df_clim %>%
        group_by(mes) %>%
        summarise(
          mediana_val = median(.data[[var_y]], na.rm = TRUE),
          mediana_inc = median(.data[[var_inc]], na.rm = TRUE),
          .groups     = "drop"
        )
      
      p <- p +
        geom_errorbar(
          data        = resumo_mes,
          aes(x = mes, y = mediana_val, ymin = mediana_val - mediana_inc, ymax = mediana_val + mediana_inc),
          inherit.aes = FALSE,
          width       = 0.16,
          linewidth   = 0.75,
          color       = "gray15"
        )
    }
    
    if (var_y %in% c(col_ds, "evapo")) {
      p <- p + geom_hline(yintercept = 0, linetype = "dashed", color = "gray45", linewidth = 0.4)
    }
    
    p <- p +
      labs(y = rotulo_y, x = if (eixo_x_visivel) "Mês" else NULL) +
      theme_minimal()
    
    if (!eixo_x_visivel) {
      p <- p + theme(axis.text.x = element_blank(), axis.ticks.x = element_blank())
    }
    return(p)
  }
  
  b_plu   <- criar_boxplot("plu_med", col_inc_p,  "#2980b9", "P (mm/mês)")
  b_flu   <- criar_boxplot("exut",   col_inc_q,  "#27ae60", "Q (mm/mês)")
  b_grace <- criar_boxplot(col_ds,    col_inc_ds, "#8e44ad", "ΔS (mm/mês)")
  b_evapo <- criar_boxplot("evapo",   col_inc_e,  "#e67e22", "ET (mm/mês)", eixo_x_visivel = TRUE)
  
  climatologia <- (b_plu / b_flu / b_grace / b_evapo) +
    plot_layout(axes = "collect") 

  if (!is.null(pasta_saida) && !is.null(nome_arquivo)) {
    ggsave(
      filename = file.path(pasta_saida, nome_arquivo),
      plot     = climatologia,
      width    = 14,
      height   = 8,
      dpi      = 300,
      bg       = "white"
    )
  }
  
  return(climatologia)
}

# ==============================================================================
# 9. DIAGNÓSTICO ESPACIAL UNIFICADO: GRADE PLU + GRADE GRACE (2 PAINÉIS)
# ==============================================================================
gerar_mapa_grades_plu_grace <- function(bacia,
                                        sf_grid_interpolado,
                                        pontos_na_bacia,
                                        grid_poligonos_utm,
                                        intersecao_grade,
                                        cod_bacia,
                                        pasta_saida) {
  
  f_mapa_duplo <- file.path(pasta_saida, "diagnostico_grades_plu_grace.png")
  png(f_mapa_duplo, width = 3200, height = 1650, res = 300)
  
  # 1 linha, 2 colunas | Margem inferior (5.5) para acomodar as legendas abaixo sem cobrir a bacia
  par(mfrow = c(1, 2), mar = c(5.5, 3.5, 1.5, 1.5))
  
  bbox <- st_bbox(bacia)
  xlim <- c(bbox["xmin"] - 0.35, bbox["xmax"] + 0.35)
  ylim <- c(bbox["ymin"] - 0.25, bbox["ymax"] + 0.25)
  
  # ----------------------------------------------------------------------------
  # PAINEL A (ESQUERDA): PONTOS DE PRECIPITAÇÃO
  # ----------------------------------------------------------------------------
  plot(
    st_geometry(bacia),
    col    = "gray95",
    border = "black",
    lwd    = 2,
    xlim   = xlim,
    ylim   = ylim,
    axes   = TRUE
  )
  plot(st_geometry(sf_grid_interpolado), col = "grey65", pch = 20, cex = 0.6, add = TRUE)
  plot(st_geometry(bacia), col = NA, border = "black", lwd = 2, add = TRUE)
  plot(st_geometry(pontos_na_bacia), col = "red", pch = 19, cex = 0.8, add = TRUE)
  
  legend(
    "bottom",
    inset  = c(0, -0.26),
    xpd    = TRUE,
    ncol   = 2,
    legend = c("Limite da Bacia", "Grid Geral", paste0("Grid na Bacia (n = ", nrow(pontos_na_bacia), ")")),
    col    = c("black", "grey65", "red"),
    pch    = c(NA, 20, 19),
    pt.cex = 1.1,
    lty    = c(1, NA, NA),
    lwd    = c(2, NA, NA),
    bty    = "n",
    cex    = 0.85
  )
  
  # ----------------------------------------------------------------------------
  # PAINEL B (DIREITA): CÉLULAS GRACE
  # ----------------------------------------------------------------------------
  plot(
    st_geometry(bacia),
    col    = "gray95",
    border = "black",
    lwd    = 2,
    xlim   = xlim,
    ylim   = ylim,
    axes   = TRUE
  )
  plot(st_geometry(st_transform(grid_poligonos_utm, 4326)), border = "gray75", lty = "dotted", add = TRUE)
  plot(st_geometry(st_transform(intersecao_grade, 4326)), col = rgb(0.2, 0.4, 0.8, 0.35), border = "blue", add = TRUE)
  plot(st_geometry(bacia), col = NA, border = "black", lwd = 2, add = TRUE)
  
  legend(
    "bottom",
    inset  = c(0, -0.26),
    xpd    = TRUE,
    ncol   = 2,
    legend = c("Limite da Bacia", "Grade Completa", paste0("Células na Bacia (n = ", nrow(intersecao_grade), ")")),
    col    = c("black", "gray75", "blue"),
    pch    = c(NA, NA, 15),
    pt.cex = 1.4,
    lty    = c(1, 3, NA),
    lwd    = c(2, 1, NA),
    bty    = "n",
    cex    = 0.85
  )
  
  dev.off()
  message("[Plots] Mapa unificado de grades salvo em: ", f_mapa_duplo)
}


# ==============================================================================
# 9. BOXPLOT CLIMATOLOGIA SAZONAL
# ==============================================================================
gerar_boxplot_climatologia_sazonal <- function(dados,
                                               col_estacao = "Estacao",
                                               col_ds = "grace",
                                               col_inc_p = "incerteza_plu",
                                               col_inc_q = "incerteza_flu",
                                               col_inc_ds = "incerteza_dS",
                                               col_inc_e = "incerteza_evapo",
                                               pasta_saida = NULL,
                                               nome_arquivo = "climatologia_sazonal_boxplots.png") {
  
  # Garante que funcione tanto se vier "Verão" quanto "Verão (DJF)"
  df_clim <- dados %>%
    mutate(
      estacao_limpa = trimws(sub("\\s*\\(.*\\)$", "", as.character(.data[[col_estacao]]))),
      estacao_fator = factor(
        estacao_limpa,
        levels = c("Verão", "Outono", "Inverno", "Primavera"),
        labels = c("Verão (DJF)", "Outono (MAM)", "Inverno (JJA)", "Primavera (SON)")
      )
    )
  
  criar_boxplot <- function(var_y, var_inc, cor, rotulo_y, eixo_x_visivel = FALSE) {
    tem_inc <- !is.null(var_inc) && (var_inc %in% names(df_clim))
    
    p <- ggplot(df_clim, aes(x = estacao_fator, y = .data[[var_y]])) +
      geom_boxplot(fill = cor, alpha = 0.65, outlier.size = 0.6, width = 0.45)
    
    # Sobrepõe a incerteza sazonal mediana (±1σ) centrada na mediana, igual ao mensal
    if (tem_inc) {
      resumo_est <- df_clim %>%
        group_by(estacao_fator) %>%
        summarise(
          mediana_val = median(.data[[var_y]], na.rm = TRUE),
          mediana_inc = median(.data[[var_inc]], na.rm = TRUE),
          .groups     = "drop"
        )
      
      p <- p +
        geom_errorbar(
          data        = resumo_est,
          aes(x = estacao_fator, y = mediana_val, ymin = mediana_val - mediana_inc, ymax = mediana_val + mediana_inc),
          inherit.aes = FALSE,
          width       = 0.12,
          linewidth   = 0.75,
          color       = "gray15"
        )
    }
    
    if (var_y %in% c(col_ds, "evapo")) {
      p <- p + geom_hline(yintercept = 0, linetype = "dashed", color = "gray45", linewidth = 0.4)
    }
    
    p <- p +
      labs(y = rotulo_y, x = if (eixo_x_visivel) "Estação do Ano" else NULL) +
      theme_minimal()
    
    if (!eixo_x_visivel) {
      p <- p + theme(axis.text.x = element_blank(), axis.ticks.x = element_blank())
    }
    return(p)
  }
  
  b_plu   <- criar_boxplot("plu_med", col_inc_p,  "#2980b9", "P (mm/estação)")
  b_flu   <- criar_boxplot("exut",   col_inc_q,  "#27ae60", "Q (mm/estação)")
  b_grace <- criar_boxplot(col_ds,    col_inc_ds, "#8e44ad", "ΔS (mm/estação)")
  b_evapo <- criar_boxplot("evapo",   col_inc_e,  "#e67e22", "ET (mm/estação)", eixo_x_visivel = TRUE)
  
  climatologia <- (b_plu / b_flu / b_grace / b_evapo) +
    plot_layout(axes = "collect")
  
  if (!is.null(pasta_saida) && !is.null(nome_arquivo)) {
    ggsave(
      filename = file.path(pasta_saida, nome_arquivo),
      plot     = climatologia,
      width    = 14,
      height   = 8,
      dpi      = 300,
      bg       = "white"
    )
  }
  
  return(climatologia)
}
# ==============================================================================
# 9. GRÁFICO DIÁRIO ÚNICO: VAZÃO (EIXO ESQUERDO) + CHUVA INVERTIDA (EIXO DIREITO)
# ==============================================================================
gerar_grafico_chuva_vazao_diario <- function(dados,
                                             col_data = "Data",
                                             col_p = "plu_med",
                                             col_q = "exut",
                                             pasta_saida = NULL,
                                             nome_arquivo = "chuva_vazao_diario.png") {
  
  # 1. Constrói faixas verticais alternadas por ano
  datas_vec <- as.Date(dados[[col_data]])
  ano_min   <- year(min(datas_vec, na.rm = TRUE))
  ano_max   <- year(max(datas_vec, na.rm = TRUE))
  anos_seq  <- seq(ano_min, ano_max)
  
  faixas_anos <- data.frame(
    xmin = make_date(anos_seq, 1, 1),
    xmax = make_date(anos_seq + 1L, 1, 1),
    par  = anos_seq %% 2 == 0
  ) %>%
    filter(par)
  
  limites_x <- c(min(datas_vec, na.rm = TRUE), max(datas_vec, na.rm = TRUE))
  quebras_x <- seq(make_date(ano_min, 1, 1), make_date(ano_max + 1L, 1, 1), by = "1 year")
  
  # 2. Calcula limites e fator de escala para a chuva descer do topo (eixo direito)
  min_q <- min(0, min(dados[[col_q]], na.rm = TRUE))
  max_q <- max(dados[[col_q]], na.rm = TRUE)
  max_p <- max(dados[[col_p]], na.rm = TRUE)
  
  # Teto do gráfico ligeiramente acima do pico de vazão para separar visualmente chuva e vazão
  y_topo   <- max_q * 1.15
  y_base   <- min_q * 1.05
  amplitude_y <- y_topo - y_base
  
  # Faz a chuva ocupar até ~45% da altura superior do gráfico sem esmagar o hidrograma
  fator_p <- (amplitude_y * 0.45) / max_p
  
  # 3. Gráfico único com dois eixos Y
  grafico_final <- ggplot(dados, aes(x = .data[[col_data]])) +
    # Faixas verticais alternadas por ano
    geom_rect(
      data        = faixas_anos,
      aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf),
      inherit.aes = FALSE,
      fill        = "gray92",
      alpha       = 0.55
    ) +
    # Chuva pendurada do topo (ymin = y_topo - P * fator, ymax = y_topo)
    geom_segment(
      aes(
        xend = .data[[col_data]],
        y    = y_topo,
        yend = y_topo - (.data[[col_p]] * fator_p)
      ),
      color     = "#2980b9",
      linewidth = 0.25,
      alpha     = 0.75
    ) +
    # Vazão diária na base
    geom_line(
      aes(y = .data[[col_q]]),
      color     = "#27ae60",
      linewidth = 0.45
    ) +
    scale_x_date(
      limits      = limites_x,
      breaks      = quebras_x,
      date_labels = "%Y",
      expand      = expansion(mult = c(0.01, 0.01))
    ) +
    scale_y_continuous(
      name   = "Vazão Específica - Q (mm/dia)",
      limits = c(y_base, y_topo),
      expand = c(0, 0),
      sec.axis = sec_axis(
        transform = ~ (y_topo - .) / fator_p,
        name      = "Precipitação - P (mm/dia)"
      )
    ) +
    labs(
      #title    = "Séries Diárias de Precipitação e Vazão Específica da Bacia",
      #subtitle = "Hidrograma (eixo esquerdo, verde) e Hietograma invertido (eixo direito, azul)",
      x        = "Data"
    ) +
    theme_minimal() +
    theme(
      #plot.title         = element_text(face = "bold", size = 14),
      axis.text.x        = element_text(angle = 45, hjust = 1),
      axis.title.y.left  = element_text(color = "#27ae60", face = "bold"),
      axis.text.y.left   = element_text(color = "#27ae60"),
      axis.title.y.right = element_text(color = "#2980b9", face = "bold"),
      axis.text.y.right  = element_text(color = "#2980b9"),
      panel.grid.minor.x = element_blank(),
      panel.grid.major.x = element_line(color = "gray85", linewidth = 0.3)
    )
  
  if (min_q < 0) {
    grafico_final <- grafico_final +
      geom_hline(yintercept = 0, linetype = "dashed", color = "gray40", linewidth = 0.4)
  }
  
  if (!is.null(pasta_saida) && !is.null(nome_arquivo)) {
    ggsave(
      filename = file.path(pasta_saida, nome_arquivo),
      plot     = grafico_final,
      width    = 12,
      height   = 6,
      dpi      = 300,
      bg       = "white"
    )
  }
  
  return(grafico_final)
}
