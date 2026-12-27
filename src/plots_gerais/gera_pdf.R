# 2. Carrega os pacotes obrigatórios
library(ggplot2)
library(patchwork)
library(png)
library(grid)

# 3. Configurações de caminhos e bacias
dir_base_evapo <- "/mnt/externo/mestrado_note/evapotranspiration_basin/results/produto_evapo"
dir_saida_pdf  <- "/mnt/externo/mestrado_note/evapotranspiration_basin/results/plots_gerais"

if (!dir.exists(dir_saida_pdf)) {
  dir.create(dir_saida_pdf, recursive = TRUE)
}

arquivo_pdf_final <- file.path(dir_saida_pdf, "material_complementar_bacias.pdf")

lista_bacias <- list(
  list(cod = "Ivai",         est = "estacao_64693000_conv_flu", titulo = "Bacia Hidrográfica do Rio Ivaí"),
  list(cod = "Piquiri",      est = "estacao_64890000_conv_flu", titulo = "Bacia Hidrográfica do Rio Piquiri"),
  list(cod = "Tibagi",       est = "estacao_64506000_conv_flu", titulo = "Bacia Hidrográfica do Rio Tibagi"),
  list(cod = "Alto_Iguacu",  est = "estacao_26025035_tele_flu", titulo = "Sub-bacia do Alto Iguaçu"),
  list(cod = "Medio_Iguacu", est = "estacao_65883051_conv_flu", titulo = "Sub-bacia Incremental do Médio Iguaçu"),
  list(cod = "Baixo_Iguacu", est = "estacao_25345435_tele_flu", titulo = "Sub-bacia Incremental do Baixo Iguaçu")
)

# 4. Função auxiliar para buscar arquivo com curinga e carregar PNG
buscar_arquivo <- function(dir_bacia, sufixo) {
  arq <- list.files(dir_bacia, pattern = paste0(sufixo, "$"), full.names = TRUE)[1]
  if (is.na(arq)) arq <- file.path(dir_bacia, sufixo)
  return(arq)
}

ler_imagem_painel <- function(caminho_img, rotulo_painel = NULL) {
  if (!file.exists(caminho_img)) {
    warning("Imagem não encontrada: ", caminho_img)
    return(
      ggplot2::ggplot() +
        ggplot2::annotate("text", x = 0.5, y = 0.5,
                          label = paste("Arquivo ausente:\n", basename(caminho_img)),
                          color = "red3", size = 3.8) +
        ggplot2::theme_void() +
        ggplot2::theme(panel.border = ggplot2::element_rect(color = "gray80", fill = "gray98"))
    )
  }
  
  img <- png::readPNG(caminho_img)
  g   <- grid::rasterGrob(img, interpolate = FALSE)
  rm(img)
  
  p <- ggplot2::ggplot() +
    ggplot2::annotation_custom(g, xmin = -Inf, xmax = Inf, ymin = -Inf, ymax = Inf) +
    ggplot2::theme_void() +
    ggplot2::theme(plot.margin = ggplot2::margin(t = 3, r = 4, b = 3, l = 4))
  
  if (!is.null(rotulo_painel)) {
    p <- p + ggplot2::labs(title = rotulo_painel) +
      ggplot2::theme(plot.title = ggplot2::element_text(size = 8.8, face = "bold", color = "gray20", hjust = 0))
  }
  
  return(p)
}

# 5. Gera o PDF multipágina em formato A4 RETRATO (8.27 x 11.69 polegadas)
grDevices::pdf(file = arquivo_pdf_final, width = 8.27, height = 11.69, onefile = TRUE)

for (i in seq_along(lista_bacias)) {
  bacia_info <- lista_bacias[[i]]
  cod_bacia  <- bacia_info$cod
  titulo_sec <- bacia_info$titulo
  dir_bacia  <- file.path(dir_base_evapo, cod_bacia)
  
  message(sprintf("[%d/%d] Montando páginas para: %s", i, length(lista_bacias), cod_bacia))
  
  arq_mapa  <- buscar_arquivo(dir_bacia, "mapa_bacia_completo\\.png")
  arq_grade <- buscar_arquivo(dir_bacia, "diagnostico_grades_plu_grace\\.png")
  
  # ----------------------------------------------------------------------------
  # PÁGINA 1 (RETRATO): Mapa em cima + Série Diária (Chuva/Vazão) embaixo
  # ----------------------------------------------------------------------------
  p1_mapa   <- ler_imagem_painel(
    arq_mapa,
    "(a) Localização, delimitação topográfica e disponibilidade das estações fluviométricas"
  )
  p1_diario <- ler_imagem_painel(
    file.path(dir_bacia, "chuva_vazao_diario.png"),
    "(b) Séries diárias de vazão específica observada/consistida (eixo esquerdo) e precipitação média (eixo direito)"
  )
  
  pag1 <- (p1_mapa / p1_diario) +
    patchwork::plot_layout(heights = c(1.25, 1)) +
    patchwork::plot_annotation(
      title    = titulo_sec,
      subtitle = "Caracterização Fisiográfica e Dinâmica Hidrometeorológica Diária (1/3)",
      theme    = ggplot2::theme(
        plot.title    = ggplot2::element_text(face = "bold", size = 13.5, color = "gray10"),
        plot.subtitle = ggplot2::element_text(size = 10, color = "gray35", margin = ggplot2::margin(b = 6))
      )
    )
  print(pag1)
  rm(p1_mapa, p1_diario, pag1); gc()
  
  # ----------------------------------------------------------------------------
  # PÁGINA 2 (RETRATO): Diagnóstico de Grades + Balanço Mensal + Climatologia Mensal
  # ----------------------------------------------------------------------------
  p2_grade  <- ler_imagem_painel(
    arq_grade,
    "(a) Discretização espacial das grades de precipitação (esquerda) e células GRACE downscaled (direita)"
  )
  p2_mensal <- ler_imagem_painel(
    file.path(dir_bacia, "balanco_mensal_sem_correcao.png"),
    expression(bold("(b) Série mensal do balanço hídrico (E = P - Q - " * Delta * "S) com faixa sombreada de incerteza propagada (" * "" +- 1 * sigma * ")"))
  )
  p2_clim_m <- ler_imagem_painel(
    file.path(dir_bacia, "climatologia_mensal_boxplots.png"),
    expression(bold("(c) Climatologia mensal: variabilidade interanual (boxplots) e incerteza mensal mediana (" * "" +- 1 * sigma * ", barras verticais)"))
  )
    
  pag2 <- (p2_grade / p2_mensal / p2_clim_m) +
    patchwork::plot_layout(heights = c(0.85, 1.35, 1.05)) +
    patchwork::plot_annotation(
      title    = titulo_sec,
      subtitle = "Diagnóstico Espacial e Componentes do Balanço Hídrico na Escala Mensal (2/3)",
      theme    = ggplot2::theme(
        plot.title    = ggplot2::element_text(face = "bold", size = 13.5, color = "gray10"),
        plot.subtitle = ggplot2::element_text(size = 10, color = "gray35", margin = ggplot2::margin(b = 6))
      )
    )
  print(pag2)
  rm(p2_grade, p2_mensal, p2_clim_m, pag2); gc()
  
  # ----------------------------------------------------------------------------
  # PÁGINA 3 (RETRATO): Balanço Sazonal + Climatologia Sazonal + Balanço Anual
  # ----------------------------------------------------------------------------
  p3_sazonal <- ler_imagem_painel(
    file.path(dir_bacia, "balanco_sazonal.png"),
    expression(bold("(a) Série sazonal do balanço hídrico com faixa sombreada de incerteza propagada (" * "" +- 1 * sigma * ")"))
  )
  p3_clim_s  <- ler_imagem_painel(
    file.path(dir_bacia, "climatologia_sazonal_boxplots.png"),
    expression(bold("(b) Climatologia sazonal: variabilidade interanual (boxplots) e incerteza sazonal mediana (" * "" +- 1 * sigma * ", barras verticais)"))
  )
  p3_anual   <- ler_imagem_painel(
    file.path(dir_bacia, "balanco_anual.png"),
    expression(bold("(c) Série anual do balanço hídrico com faixa sombreada de incerteza propagada (" * "" +- 1 * sigma * ")"))
  )
  
  pag3 <- (p3_sazonal / p3_clim_s / p3_anual) +
    patchwork::plot_layout(heights = c(1.2, 0.95, 1.15)) +
    patchwork::plot_annotation(
      title    = titulo_sec,
      subtitle = "Agregação Sazonal e Variabilidade Interanual do Balanço Hídrico (3/3)",
      theme    = ggplot2::theme(
        plot.title    = ggplot2::element_text(face = "bold", size = 13.5, color = "gray10"),
        plot.subtitle = ggplot2::element_text(size = 10, color = "gray35", margin = ggplot2::margin(b = 6))
      )
    )
  print(pag3)
  rm(p3_sazonal, p3_clim_s, p3_anual, pag3); gc()
}

dev.off()
message("PDF complementar (A4 Retrato) gerado com sucesso em: ", arquivo_pdf_final)