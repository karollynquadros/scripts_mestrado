#!/bin/bash

# Encerra imediatamente se algum script R der erro
set -e

# Diretório onde estão os scripts R
DIR_SCRIPTS="/mnt/externo/mestrado_note/evapotranspiration_basin/src/produto_evapo"
cd "$DIR_SCRIPTS"

# Formato: "cod_bacia|sub_bacias_define_exutoria|estacao_exutoria"
BACIAS=(
  "Alto_Iguacu|Alto_Iguacu,Medio_Iguacu|estacao_26025035_tele_flu"
  "Ivai|Ivai|estacao_64693000_conv_flu"
  "Piquiri|Piquiri|estacao_64830000_conv_flu"
  "Tibagi|Tibagi|estacao_64506000_conv_flu"
  "Medio_Iguacu|Alto_Iguacu,Medio_Iguacu,Baixo_Iguacu|estacao_65883051_conv_flu"
  "Baixo_Iguacu|Alto_Iguacu,Medio_Iguacu,Baixo_Iguacu|estacao_25345435_tele_flu"
)

echo "=================================================="
echo "Iniciando pipeline completo das bacias..."
echo "=================================================="

for item in "${BACIAS[@]}"; do
  # Extrai cada um dos 3 campos separados por "|"
  IFS='|' read -r COD_BACIA LISTA_SUB ESTACAO_EXUT <<< "$item"

  echo ""
  echo "--------------------------------------------------"
  echo ">>> Bacia: $COD_BACIA"
  echo "    Sub-bacias: $LISTA_SUB"
  echo "    Exutória:   $ESTACAO_EXUT"
  echo "--------------------------------------------------"

  # Roda todos os passos na mesma sessão do R para preservar os objetos em memória
  Rscript por_bacia.R "$COD_BACIA" "$LISTA_SUB" "$ESTACAO_EXUT"
done

echo ""
echo "=================================================="
echo "Todas as bacias foram processadas!"
echo "=================================================="

# Descomente a linha abaixo se quiser compilar o PDF complementar automaticamente ao final
# Rscript gerar_pdf_complementar.R

echo "Pipeline finalizado!"