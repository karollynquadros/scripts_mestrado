# Arquivo: rodar_bacia.R
args_cli <- commandArgs(trailingOnly = TRUE)

if (length(args_cli) < 3) {
  stop("Uso esperado: Rscript rodar_bacia.R <COD_BACIA> <LISTA_SUB> <ESTACAO_EXUT>")
}

cod_bacia_cli    <- args_cli[1]
sub_bacias_cli   <- trimws(unlist(strsplit(args_cli[2], ",")))
estacao_exut_cli <- args_cli[3]

modo_orquestrado <- TRUE
env_bacia        <- environment()

message("[1/4] Executando define_exutoria.R...")
#args <- list(cod_bacia_cli, sub_bacias_cli)
#source("define_exutoria.R", local = env_bacia)

message("[2/4] Executando define_grace.R...")
#args <- list(cod_bacia_cli, estacao_exut_cli)
#source("define_grace.R", local = env_bacia)

message("[3/4] Executando define_plu.R...")
#args <- list(cod_bacia_cli, estacao_exut_cli)
#source("define_plu.R", local = env_bacia)

message("[4/4] Executando calcula_evapo.R...")
args <- list(cod_bacia_cli, estacao_exut_cli)
source("calcula_evapo.R", local = env_bacia)

# Limpa a RAM antes da próxima bacia
rm(list = ls())
gc()