# Consulta o SIOP e grava um CSV por ano em dados/.
# Executar na pasta do projeto: source("scripts/atualizar_dados.R")
# Com --so-faltantes, consulta apenas os anos sem arquivo ou sem alguma coluna.

source("R/funcoes.R", encoding = "UTF-8")
dir.create("dados", showWarnings = FALSE)
httr::set_config(httr::config(connecttimeout = 30, timeout = 600))

arquivo <- function(ano) file.path("dados", paste0(ano, ".csv"))
anos <- ano_atual():PRIMEIRO_ANO
incompleto <- function(ano) {
  !file.exists(arquivo(ano)) ||
    !all(c("Acao_cod", "Fonte_cod", "total_ploa") %in% names(utils::read.csv(arquivo(ano), nrows = 1)))
}
recente <- anos >= ano_atual() - 1 & !"--so-faltantes" %in% commandArgs(TRUE)
anos <- anos[recente | vapply(anos, incompleto, logical(1))]

consultar_com_repeticao <- function(ano, tentativas = 2) {
  for (i in seq_len(tentativas)) {
    r <- tryCatch(calcular_execucao(consultar_siop(ano)), error = identity)
    if (!inherits(r, "error")) return(r)
  }
  r
}

falhas <- character()
seguidas <- 0
for (ano in anos) {
  r <- consultar_com_repeticao(ano)
  if (!inherits(r, "error")) {
    r$atualizado_em <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
    utils::write.csv(r, arquivo(ano), row.names = FALSE, fileEncoding = "UTF-8")
    message(ano, ": atualizado")
    seguidas <- 0
  } else if (grepl("não retornou dados|Não há dados", conditionMessage(r)) &&
             !file.exists(arquivo(ano))) {
    # Normal, por exemplo, no início do ano
    message(ano, ": sem dados no SIOP")
    seguidas <- 0
  } else {
    message(ano, ": falha - ", conditionMessage(r))
    falhas <- c(falhas, ano)
    seguidas <- seguidas + 1
    if (seguidas == 2) {
      message("Duas falhas seguidas; consulta interrompida.")
      break
    }
  }
}
if (length(falhas) > 0) {
  stop("Não foi possível atualizar: ", paste(falhas, collapse = ", "), call. = FALSE)
}
