# Consulta o SIOP e grava cada extração em dados/ANO/AAAA-MM-DD.csv.
# Executar na pasta do projeto: source("scripts/atualizar_dados.R")
# Com --so-faltantes, consulta apenas os anos sem extração ou sem alguma coluna.

source("R/funcoes.R", encoding = "UTF-8")
httr::set_config(httr::config(connecttimeout = 30, timeout = 600))

incompleto <- function(ano) {
  extracoes <- listar_extracoes(ano)
  length(extracoes) == 0 || !extracao_completa(ler_extracao(extracoes[1]))
}
anos <- ano_atual():PRIMEIRO_ANO
recente <- anos >= ano_atual() - 1 & !"--so-faltantes" %in% commandArgs(TRUE)
anos <- anos[recente | vapply(anos, incompleto, logical(1))]

consultar_com_repeticao <- function(ano, tentativas = 2) {
  for (i in seq_len(tentativas)) {
    r <- tryCatch(calcular_execucao(consultar_siop(ano)), error = identity)
    if (!inherits(r, "error")) return(r)
  }
  r
}

# O ano atual ganha uma extração por dia. Um ano encerrado só ganha outra
# quando algum valor muda, para não acumular cópias iguais.
salvar_extracao <- function(resumo, ano) {
  agora <- Sys.time()
  anteriores <- listar_extracoes(ano)
  if (ano < ano_atual() && length(anteriores) > 0 &&
      mesmos_valores(resumo, ler_extracao(anteriores[1]))) {
    return("sem mudança")
  }
  resumo$atualizado_em <- format(agora, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  dir.create(file.path("dados", ano), recursive = TRUE, showWarnings = FALSE)
  utils::write.csv(resumo, file.path("dados", ano, paste0(data_brasilia(agora), ".csv")),
                   row.names = FALSE, fileEncoding = "UTF-8")
  "atualizado"
}

falhas <- character()
seguidas <- 0
for (ano in anos) {
  r <- consultar_com_repeticao(ano)
  if (!inherits(r, "error")) {
    message(ano, ": ", salvar_extracao(r, ano))
    seguidas <- 0
  } else if (grepl("não retornou dados|Não há dados", conditionMessage(r)) &&
             length(listar_extracoes(ano)) == 0) {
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
# No início do ano, o SIOP pode ainda não ter o novo exercício. Se o ano anterior
# foi consultado normalmente, isso não é tratado como falha.
novo <- ano_atual()
if (identical(as.integer(falhas), novo) && length(listar_extracoes(novo)) == 0 &&
    (novo - 1L) %in% anos) {
  message(novo, ": ainda sem dados; nova tentativa na próxima consulta.")
  falhas <- character()
}
if (length(falhas) > 0) {
  stop("Não foi possível atualizar: ", paste(falhas, collapse = ", "), call. = FALSE)
}
# Indica à rotina do GitHub que a consulta do dia já foi feita, mesmo sem mudanças
if (!"--so-faltantes" %in% commandArgs(TRUE)) {
  writeLines(data_brasilia(Sys.time()), "dados/ultima_consulta.txt")
}
