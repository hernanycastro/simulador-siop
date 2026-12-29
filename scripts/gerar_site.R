# Monta o site em _site/ a partir dos CSVs de dados/. Não acessa o SIOP.

source("R/funcoes.R", encoding = "UTF-8")
arquivos <- sort(list.files("dados", "^[0-9]{4}\\.csv$", full.names = TRUE), decreasing = TRUE)
if (length(arquivos) == 0) stop("Não há dados em dados/. Rode scripts/atualizar_dados.R.")

unlink("_site", recursive = TRUE)
dir.create("_site/arquivos", recursive = TRUE)
file.copy("site/index.html", "_site/index.html")

versao <- as.integer(Sys.time()) # muda a cada publicação

anos <- lapply(arquivos, function(a) {
  ano <- as.integer(sub("\\.csv$", "", basename(a)))
  resumo <- utils::read.csv(a, encoding = "UTF-8",
                            colClasses = "character")
  valores <- grep("^(total|perc)_", names(resumo))
  resumo[valores] <- lapply(resumo[valores], as.numeric)
  if (!all(c("Acao_cod", "Fonte_cod", "total_ploa") %in% names(resumo))) {
    stop("Faltam colunas em ", a, ". Rode scripts/atualizar_dados.R.", call. = FALSE)
  }
  quando <- as.POSIXct(resumo$atualizado_em[1], format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  resumo$atualizado_em <- NULL

  png <- paste0("arquivos/distribuicao_percentual_gastos_", ano, ".png")
  if (nrow(dados_grafico(resumo)) > 0) {
    ggplot2::ggsave(file.path("_site", png), criar_grafico(resumo, ano, quando),
                    width = 11, height = 5, dpi = 200, device = "png", bg = "white")
  } else {
    png <- NULL
  }

  valores <- indicadores(resumo)
  tabela <- function(titulo, dados, planilha) {
    xlsx <- paste0("arquivos/", planilha)
    writexl::write_xlsx(dados, file.path("_site", xlsx))
    t <- tabela_exibicao(dados)
    list(titulo = titulo, colunas = names(t), linhas = unname(as.matrix(t)), xlsx = xlsx)
  }
  list(
    ano = ano,
    atualizado_em = format(quando, "%d/%m/%Y às %H:%M", tz = "America/Sao_Paulo"),
    indicadores = data.frame(rotulo = names(valores),
                             valor = vapply(valores, formatar_reais, "")),
    tabelas = list(
      tabela(TITULO_PO, somar_fontes(resumo), planilha_po(ano)),
      tabela(TITULO_FONTE, resumo, planilha_fonte(ano))
    ),
    versao = versao,
    png = png
  )
})
jsonlite::write_json(anos, "_site/dados.json", auto_unbox = TRUE)
message("Site gerado com ", length(anos), " ano(s).")
