# Monta o site em _site/ a partir das extrações de dados/. Não acessa o SIOP.
# Extrações já montadas em _site/arquivos são aproveitadas. Se mudar o código,
# apague _site/ antes de rodar no seu computador (no GitHub isso é automático).

source("R/funcoes.R", encoding = "UTF-8")
dir.create("_site/arquivos", recursive = TRUE, showWarnings = FALSE)
file.copy("site/index.html", "_site/index.html", overwrite = TRUE)

montar_extracao <- function(resumo, ano, data, destino) {
  momento <- resumo$atualizado_em[1]
  quando <- as.POSIXct(momento, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  resumo$atualizado_em <- NULL

  png <- NULL
  if (nrow(dados_grafico(resumo)) > 0) {
    png <- file.path("arquivos", nome_grafico(ano, data))
    ggplot2::ggsave(file.path("_site", png), criar_grafico(resumo, ano, quando),
                    width = 11, height = 5, dpi = 200, device = "png", bg = "white")
  }

  tabela <- function(titulo, dados, planilha) {
    xlsx <- file.path("arquivos", planilha)
    writexl::write_xlsx(dados, file.path("_site", xlsx))
    t <- tabela_exibicao(dados)
    list(titulo = titulo, colunas = names(t), linhas = unname(as.matrix(t)), xlsx = xlsx)
  }
  fontes <- listar_fontes(resumo)
  jsonlite::write_json(list(
    ano = ano,
    momento = momento,
    atualizado_em = format(quando, "%d/%m/%Y às %H:%M", tz = "America/Sao_Paulo"),
    quadros = quadros(resumo, extracao_anterior(ano, data)),
    tabelas = list(
      tabela(TITULO_PO, somar_fontes(resumo), planilha_po(ano, data)),
      c(tabela(TITULO_FONTE, resumo, planilha_fonte(ano, data)),
        list(fontes = data.frame(codigo = unname(fontes), nome = names(fontes))))
    ),
    png = png
  ), destino, auto_unbox = TRUE, null = "null")
}

novas <- 0
indice <- list()
anos <- sort(list.files("dados", "^\\d{4}$"), decreasing = TRUE)
for (ano in as.integer(anos)) {
  datas <- character()
  for (arquivo in listar_extracoes(ano)) {
    resumo <- ler_extracao(arquivo)
    if (!extracao_completa(resumo)) {
      message("Ignorada, faltam colunas: ", arquivo)
      next
    }
    data <- sub("\\.csv$", "", basename(arquivo))
    destino <- file.path("_site/arquivos", paste0(ano, "_", data, ".json"))
    pronta <- file.exists(destino) &&
      identical(jsonlite::read_json(destino)$momento, resumo$atualizado_em[1])
    if (!pronta) {
      montar_extracao(resumo, ano, data, destino)
      novas <- novas + 1
    }
    datas <- c(datas, data)
  }
  if (length(datas) > 0) {
    indice[[length(indice) + 1]] <- list(ano = ano, datas = I(datas))
  }
}
if (length(indice) == 0) stop("Não há dados em dados/. Rode scripts/atualizar_dados.R.")

# A versão muda a cada publicação, para o navegador não usar arquivos antigos
consulta <- "dados/ultima_consulta.txt"
jsonlite::write_json(list(versao = as.integer(Sys.time()),
                          consultado_em = if (file.exists(consulta)) readLines(consulta)[1],
                          anos = indice),
                     "_site/indice.json", auto_unbox = TRUE, null = "null")
message("Site gerado com ", length(indice), " ano(s); extrações montadas agora: ", novas)
