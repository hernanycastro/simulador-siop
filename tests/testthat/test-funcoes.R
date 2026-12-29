source(file.path("..", "..", "R", "funcoes.R"), encoding = "UTF-8")

# Valores fictícios, usados somente nos testes
linha <- function(acao, po, desc, dot, emp, liq, pago, sub = "0001") {
  data.frame(Acao_cod = acao, Acao_desc = paste("Ação", acao), Subtitulo_cod = sub, PlanoOrcamentario_cod = po,
             PlanoOrcamentario_desc = desc, Fonte_cod = "1000", Fonte_desc = "Fonte 1000", ploa = dot / 2, loa = dot, loa_mais_credito = dot,
             empenhado = emp, liquidado = liq, pago = pago)
}
PCD <- "Benefício de Prestação Continuada à Pessoa com Deficiência"
IDOSO <- "Benefício de Prestação Continuada à Pessoa Idosa"
dados <- rbind(
  linha("00IN", "0001", PCD, 600, 500, 400, 300),
  linha("00IN", "0001", PCD, 400, 400, 400, 400),
  linha("00H5", "0001", IDOSO, 1000, 900, 800, 700),
  linha("00H5", "0002", "Renda Mensal Vitalícia à Pessoa Idosa", 100, 130, 50, 50),
  linha("2583", "0000", "Processamento de Dados do BPC", 0, 0, 0, 0),
  linha("9999", "0001", "Outra ação", 1e6, 1e6, 1e6, 1e6),
  linha("00H5", "0001", IDOSO, 1e6, 1e6, 1e6, 1e6, sub = "0002")
)

test_that("o ano é validado", {
  expect_equal(validar_ano("2024"), 2024L)
  for (x in list("abc", 2012, ano_atual() + 1, 2024.5, NA, NULL)) {
    expect_error(validar_ano(x), "Informe um ano")
  }
})

test_that("o programa acompanha o PPA", {
  expect_equal(programa_do_ano(2019), "2037")
  expect_equal(programa_do_ano(2023), "5031")
  expect_equal(programa_do_ano(2026), "5131")
  expect_true(programa_do_ano(2028))
})

test_that("filtra, soma e calcula percentuais", {
  r <- calcular_execucao(dados)
  expect_equal(nrow(r), 4)
  pcd <- r[r$PlanoOrcamentario_desc == PCD, ]
  expect_equal(pcd$total_ploa, 500)
  expect_equal(pcd$total_loa_mais_credito, 1000)
  expect_equal(names(tabela_exibicao(r))[1:6],
               c("Ação", "PO", "Fonte", "Plano Orçamentário", "PLOA", "LOA"))
  expect_equal(pcd$perc_empenhado_dotacao, 90)
  expect_equal(pcd$perc_pago_dotacao, 70)
  expect_equal(r$perc_pago_dotacao[r$PlanoOrcamentario_cod == "0000"], 0)
})

test_that("avisa quando não há dados do BPC", {
  expect_error(calcular_execucao(dados[6, ]), "Não há dados")
})

test_that("o gráfico soma por ação, omite ações zeradas e comporta mais de 110%", {
  r <- calcular_execucao(dados)
  g <- dados_grafico(r)
  expect_equal(unique(g$Acao), c("00H5\nBPC/RMV Idoso", "00IN\nBPC/RMV PCD"))
  expect_equal(g$Percentual[g$Fase == "Pago"], c(750 / 1100 * 100, 70))
  expect_no_warning(ggplot2::ggplot_build(criar_grafico(r, 2024)))
})

test_that("valores aparecem no formato brasileiro", {
  expect_equal(formatar_reais(1234567.8), "R$ 1.234.567,80")
})

test_that("os quadros separam obrigatórias e discricionárias", {
  q <- quadros(calcular_execucao(rbind(dados, linha("2589", "0002", "Gestão", 50, 0, 0, 0))))
  expect_equal(q[[1]]$valor, "R$ 2.100,00")
  expect_equal(vapply(q[[1]]$acoes, `[[`, "", "valor"), c("R$ 1.100,00", "R$ 1.000,00"))
  expect_equal(q[[2]]$valor, "R$ 50,00")
  expect_null(q[[1]]$variacao)
})

test_that("os quadros mostram a variação desde a extração anterior", {
  antes <- calcular_execucao(dados)
  agora <- antes
  agora$total_loa_mais_credito[agora$Acao_cod == "00IN"] <- 1500
  q <- quadros(agora, list(data = "2026-12-28", resumo = antes))
  expect_equal(q[[1]]$variacao, "+ R$ 500,00 desde 28/12/2026")
  expect_equal(q[[1]]$acoes[[1]]$variacao, "Sem mudança desde 28/12/2026")
  q <- quadros(antes, list(data = "2026-12-28", resumo = agora))
  expect_equal(q[[1]]$acoes[[2]]$variacao, "\u2212 R$ 500,00 desde 28/12/2026")
})

test_that("a extração anterior é a última completa antes da data", {
  pasta <- tempfile()
  dir.create(file.path(pasta, "dados", "2026"), recursive = TRUE)
  anterior <- setwd(pasta)
  on.exit(setwd(anterior))
  r <- cbind(calcular_execucao(dados), atualizado_em = "x")
  gravar <- function(x, data) {
    utils::write.csv(x, file.path("dados", "2026", paste0(data, ".csv")), row.names = FALSE)
  }
  gravar(r, "2026-12-26")
  gravar(r["Acao_cod"], "2026-12-27") # incompleta
  gravar(r, "2026-12-28")
  expect_equal(extracao_anterior(2026, "2026-12-28")$data, "2026-12-26")
  expect_equal(extracao_anterior(2026, "2026-12-29")$data, "2026-12-28")
  expect_null(extracao_anterior(2026, "2026-12-26"))
})

test_that("a tabela sem fonte soma as fontes e recalcula os percentuais", {
  outra <- dados[1, ]
  outra$Fonte_cod <- "3000"
  por_fonte <- calcular_execucao(rbind(dados, outra))
  por_po <- somar_fontes(por_fonte)
  expect_equal(nrow(por_fonte), 5)
  expect_equal(nrow(por_po), 4)
  expect_equal(sum(por_po$total_pago), sum(por_fonte$total_pago))
  pcd <- por_po[por_po$PlanoOrcamentario_desc == PCD, ]
  expect_equal(pcd$perc_pago_dotacao, 1000 / 1600 * 100)
  expect_false("Fonte" %in% names(tabela_exibicao(por_po)))
})

test_that("extrações iguais são reconhecidas depois de gravadas e lidas", {
  r <- calcular_execucao(dados)
  arquivo <- tempfile(fileext = ".csv")
  utils::write.csv(cbind(r, atualizado_em = "2026-12-29T13:00:00Z"), arquivo,
                   row.names = FALSE, fileEncoding = "UTF-8")
  lida <- ler_extracao(arquivo)
  expect_true(extracao_completa(lida))
  expect_true(mesmos_valores(r, lida))
  r$total_pago[1] <- r$total_pago[1] + 1
  expect_false(mesmos_valores(r, lida))
})

test_that("a data da extração segue o horário de Brasília", {
  expect_equal(data_brasilia(as.POSIXct("2027-01-01 02:00", tz = "UTC")), "2026-12-31")
})

test_that("o seletor lista cada fonte uma vez", {
  outra <- dados[1, ]
  outra$Fonte_cod <- "0100"
  outra$Fonte_desc <- "Outra"
  fontes <- listar_fontes(calcular_execucao(rbind(dados, outra)))
  expect_equal(unname(fontes), c("0100", "1000"))
  expect_equal(names(fontes)[1], "0100 - Outra")
})
