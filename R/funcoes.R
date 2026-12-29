# Consulta ao SIOP e cálculo da execução orçamentária das ações da SNBA.
# O Shiny carrega automaticamente os arquivos da pasta R/.

TITULO    <- "Acompanhamento da Execução Orçamentária"
SUBTITULO <- "Despesas obrigatórias (00H5, 00IN e 00TZ) e discricionárias (2583 e 2589) sob gestão da SNBA"

# ---- Parâmetros fixos (iguais aos do script original) ------------------------
ORGAO        <- "55000"
UO_FNAS      <- "55901"
OBRIGATORIAS    <- c("00H5", "00IN", "00TZ")
DISCRICIONARIAS <- c("2583", "2589")
ACOES           <- c(OBRIGATORIAS, DISCRICIONARIAS)
SUBTITULOS   <- c("0001")
PLANOS       <- c("0000", "0001", "0002")
PRIMEIRO_ANO <- 2015L # em 2013 e 2014 as ações acima não têm a execução do BPC

# TRUE, como no script original: não valida o certificado do SIOP.
# Com FALSE, o orcamentoBR usa o certificado que acompanha o pacote.
IGNORAR_CERTIFICADO <- TRUE

# O código do programa muda a cada PPA. TRUE = todos os programas; nesse caso
# a seleção é feita apenas pelas ações.
programa_do_ano <- function(ano) {
  if (ano >= 2024 && ano <= 2027) return("5131")
  if (ano >= 2020 && ano <= 2023) return("5031")
  if (ano >= 2012 && ano <= 2019) return("2037")
  TRUE
}

ano_atual <- function() as.integer(format(Sys.Date(), "%Y"))

validar_ano <- function(ano) {
  ano <- suppressWarnings(as.numeric(ano))
  if (length(ano) != 1 || is.na(ano) || ano != round(ano) ||
      ano < PRIMEIRO_ANO || ano > ano_atual()) {
    stop(sprintf("Informe um ano entre %d e %d.", PRIMEIRO_ANO, ano_atual()),
         call. = FALSE)
  }
  as.integer(ano)
}

# ---- Consulta ----------------------------------------------------------------
consultar_siop <- function(ano) {
  ano <- validar_ano(ano)
  dados <- orcamentoBR::despesaDetalhada(
    exercicio = ano,
    Orgao = ORGAO,
    UO = UO_FNAS,
    Funcao = TRUE,
    Subfuncao = TRUE,
    Programa = programa_do_ano(ano),
    Acao = TRUE,
    PlanoOrcamentario = TRUE,
    Subtitulo = TRUE,
    CategoriaEconomica = TRUE,
    GND = TRUE,
    ModalidadeAplicacao = TRUE,
    ElementoDespesa = TRUE,
    Fonte = TRUE,
    ResultadoPrimario = TRUE,
    valorPLOA = TRUE,
    valorLOA = TRUE,
    valorLOAmaisCredito = TRUE,
    valorEmpenhado = TRUE,
    valorLiquidado = TRUE,
    valorPago = TRUE,
    ignoreSecureCertificate = IGNORAR_CERTIFICADO
  )
  if (is.null(dados) || nrow(dados) == 0) {
    stop(sprintf("O SIOP não retornou dados para %d.", ano), call. = FALSE)
  }
  dados
}

# ---- Cálculos ----------------------------------------------------------------
percentual <- function(valor, dotacao) {
  ifelse(dotacao != 0, valor / dotacao * 100, 0)
}

adicionar_percentuais <- function(resumo) {
  dplyr::mutate(
    resumo,
    perc_empenhado_dotacao = percentual(total_empenhado, total_loa_mais_credito),
    perc_liquidado_dotacao = percentual(total_liquidado, total_loa_mais_credito),
    perc_pago_dotacao = percentual(total_pago, total_loa_mais_credito)
  )
}

# Uma linha por ação, Plano Orçamentário e fonte
calcular_execucao <- function(dados) {
  resumo <- dados |>
    dplyr::filter(
      Acao_cod %in% ACOES,
      Subtitulo_cod %in% SUBTITULOS,
      PlanoOrcamentario_cod %in% PLANOS
    ) |>
    dplyr::group_by(
      Acao_cod, Acao_desc, PlanoOrcamentario_cod, PlanoOrcamentario_desc,
      Fonte_cod, Fonte_desc
    ) |>
    dplyr::summarise(
      total_ploa = sum(ploa, na.rm = TRUE),
      total_loa = sum(loa, na.rm = TRUE),
      total_loa_mais_credito = sum(loa_mais_credito, na.rm = TRUE),
      total_empenhado = sum(empenhado, na.rm = TRUE),
      total_liquidado = sum(liquidado, na.rm = TRUE),
      total_pago = sum(pago, na.rm = TRUE),
      .groups = "drop"
    ) |>
    adicionar_percentuais()
  if (nrow(resumo) == 0) {
    stop("Não há dados das ações da SNBA para o ano informado.", call. = FALSE)
  }
  resumo
}

# Soma as fontes: uma linha por ação e Plano Orçamentário
somar_fontes <- function(resumo) {
  resumo |>
    dplyr::group_by(Acao_cod, Acao_desc, PlanoOrcamentario_cod, PlanoOrcamentario_desc) |>
    dplyr::summarise(dplyr::across(dplyr::starts_with("total_"), sum), .groups = "drop") |>
    adicionar_percentuais()
}

# Fontes presentes, para o seletor: nomes = "código - descrição", valores = código
listar_fontes <- function(resumo) {
  fontes <- unique(resumo[c("Fonte_cod", "Fonte_desc")])
  fontes <- fontes[order(fontes$Fonte_cod), ]
  fontes <- fontes[!duplicated(fontes$Fonte_cod), ]
  stats::setNames(fontes$Fonte_cod, paste(fontes$Fonte_cod, "-", fontes$Fonte_desc))
}

# Nome curto de cada ação, para os quadros e o gráfico
nome_acao <- function(codigo) {
  nomes <- c("00H5" = "BPC/RMV Idoso", "00IN" = "BPC/RMV PCD", "00TZ" = "Auxílio-Inclusão",
             "2583" = "Processamento de dados", "2589" = "Operacionalização")
  unname(nomes[codigo])
}

# ---- Quadros -----------------------------------------------------------------
dotacao <- function(resumo, acoes) {
  sum(resumo$total_loa_mais_credito[resumo$Acao_cod %in% acoes])
}

# Quanto a dotação mudou desde a extração anterior; NULL se não houver anterior
texto_variacao <- function(acoes, resumo, anterior) {
  if (is.null(anterior)) return(NULL)
  diferenca <- round(dotacao(resumo, acoes) - dotacao(anterior$resumo, acoes), 2)
  desde <- paste("desde", format(as.Date(anterior$data), "%d/%m/%Y"))
  if (diferenca == 0) return(paste("Sem mudança", desde))
  paste0(if (diferenca > 0) "+ " else "\u2212 ", formatar_reais(abs(diferenca)), " ", desde)
}

# Dotação atualizada das obrigatórias, aberta por ação, e das discricionárias.
# `anterior` vem de extracao_anterior().
quadros <- function(resumo, anterior = NULL) {
  quadro <- function(rotulo, acoes) {
    list(rotulo = rotulo, valor = formatar_reais(dotacao(resumo, acoes)),
         variacao = texto_variacao(acoes, resumo, anterior))
  }
  # A 00TZ, por exemplo, só existe desde 2021
  presentes <- intersect(OBRIGATORIAS, c(resumo$Acao_cod, anterior$resumo$Acao_cod))
  obrigatorias <- quadro("Despesas obrigatórias", OBRIGATORIAS)
  obrigatorias$acoes <- lapply(presentes, function(acao) {
    quadro(paste(acao, "-", nome_acao(acao)), acao)
  })
  list(obrigatorias, quadro("Despesas discricionárias", DISCRICIONARIAS))
}

# ---- Gráfico -----------------------------------------------------------------
dados_grafico <- function(resumo) {
  resumo |>
    dplyr::mutate(Acao = paste0(Acao_cod, "\n", nome_acao(Acao_cod))) |>
    dplyr::group_by(Acao) |>
    dplyr::summarise(
      dplyr::across(
        c(total_loa_mais_credito, total_empenhado, total_liquidado, total_pago), sum
      ),
      .groups = "drop"
    ) |>
    dplyr::transmute(
      Acao,
      Empenhado = percentual(total_empenhado, total_loa_mais_credito),
      Liquidado = percentual(total_liquidado, total_loa_mais_credito),
      Pago = percentual(total_pago, total_loa_mais_credito)
    ) |>
    tidyr::pivot_longer(-Acao, names_to = "Fase", values_to = "Percentual") |>
    dplyr::group_by(Acao) |>
    dplyr::filter(any(Percentual > 0)) |>
    dplyr::ungroup()
}

criar_grafico <- function(resumo, ano, gerado_em = Sys.time()) {
  dados <- dados_grafico(resumo)
  if (nrow(dados) == 0) {
    stop("Ainda não há execução orçamentária para o ano informado.", call. = FALSE)
  }
  topo <- max(110, max(dados$Percentual) * 1.1)
  posicao <- ggplot2::position_dodge(width = 0.8)

  ggplot2::ggplot(dados, ggplot2::aes(Acao, Percentual, fill = Fase)) +
    ggplot2::geom_col(position = posicao, width = 0.7) +
    ggplot2::geom_text(
      ggplot2::aes(label = ifelse(
        Percentual > 0, sub(".", ",", sprintf("%.1f%%", Percentual), fixed = TRUE), ""
      )),
      position = posicao, vjust = -0.6, size = 2.8, fontface = "bold"
    ) +
    ggplot2::labs(
      title = paste0(
        "Distribuição Percentual de Execução Orçamentária por Ação (", ano, ")"
      ),
      subtitle = paste(
        "Data de Geração:",
        format(gerado_em, "%d/%m/%Y %H:%M:%S", tz = "America/Sao_Paulo")
      ),
      caption = "Departamento de Gestão de Benefícios Assistenciais - DGBA/SNBA/MDS",
      x = NULL,
      y = "Execução sobre a Dotação Atualizada (%)",
      fill = "Fase do Gasto"
    ) +
    ggplot2::scale_fill_manual(
      values = c(Empenhado = "#2c7bb6", Liquidado = "#1a9641", Pago = "#fdae61")
    ) +
    ggplot2::scale_y_continuous(
      limits = c(0, topo),
      breaks = seq(0, topo, by = 25),
      labels = function(x) paste0(x, "%"),
      expand = ggplot2::expansion(mult = c(0, 0.05))
    ) +
    ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(
      axis.text.x = ggplot2::element_text(
        size = 9, lineheight = 1.1, face = "bold", color = "black"
      ),
      axis.text.y = ggplot2::element_text(size = 9, color = "black"),
      axis.title.y = ggplot2::element_text(
        size = 10, face = "bold", margin = ggplot2::margin(r = 10)
      ),
      plot.title = ggplot2::element_text(face = "bold", size = 12),
      plot.subtitle = ggplot2::element_text(size = 9, face = "italic"),
      plot.caption = ggplot2::element_text(
        hjust = 1, size = 8, color = "gray30", margin = ggplot2::margin(t = 15)
      ),
      legend.position = "top",
      legend.justification = "right",
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_blank(),
      plot.margin = ggplot2::margin(t = 20, r = 25, b = 20, l = 20)
    )
}

# ---- Formatação --------------------------------------------------------------
formatar_reais <- function(x) {
  paste("R$", trimws(format(round(x, 2), big.mark = ".", decimal.mark = ",",
                            nsmall = 2, scientific = FALSE)))
}

tabela_exibicao <- function(resumo) {
  pct <- function(x) paste0(sub(".", ",", sprintf("%.1f", x), fixed = TRUE), "%")
  # Sem "R$" nem centavos, para a tabela caber na página (o SIOP informa valores inteiros)
  valor <- function(x) trimws(format(round(x), big.mark = ".", decimal.mark = ",",
                                     scientific = FALSE))
  tabela <- data.frame(
    "Ação" = resumo$Acao_cod,
    "PO" = resumo$PlanoOrcamentario_cod,
    "Plano Orçamentário" = resumo$PlanoOrcamentario_desc,
    "PLOA" = valor(resumo$total_ploa),
    "LOA" = valor(resumo$total_loa),
    "Dotação atualizada" = valor(resumo$total_loa_mais_credito),
    "Empenhado" = valor(resumo$total_empenhado),
    "Liquidado" = valor(resumo$total_liquidado),
    "Pago" = valor(resumo$total_pago),
    "% Emp." = pct(resumo$perc_empenhado_dotacao),
    "% Liq." = pct(resumo$perc_liquidado_dotacao),
    "% Pago" = pct(resumo$perc_pago_dotacao),
    check.names = FALSE
  )
  if ("Fonte_cod" %in% names(resumo)) {
    tabela <- data.frame(tabela[1:2], "Fonte" = resumo$Fonte_cod, tabela[-(1:2)],
                         check.names = FALSE)
  }
  tabela
}

# As duas tabelas mostradas no app e no site, cada uma com sua planilha
TITULO_PO    <- "Por Plano Orçamentário"
TITULO_FONTE <- "Por Plano Orçamentário e fonte"

nome_arquivo <- function(base, ano, data, extensao) {
  paste0(base, "_", ano, "_extracao_", data, ".", extensao)
}
nome_grafico   <- function(ano, data) nome_arquivo("distribuicao_percentual_gastos", ano, data, "png")
planilha_po    <- function(ano, data) nome_arquivo("liquidado_bpc", ano, data, "xlsx")
planilha_fonte <- function(ano, data) nome_arquivo("liquidado_bpc_por_fonte", ano, data, "xlsx")

# ---- Extrações salvas --------------------------------------------------------
# Cada extração fica em dados/ANO/AAAA-MM-DD.csv (data de Brasília).
COLUNAS_EXTRACAO <- c("Acao_cod", "PlanoOrcamentario_cod", "Fonte_cod", "total_ploa",
                      "total_loa", "total_pago", "atualizado_em")

data_brasilia <- function(momento) format(momento, "%Y-%m-%d", tz = "America/Sao_Paulo")

# Da mais recente para a mais antiga
listar_extracoes <- function(ano) {
  sort(list.files(file.path("dados", ano), "^\\d{4}-\\d{2}-\\d{2}\\.csv$", full.names = TRUE),
       decreasing = TRUE)
}

ler_extracao <- function(arquivo) {
  resumo <- utils::read.csv(arquivo, encoding = "UTF-8", colClasses = "character")
  numericas <- grep("^(total|perc)_", names(resumo))
  resumo[numericas] <- lapply(resumo[numericas], as.numeric)
  resumo
}

extracao_completa <- function(resumo) all(COLUNAS_EXTRACAO %in% names(resumo))

# Última extração completa salva antes de `data` (AAAA-MM-DD); NULL se não houver
extracao_anterior <- function(ano, data) {
  for (arquivo in listar_extracoes(ano)) {
    data_arquivo <- sub("\\.csv$", "", basename(arquivo))
    if (data_arquivo >= data) next
    resumo <- ler_extracao(arquivo)
    if (extracao_completa(resumo)) return(list(data = data_arquivo, resumo = resumo))
  }
  NULL
}

mesmos_valores <- function(a, b) {
  colunas <- setdiff(names(a), "atualizado_em")
  setequal(colunas, setdiff(names(b), "atualizado_em")) &&
    isTRUE(all.equal(as.data.frame(a)[colunas], as.data.frame(b)[colunas],
                     check.attributes = FALSE))
}
