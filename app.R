# Acompanhamento da Execução Orçamentária das ações da SNBA
# Para executar: shiny::runApp()

library(shiny)

ui <- fluidPage(
  lang = "pt-BR",
  theme = bslib::bs_theme(version = 5, primary = "#2c7bb6"),
  title = TITULO,
  tags$style(".tabela table.table th, .tabela table.table td { padding: 6px !important; font-size: .8125rem; }"),
  div(
    class = "container-xl py-4",
    h2(TITULO),
    p(class = "text-muted", SUBTITULO),
    div(
      class = "d-flex align-items-end gap-3 mb-3",
      selectInput("ano", "Ano do exercício",
                  choices = ano_atual():PRIMEIRO_ANO, width = "180px"),
      div(class = "mb-3", actionButton("consultar", "Consultar", class = "btn-primary"))
    ),
    uiOutput("resultado")
  )
)

server <- function(input, output, session) {
  resultado <- reactiveVal(NULL)

  observeEvent(input$consultar, {
    resultado(NULL)
    novo <- tryCatch(
      withProgress(
        message = paste("Consultando o SIOP para", input$ano),
        detail = "Isso pode levar alguns minutos.", value = 0.4, {
          ano <- validar_ano(input$ano)
          list(ano = ano, resumo = calcular_execucao(consultar_siop(ano)),
               gerado_em = Sys.time(),
               # Compara com a última extração salva em dados/ antes de hoje
               anterior = extracao_anterior(ano, data_brasilia(Sys.time())))
        }
      ),
      error = function(e) list(erro = conditionMessage(e))
    )
    resultado(novo)
  })

  sucesso <- reactive({
    r <- resultado()
    req(r, is.null(r$erro))
    r
  })
  grafico <- reactive({
    r <- sucesso()
    tryCatch(criar_grafico(r$resumo, r$ano, r$gerado_em),
             error = function(e) validate(conditionMessage(e)))
  })

  output$resultado <- renderUI({
    r <- resultado()
    if (is.null(r)) {
      return(p("Escolha o ano e clique em Consultar."))
    }
    if (!is.null(r$erro)) {
      return(div(class = "alert alert-danger", role = "alert",
                 strong("Não foi possível concluir a consulta. "), r$erro))
    }
    conteudo <- function(q, classe) {
      tagList(div(class = "text-muted small", q$rotulo),
              div(class = paste(classe, "fw-bold"), q$valor),
              if (!is.null(q$variacao)) div(class = "text-muted small", q$variacao))
    }
    quadro <- function(q, largura) {
      div(class = paste(largura, "mb-3"),
          div(class = "border rounded p-3 h-100",
              conteudo(q, "fs-5"),
              if (length(q$acoes) > 0) {
                div(class = "row border-top mt-3 pt-2 g-3",
                    lapply(q$acoes, function(a) div(class = "col-md", conteudo(a, "fs-6"))))
              }))
    }
    valores <- quadros(r$resumo, r$anterior)
    tagList(
      h4(paste("Exercício", r$ano)),
      h5(class = "mt-3", "Dotação atualizada"),
      div(class = "row",
          quadro(valores[[1]], "col-lg-9"), quadro(valores[[2]], "col-lg-3")),
      div(class = "mx-auto", style = "max-width: 900px",
          plotOutput("grafico", height = "410px")),
      div(class = "d-flex gap-2 my-3",
          downloadButton("baixar_png", "Baixar gráfico (PNG)")),
      h5(class = "mt-4 mb-0", TITULO_PO),
      p(class = "text-muted small mb-1", "Valores em R$"),
      div(class = "tabela", tableOutput("tabela_po")),
      downloadButton("baixar_po", "Baixar esta tabela (XLSX)"),
      h5(class = "mt-4 mb-0", TITULO_FONTE),
      p(class = "text-muted small mb-1", "Valores em R$"),
      selectInput("fonte", "Fonte", width = "480px",
                  choices = c("Todas as fontes" = "", listar_fontes(r$resumo)),
                  selected = isolate(input$fonte), selectize = FALSE),
      div(class = "tabela", tableOutput("tabela_fonte")),
      downloadButton("baixar_fonte", "Baixar tabela com todas as fontes (XLSX)")
    )
  })

  output$grafico <- renderPlot(grafico(), res = 82)
  output$tabela_po <- renderTable(tabela_exibicao(somar_fontes(sucesso()$resumo)),
                                  striped = TRUE, align = "lllrrrrrrrrr")
  resumo_da_fonte <- reactive({
    resumo <- sucesso()$resumo
    if (isTRUE(input$fonte %in% resumo$Fonte_cod)) {
      resumo <- resumo[resumo$Fonte_cod == input$fonte, ]
    }
    resumo
  })
  output$tabela_fonte <- renderTable(tabela_exibicao(resumo_da_fonte()),
                                     striped = TRUE, align = "llllrrrrrrrrr")

  output$baixar_png <- downloadHandler(
    filename = function() nome_grafico(sucesso()$ano, data_brasilia(sucesso()$gerado_em)),
    content = function(file) {
      ggplot2::ggsave(file, grafico(), width = 11, height = 5, dpi = 300,
                      device = "png", bg = "white")
    }
  )
  output$baixar_po <- downloadHandler(
    filename = function() planilha_po(sucesso()$ano, data_brasilia(sucesso()$gerado_em)),
    content = function(file) writexl::write_xlsx(somar_fontes(sucesso()$resumo), file)
  )
  output$baixar_fonte <- downloadHandler(
    filename = function() planilha_fonte(sucesso()$ano, data_brasilia(sucesso()$gerado_em)),
    content = function(file) writexl::write_xlsx(sucesso()$resumo, file)
  )
}

shinyApp(ui, server)
