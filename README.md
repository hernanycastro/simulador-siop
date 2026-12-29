# Simulador da Execução Orçamentária do BPC/RMV

Aplicativo Shiny que consulta o SIOP e mostra quanto da dotação do BPC/RMV foi
empenhado, liquidado e pago, por Plano Orçamentário. O usuário informa apenas o
**ano do exercício**.

## Como executar

Requer R 4.1 ou superior e acesso à internet (`www1.siop.planejamento.gov.br`).

Na pasta do projeto:

```r
source("instalar_pacotes.R") # só na primeira vez
shiny::runApp()
```

Se o repositório for público, também dá para executar direto do GitHub, com os
pacotes já instalados:

```r
shiny::runGitHub("simulador-siop", "hernanycastro", ref = "main")
```

O GitHub guarda o código, mas não executa aplicativos Shiny. Para ter um endereço
na web, publique em um servidor Shiny, no Posit Connect ou no shinyapps.io.

## O que o aplicativo entrega

- Totais de dotação atualizada e de valor liquidado
- Gráfico do percentual executado (PNG)
- Tabela por Plano Orçamentário (XLSX)

## Filtros fixos

Ficam no início de `R/funcoes.R`.

| Filtro | Valor |
|---|---|
| Órgão / UO | 55000 / 55901 |
| Ações | 00H5, 00IN, 00TZ, 2583, 2589 |
| Subtítulo | 0001 |
| Planos Orçamentários | 0000, 0001, 0002 |
| Programa | 2037 (até 2019), 5031 (2020 a 2023), 5131 (2024 a 2027) |

A partir de 2028, a consulta inclui todos os programas até que o código do novo
PPA seja informado em `programa_do_ano()`.

## Certificado do SIOP

A consulta não valida o certificado do servidor (`IGNORAR_CERTIFICADO <- TRUE`).
Para validar, mude para `FALSE` em `R/funcoes.R`.

## Testes

Não acessam a internet. Requerem o pacote `testthat`.

```r
testthat::test_dir("tests/testthat")
```
