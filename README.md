# Acompanhamento da Execução Orçamentária

Despesas obrigatórias (00H5, 00IN e 00TZ) e discricionárias (2583 e 2589) sob
gestão da SNBA.

Aplicativo Shiny que consulta o SIOP e mostra a dotação atualizada dessas
ações e quanto dela foi empenhado, liquidado e pago. O usuário informa apenas o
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

## Site público

O site mostra os mesmos resultados no navegador, sem precisar do R:
<https://hernanycastro.github.io/simulador-siop/>

A rotina `.github/workflows/site.yml` roda todo dia por volta das 6h17 (horário
de Brasília). O GitHub pode atrasar ou descartar um horário; por isso há outros
ao longo do dia (até 15h38), que só consultam o SIOP se o site ainda não tiver a
extração do dia. Para atualizar na hora: **Actions > Atualizar site > Run workflow**.

1. `scripts/atualizar_dados.R` consulta o SIOP e grava cada extração em
   `dados/ANO/AAAA-MM-DD.csv`. O ano atual ganha uma extração por dia; o ano
   anterior, só quando algum valor muda. Os demais são consultados se faltarem ou
   estiverem sem alguma coluna. Duas consultas no mesmo dia: vale a última.
2. `scripts/gerar_site.R` monta o site com gráficos, planilhas e tabelas.
3. O GitHub Pages publica o resultado.

No site, o usuário escolhe o ano e a **data da extração**. A primeira data
disponível é 29/12/2026, pois o SIOP só informa a situação do dia da consulta. Para
manter o histórico, não apague os arquivos de `dados/`.

Se o SIOP falhar, o site continua com os últimos dados salvos e a execução
aparece como falha na aba **Actions**.

Para ativar: em **Settings > Pages > Source**, escolha **GitHub Actions**. Depois,
em **Actions > Atualizar site**, clique em **Run workflow**.

Para atualizar os dados pelo seu computador, rode na pasta do projeto e envie a
pasta `dados/` ao GitHub (o site é republicado sozinho):

```r
source("scripts/atualizar_dados.R")
```

## O que o aplicativo entrega

- Dotação atualizada das despesas obrigatórias, aberta por ação, e das
  discricionárias, com a variação desde a extração anterior salva em `dados/`
- Gráfico do percentual executado, por ação (PNG)
- Duas tabelas, por ação e Plano Orçamentário: sem e com a fonte de recursos
  (a segunda tem um seletor de fonte; há um XLSX para cada)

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
