pacotes <- c("shiny", "bslib", "dplyr", "tidyr", "ggplot2", "writexl", "orcamentoBR")
faltando <- setdiff(pacotes, rownames(installed.packages()))
if (length(faltando) > 0) install.packages(faltando)
