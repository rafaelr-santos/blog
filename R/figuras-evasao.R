# Figuras do artigo artigos/evasao-tempo-permanencia.
#
# São as quatro figuras do pôster do 26º SINAPE, feitas com o código do repositório ic-evasao-survmodel e as cores do site.
# Precisa dos dados individuais, que não são públicos; por isso o artigo usa as imagens prontas.
# Rode a partir da raiz do blog: source("R/figuras-evasao.R")

projeto <- "C:/Arquivos/repos/ic-evasao-survmodel"
destino <- normalizePath("artigos/evasao-tempo-permanencia", winslash = "/")
raiz_blog <- getwd()

suppressPackageStartupMessages({
  library(DBI); library(duckdb); library(glue); library(VGAM); library(cmprsk)
  library(FactoMineR); library(factoextra); library(gridExtra); library(tidyverse)
})
source("R/tema.R", encoding = "UTF-8")

# Carrega um script do projeto com os rótulos acentuados e as cores do site
carrega <- function(arquivo) {
  codigo <- readLines(arquivo, encoding = "UTF-8", warn = FALSE) |>
    str_replace_all(c(
      "Tx\\. Aprovacao=\\{taxa\\}" = "Aprovação: {100 * taxa}%",
      "Tx\\. Aprovacao" = "Taxa de aprovação",
      "Desistencia" = "Desistência",
      "fviz_ca_biplot\\(" = 'fviz_ca_biplot(col.row = cores[["azul"]], col.col = "#D63B3B", '
    ))
  eval(parse(text = codigo, encoding = "UTF-8"), envir = globalenv())
}

setwd(projeto)
refazer_cache <- FALSE
for (arquivo in list.files("functions", full.names = TRUE)) carrega(arquivo)
for (arquivo in c("levels", "colors", "load", "alunos", "amostra_sobrevivencia",
                  "selecao_variaveis", "modelos_sobrevivencia", "tempo_mediano")) {
  source(glue("dba/{arquivo}.r"), encoding = "UTF-8")
}

# Visual do site no lugar do visual do pôster
tema_site <- theme_minimal(base_size = 13) +
  theme(
    plot.background  = element_rect(fill = cores[["creme"]], colour = NA),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(colour = "#E9DFCF", linewidth = 0.4),
    plot.title       = element_text(face = "bold", size = 13),
    strip.text       = element_text(face = "bold", size = 10.5, hjust = 0),
    axis.text        = element_text(colour = "#5C564D"),
    legend.title     = element_text(size = 11)
  )
theme_set(tema_site)
theme_bw <- function(...) tema_site
colors_risco <- c("Conclusão" = cores[["azul"]], "Evasão" = cores[["coral"]])

# Os scripts de analysis/ chamam salva_figura(); aqui ela grava só as figuras do pôster, na pasta do artigo
figuras <- list(
  correspondencia           = c(15, 8),
  sobrevivencia_computacao  = c(12, 3.8),
  tempo_mediano_poster_2026 = c(15, 13),
  incidencia_poster_2026    = c(12, 10)
)
salva_figura <- function(nome, desenha, width, height) {
  if (!nome %in% names(figuras)) return(invisible())
  dims <- figuras[[nome]]
  set.seed(1)
  png(file.path(destino, paste0(nome, ".png")), width = dims[1], height = dims[2],
      units = "in", res = 160, type = "cairo", bg = cores[["creme"]])
  desenha()
  dev.off()
}
for (arquivo in c("correspondencia", "curvas_sobrevivencia", "tempo_mediano", "incidencia_acumulada")) {
  carrega(glue("analysis/{arquivo}.r"))
}
setwd(raiz_blog)
