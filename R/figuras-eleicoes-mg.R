# Figuras do artigo artigos/eleicoes-minas-gerais.
#
# Usa o código do projeto geoestatistica-eleicoes-08-12-2022 (apresentação final de ME907) com as cores do site.
# Não altera nada no projeto: as funções que gravam arquivos são trocadas por versões que só guardam os gráficos.
# Rode a partir da raiz do blog: source("R/figuras-eleicoes-mg.R"). Leva cerca de 2 minutos.

projeto <- "C:/Arquivos/repos/geoestatistica-eleicoes-08-12-2022"
destino <- normalizePath("artigos/eleicoes-minas-gerais", winslash = "/")
raiz_blog <- getwd()

suppressPackageStartupMessages({
  library(tidyverse); library(glue); library(sf); library(spdep)
  library(spatialreg); library(spaMM); library(GGally)
})
source("R/tema.R", encoding = "UTF-8")

tema_site <- function(base_size = 13, ...) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.background  = element_rect(fill = cores[["creme"]], colour = NA),
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(colour = "#E9DFCF", linewidth = 0.4),
      plot.title       = element_text(face = "bold"),
      strip.text       = element_text(face = "bold", hjust = 0),
      axis.text        = element_text(colour = "#5C564D")
    )
}
theme_classic <- tema_site

setwd(projeto)
pdf(NULL) # evita um Rplots.pdf na pasta do projeto
carrega <- function(arquivo) source(arquivo, encoding = "UTF-8")
walk(list.files("functions", full.names = TRUE), carrega)

graficos <- list()
output_path <- list()
ggsave <- function(output_path, filename, plot, ...) {
  graficos[[tools::file_path_sans_ext(basename(filename))]] <<- plot
  output_path
}
write_csv <- write_txt <- function(output_path, ...) output_path

walk(glue("dba/{c('levels', 'colors')}.r"), carrega)
red  <- cores[["coral"]]
blue <- cores[["azul"]]
colors_candidatos <- c("Bolsonaro" = blue, "Haddad" = red, "Lula" = red)

walk(glue("dba/{c('municipios', 'votos', 'censo', 'crimes', 'auxilio_emergencial', 'base', 'vizinhanca')}.r"), carrega)
walk(glue("analysis/{c('mapa_mais_votado', 'mapa_diff_2turno', 'table_votos', 'mapa_covariaveis', 'mds_covariaveis',
                       'mapa_vizinhanca', 'table_moran', 'densidade_resposta', 'box_cox')}.r") |> str_squish() |> str_replace_all(" ", ""), carrega)
modelos <- list()
walk(glue("models/{c('linear', 'car_gaussiano', 'sar_gaussiano', 'car_gamma', 'plot_efeitos', 'table_coeficientes',
                     'table_comparacao', 'table_residuos', 'plot_residuos', 'macros_modelos')}.r"), carrega)
setwd(raiz_blog)

salva <- function(nome, grafico, width, height) {
  png(file.path(destino, paste0(nome, ".png")), width = width, height = height, units = "in",
      res = 160, type = "cairo", bg = cores[["creme"]])
  if (inherits(grafico, "ggplot")) print(grafico) else grid::grid.draw(grafico)
  dev.off()
}
mapa <- function(nome, titulo, ...) {
  graficos[[nome]] + labs(title = titulo) +
    theme(plot.title = element_text(face = "bold", size = 14), plot.margin = margin(4, 8, 4, 8), ...)
}
lado_a_lado <- function(lista, ncol) gridExtra::arrangeGrob(grobs = lista, ncol = ncol)

salva("mais-votado", lado_a_lado(list(
  mapa("mapa_mais_votado_2018", "2018"), mapa("mapa_mais_votado_2022", "2022")
), 2), 13, 5)

salva("variacao", graficos$mapa_diff_2turno, 10, 6.6)
salva("vizinhanca", graficos$mapa_vizinhanca, 9, 6.6)

titulos <- c(
  SB = "Saneamento básico", IDHM = "IDHM", aux_emergencial_prop = "Auxílio emergencial", SM_mensal = "Salário médio mensal",
  Tx_Esc_6_14 = "Escolarização de 6 a 14 anos", Mort_Infantil = "Mortalidade infantil", crimes_prop = "Crimes violentos", Pop = "População"
)
salva("covariaveis", lado_a_lado(imap(titulos, \(titulo, nome)
  mapa(paste0("mapa_", nome), titulo, legend.title = element_text(size = 10), legend.text = element_text(size = 9),
       legend.key.width = unit(0.35, "cm"))) |> unname(), 2), 12, 17)

salva("mds", graficos$mds_covariaveis, 10, 6.6)
salva("efeitos", graficos$plot_efeitos + scale_colour_manual(values = c(
  "CAR" = cores[["azul"]], "CAR Box-Cox" = "#8FA8FF", "SAR" = "#C77700", "SAR Box-Cox" = cores[["amarelo"]], "CAR Gama" = cores[["verde"]]
)), 10, 6)
salva("residuos", graficos$plot_residuos, 10, 7)
