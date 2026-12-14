# Gera a figura da página inicial: partes/_permanencia.qmd
# O desenho são riscos competitivos em tempo discreto, com riscos FICTÍCIOS (não são dados reais); os rótulos são uma brincadeira.
# Rode a partir da raiz do projeto: source("R/permanencia.R")

semestres <- 1:14
risco_evasao    <- c(.075, .085, .065, .055, .045, .04, .035, .03, .035, .04, .05, .06, .07, .08)
risco_conclusao <- c(rep(0, 7), .30, .26, .34, .30, .36, .34, .38)

no_curso  <- cumprod(1 - risco_evasao - risco_conclusao)
em_risco  <- c(1, head(no_curso, -1))
evadiu    <- cumsum(em_risco * risco_evasao)
concluiu  <- cumsum(em_risco * risco_conclusao)
stopifnot(all(abs(no_curso + evadiu + concluiu - 1) < 1e-12))

# Área em degraus entre uma borda (topo = 0 ou base = 100) e a curva acumulada
area <- function(y, borda) {
  x <- seq(0, 100, length.out = length(y) + 1)
  degraus <- paste0("V", round(y, 2), "H", round(x[-1], 2), collapse = "")
  paste0("M0,", borda, degraus, "V", borda, "Z")
}

linhas <- c(
  "```{=html}",
  '<figure class="permanencia">',
  '<div class="painel">',
  '<svg viewBox="0 0 100 100" preserveAspectRatio="none" aria-hidden="true">',
  '<rect class="no-curso" width="100" height="100"/>',
  sprintf('<path class="evadiu" d="%s"/>', area(100 * evadiu, 0)),
  sprintf('<path class="concluiu" d="%s"/>', area(100 * (1 - concluiu), 100)),
  "</svg>",
  '<span class="rotulo r-evadiu">aspirante a acadêmico</span>',
  '<span class="rotulo r-no-curso">estatístico mais ou menos</span>',
  '<span class="rotulo r-concluiu">cristão meia boca</span>',
  "</div>",
  "</figure>",
  "```"
)
con <- file("partes/_permanencia.qmd", open = "w", encoding = "UTF-8")
writeLines(enc2utf8(linhas), con, useBytes = TRUE)
close(con)
