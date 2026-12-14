# Cores do site e tema do ggplot2 para usar nos artigos:
#   source("../../R/tema.R")
suppressWarnings(library(ggplot2))

cores <- c(azul = "#2D5BFF", coral = "#FF5A5A", verde = "#0FA88F",
           amarelo = "#FFC53D", tinta = "#191919", creme = "#FFF8EE")

theme_set(
  theme_minimal(base_size = 13) +
    theme(
      plot.background  = element_rect(fill = cores[["creme"]], colour = NA),
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(colour = "#E9DFCF", linewidth = 0.4),
      text             = element_text(colour = cores[["tinta"]]),
      axis.text        = element_text(colour = "#5C564D"),
      legend.position  = "top",
      legend.justification = "left"
    )
)
