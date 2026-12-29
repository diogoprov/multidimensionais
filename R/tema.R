library(ggplot2)

# Vírgula decimal nos eixos e em format(): os slides são em português.
options(OutDec = ",")

# Paleta do Biodiversity Synthesis Lab, a mesma do site e do tema dos slides
# (copiada de ~/GitHub/bioestatistica/R/tema.R).
cores <- c(
  accent      = "#1c6e8c",
  accent_dark = "#144f64",
  verde       = "#527238",
  ocre        = "#96661f",
  ferrugem    = "#a15e3f",
  neutro      = "#8a8172",
  neutro_cl   = "#e6e0d3",
  texto       = "#2d3748",
  papel       = "#faf7f0"
)

# Identidade visual do mapa dos métodos: uma cor por família, usada no
# diagrama (R/mapa.R) e nos selos dos slides (.familia-* em
# slides/theme.scss; mantenha as duas listas iguais). Todas dão contraste
# de pelo menos 4,5:1 com texto branco.
cores_familia <- c(
  "Associação"           = "#6b4c8a",
  "Classificação"        = "#a15e3f",
  "Ordenação irrestrita" = "#1c6e8c",
  "Ordenação restrita"   = "#527238",
  "Testes"               = "#96661f",
  "Modelos"              = "#8c3b5e"
)

# Aumenta de uma vez os títulos, eixos e legendas de todas as figuras.
escala_texto <- 1.2

# O fundo do patchwork vem do tema global: sem isto, os painéis ganham uma
# moldura branca sobre o creme do slide.
theme_set(theme_grey() + theme(plot.background = element_rect(fill = cores[["papel"]], colour = NA)))

# Apara a margem vazia em volta de cada figura (sobretudo as de coord_equal):
# a imagem fica só com o desenho e pode ocupar o slide inteiro. Nas sequências
# construídas aos poucos, use `#| crop: false`, senão a figura muda de tamanho
# de um slide para o outro.
if (isTRUE(getOption("knitr.in.progress"))) {
  knitr::knit_hooks$set(crop = function(before, options, envir) {
    # o knitr chama o hook também com crop: false
    if (before || !isTRUE(options$crop)) return()
    for (f in knitr::fig_chunk(options$label, "png", number = seq_len(options$fig.num %||% 1))) {
      if (!file.exists(f)) next
      magick::image_read(f) |>
        magick::image_trim(fuzz = 1) |>
        magick::image_border(cores[["papel"]], "12x12") |>
        magick::image_write(f)
    }
  })
  knitr::opts_chunk$set(crop = TRUE)
}

#' Tema base dos gráficos das aulas
#'
#' @param base tamanho base do texto (pt), multiplicado por `escala_texto`
#' @param conceitual TRUE apaga números dos eixos e desenha setas nas
#'   pontas, para gráficos que ilustram uma ideia e não um conjunto de dados
tema_aula <- function(base = 15, conceitual = FALSE) {
  t <- theme_minimal(base_size = base * escala_texto) +
    theme(
      plot.background  = element_rect(fill = cores[["papel"]], colour = NA),
      panel.background = element_rect(fill = cores[["papel"]], colour = NA),
      panel.grid.minor = element_blank(),
      text             = element_text(colour = cores[["texto"]]),
      axis.text        = element_text(colour = "#4a5568"),
      strip.text       = element_text(face = "bold", size = rel(1),
                                      colour = cores[["texto"]]),
      plot.title       = element_text(face = "bold", size = rel(1.05)),
      plot.subtitle    = element_text(colour = "#4a5568"),
      legend.position  = "bottom"
    )
  if (conceitual) {
    t <- t + theme(
      panel.grid = element_blank(),
      axis.text  = element_blank(),
      axis.line  = element_line(
        colour = cores[["texto"]], linewidth = .7,
        arrow = grid::arrow(length = grid::unit(.22, "cm"), type = "closed"))
    )
  }
  t
}

#' Afasta rótulos que se sobrepõem, empurrando-os na vertical
#'
#' Para os nomes nas pontas das setas de biplots, que se amontoam quando as
#' setas são quase paralelas. Sem pacote extra (ggrepel).
#'
#' @param x,y posições dos rótulos
#' @param dx,dy largura e altura aproximadas de um rótulo, nas unidades
#'   dos dados
#' @return y ajustado
separa_rotulos <- function(x, y, dx, dy, iter = 100) {
  for (k in seq_len(iter)) {
    mexeu <- FALSE
    for (i in seq_along(y)) for (j in seq_along(y)) {
      if (i < j && abs(x[i] - x[j]) < dx && abs(y[i] - y[j]) < dy) {
        d <- (dy - abs(y[i] - y[j])) / 2 + 1e-9
        s <- if (y[i] >= y[j]) 1 else -1
        y[i] <- y[i] + s * d; y[j] <- y[j] - s * d
        mexeu <- TRUE
      }
    }
    if (!mexeu) break
  }
  y
}
