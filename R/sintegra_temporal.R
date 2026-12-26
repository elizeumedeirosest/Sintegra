#' Gerar série temporal sintética
#'
#' Gera uma série temporal sintética com colunas \code{data} e \code{valor},
#' combinando tendência linear, componente sazonal opcional e ruído normal.
#'
#' @param n Número inteiro positivo de observações da série.
#' @param inicio Data inicial da série (\code{Date} ou string conversível para
#'   \code{Date}). O padrão é \code{Sys.Date() - n + 1}.
#' @param passo Intervalo entre observações, passado para \code{\link[base]{seq.Date}}
#'   (por exemplo, \code{"day"}, \code{"week"}, \code{"month"}). O padrão é
#'   \code{"day"}.
#' @param tendencia Inclinação da tendência linear por passo de tempo. O padrão
#'   é \code{0}.
#' @param sazonalidade Componente sazonal opcional: pode ser um vetor numérico
#'   (reciclado para o comprimento \code{n}) ou uma função que recebe o índice
#'   temporal \code{1:n} e retorna um vetor numérico. O padrão é \code{NULL}.
#' @param ruido_dp Desvio padrão do ruído normal adicionado à série. O padrão é
#'   \code{1}.
#' @param semente Semente inteira opcional para reprodutibilidade. O padrão é
#'   \code{NULL}.
#'
#' @return Um \code{data.frame} de classe \code{c("sintegra_dados", "data.frame")}
#'   com as colunas \code{data} e \code{valor}.
#'
#' @examples
#' serie <- sintegra_temporal(
#'   n = 30,
#'   tendencia = 0.2,
#'   sazonalidade = function(t) 2 * sin(2 * pi * t / 7),
#'   ruido_dp = 0.5,
#'   semente = 42
#' )
#' head(serie)
#'
#' @export
sintegra_temporal <- function(n,
                              inicio = Sys.Date() - n + 1,
                              passo = "day",
                              tendencia = 0,
                              sazonalidade = NULL,
                              ruido_dp = 1,
                              semente = NULL) {
  if (!is.numeric(n) || length(n) != 1L || is.na(n) || n < 1L) {
    stop("'n' deve ser um numero inteiro positivo.", call. = FALSE)
  }
  n <- as.integer(n)

  inicio <- as.Date(inicio)
  if (is.na(inicio)) {
    stop("'inicio' deve ser uma data valida.", call. = FALSE)
  }

  if (!is.numeric(tendencia) || length(tendencia) != 1L || is.na(tendencia)) {
    stop("'tendencia' deve ser um numero valido.", call. = FALSE)
  }
  if (!is.numeric(ruido_dp) || length(ruido_dp) != 1L || is.na(ruido_dp) || ruido_dp < 0) {
    stop("'ruido_dp' deve ser um numero nao negativo.", call. = FALSE)
  }

  if (!is.null(semente)) {
    set.seed(semente)
  }

  t_idx <- seq_len(n)
  datas <- seq.Date(from = inicio, by = passo, length.out = n)

  comp_tendencia <- tendencia * (t_idx - 1)

  if (is.null(sazonalidade)) {
    comp_sazonal <- rep(0, n)
  } else if (is.function(sazonalidade)) {
    comp_sazonal <- as.numeric(sazonalidade(t_idx))
    if (length(comp_sazonal) != n) {
      stop("A funcao 'sazonalidade' deve retornar um vetor de comprimento 'n'.", call. = FALSE)
    }
  } else if (is.numeric(sazonalidade) && length(sazonalidade) >= 1L) {
    comp_sazonal <- rep(as.numeric(sazonalidade), length.out = n)
  } else {
    stop("'sazonalidade' deve ser NULL, um vetor numerico ou uma funcao.", call. = FALSE)
  }

  comp_ruido <- if (ruido_dp > 0) stats::rnorm(n, mean = 0, sd = ruido_dp) else rep(0, n)

  resultado <- data.frame(
    data = datas,
    valor = comp_tendencia + comp_sazonal + comp_ruido,
    stringsAsFactors = FALSE
  )

  class(resultado) <- c("sintegra_dados", "data.frame")
  resultado
}
