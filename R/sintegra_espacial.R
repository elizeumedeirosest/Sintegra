#' Gerar pontos espaciais sintéticos a partir de âncoras
#'
#' Recebe um \code{data.frame} de pontos âncora reais (latitude, longitude e
#' peso opcional), sorteia as âncoras e aplica dispersão espacial controlada em
#' quilômetros para gerar coordenadas sintéticas realistas ao redor dos pontos
#' originais.
#'
#' @param ancoras Um \code{data.frame} contendo as coordenadas dos pontos âncora.
#' @param n Número inteiro positivo de pontos sintéticos a gerar.
#' @param raio_km Raio máximo de dispersão em quilômetros ao redor de cada âncora.
#'   O padrão é \code{5}.
#' @param col_lat Nome da coluna de latitude em \code{ancoras}. O padrão é
#'   \code{"lat"}.
#' @param col_lon Nome da coluna de longitude em \code{ancoras}. O padrão é
#'   \code{"lon"}.
#' @param col_peso Nome opcional da coluna numérica de pesos em \code{ancoras}
#'   para amostragem ponderada. O padrão é \code{NULL} (amostragem uniforme).
#' @param semente Semente inteira opcional para reprodutibilidade. O padrão é
#'   \code{NULL}.
#'
#' @return Um \code{data.frame} de classe \code{c("sintegra_dados", "data.frame")}
#'   com as colunas \code{lat} e \code{lon}.
#'
#' @examples
#' ancoras <- data.frame(
#'   lat = c(-23.5505, -22.9068),
#'   lon = c(-46.6333, -43.1729),
#'   peso = c(0.7, 0.3)
#' )
#' pontos <- sintegra_espacial_pontos(ancoras, n = 50, raio_km = 3, col_peso = "peso")
#' head(pontos)
#'
#' @export
sintegra_espacial_pontos <- function(ancoras,
                                     n,
                                     raio_km = 5,
                                     col_lat = "lat",
                                     col_lon = "lon",
                                     col_peso = NULL,
                                     semente = NULL) {
  if (!is.data.frame(ancoras) || nrow(ancoras) == 0L) {
    stop("'ancoras' deve ser um data.frame nao vazio.", call. = FALSE)
  }
  if (!is.numeric(n) || length(n) != 1L || is.na(n) || n < 1L) {
    stop("'n' deve ser um numero inteiro positivo.", call. = FALSE)
  }
  n <- as.integer(n)

  if (!is.numeric(raio_km) || length(raio_km) != 1L || is.na(raio_km) || raio_km < 0) {
    stop("'raio_km' deve ser um numero nao negativo.", call. = FALSE)
  }
  if (!all(c(col_lat, col_lon) %in% names(ancoras))) {
    stop("As colunas de latitude e longitude especificadas nao existem em 'ancoras'.", call. = FALSE)
  }

  probs <- NULL
  if (!is.null(col_peso)) {
    if (!(col_peso %in% names(ancoras))) {
      stop("A coluna de peso especificada nao existe em 'ancoras'.", call. = FALSE)
    }
    probs <- ancoras[[col_peso]]
    if (!is.numeric(probs) || any(is.na(probs)) || any(probs < 0) || sum(probs) <= 0) {
      stop("A coluna de peso deve conter valores numericos nao negativos com soma positiva.", call. = FALSE)
    }
  }

  if (!is.null(semente)) {
    set.seed(semente)
  }

  idx <- sample.int(nrow(ancoras), size = n, replace = TRUE, prob = probs)
  lat_base <- as.numeric(ancoras[[col_lat]][idx])
  lon_base <- as.numeric(ancoras[[col_lon]][idx])

  # Amostragem uniforme em area dentro do disco de raio 'raio_km'
  angulos <- stats::runif(n, min = 0, max = 2 * pi)
  distancias_km <- raio_km * sqrt(stats::runif(n, min = 0, max = 1))

  # Conversao aproximada de km para graus (1 grau de latitude ~ 111.32 km)
  d_lat <- (distancias_km * cos(angulos)) / 111.32
  cos_lat <- pmax(abs(cos(lat_base * pi / 180)), 1e-6)
  d_lon <- (distancias_km * sin(angulos)) / (111.32 * cos_lat)

  resultado <- data.frame(
    lat = lat_base + d_lat,
    lon = lon_base + d_lon,
    stringsAsFactors = FALSE
  )

  class(resultado) <- c("sintegra_dados", "data.frame")
  resultado
}
