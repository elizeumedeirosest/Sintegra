#' Gerar dados sintéticos por método paramétrico
#'
#' Gera um conjunto de dados sintéticos a partir de uma especificação manual
#' ([definicao_variaveis()]) ou estimando automaticamente distribuições
#' marginais a partir de um `data.frame` de referência.
#'
#' @param x Um objeto `sintegra_definicao` ou um `data.frame`.
#' @param n Número de observações sintéticas a gerar.
#' @param semente Semente aleatória opcional para reprodutibilidade.
#'
#' @return Um `data.frame` com `n` linhas (classe `sintegra_dados`).
#' @export
sintegra_parametrico <- function(x, n, semente = NULL) {
  if (!is.numeric(n) || length(n) != 1 || n <= 0) {
    stop("`n` deve ser um inteiro positivo.", call. = FALSE)
  }
  n <- as.integer(n)

  if (!is.null(semente)) {
    set.seed(semente)
  }

  if (inherits(x, "sintegra_definicao")) {
    definicao <- x
  } else if (is.data.frame(x)) {
    definicao <- estimar_definicao_parametrico(x)
  } else {
    stop("`x` deve ser uma `sintegra_definicao` ou um `data.frame`.", call. = FALSE)
  }

  colunas <- lapply(definicao, amostrar_distribuicao, n = n)
  df <- as.data.frame(colunas, stringsAsFactors = FALSE)
  attr(df, "sintegra_metodo") <- "parametrico"
  attr(df, "sintegra_semente") <- semente
  class(df) <- c("sintegra_dados", "data.frame")
  df
}

estimar_definicao_parametrico <- function(df) {
  vars <- lapply(df, function(col) {
    col_limpa <- col[!is.na(col)]
    if (is.numeric(col_limpa)) {
      media <- mean(col_limpa)
      dp <- stats::sd(col_limpa)
      if (is.na(dp) || dp == 0) {
        dist_constante(media)
      } else {
        dist_normal(media = media, dp = dp)
      }
    } else {
      tab <- table(col_limpa)
      dist_categorica(names(tab), prob = as.numeric(tab) / sum(tab))
    }
  })
  structure(vars, class = "sintegra_definicao")
}

amostrar_distribuicao <- function(dist, n) {
  p <- dist$params
  switch(
    dist$tipo,
    normal = stats::rnorm(n, mean = p$media, sd = p$dp),
    lognormal = stats::rlnorm(n, meanlog = p$media_log, sdlog = p$dp_log),
    gamma = stats::rgamma(n, shape = p$forma, rate = p$taxa),
    beta = stats::rbeta(n, shape1 = p$forma1, shape2 = p$forma2),
    weibull = stats::rweibull(n, shape = p$forma, scale = p$escala),
    uniforme = stats::runif(n, min = p$min, max = p$max),
    exponencial = stats::rexp(n, rate = p$taxa),
    t = stats::rt(n, df = p$gl),
    qui_quadrado = stats::rchisq(n, df = p$gl),
    poisson = stats::rpois(n, lambda = p$lambda),
    binomial = stats::rbinom(n, size = p$tamanho, prob = p$prob),
    binomial_negativa = stats::rnbinom(n, size = p$tamanho, prob = p$prob),
    geometrica = stats::rgeom(n, prob = p$prob),
    categorica = sample(p$categorias, size = n, replace = TRUE, prob = p$prob),
    constante = rep(p$valor, n),
    stop(sprintf("Distribuição desconhecida: '%s'.", dist$tipo), call. = FALSE)
  )
}
