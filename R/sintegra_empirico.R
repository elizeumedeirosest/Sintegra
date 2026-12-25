#' Gerar dados sintéticos por método empírico
#'
#' Gera novas observações com base na distribuição observada em um
#' `data.frame` real, usando Bootstrap (reamostragem) ou KDE (estimativa
#' de densidade por kernel para variáveis numéricas).
#'
#' @param dados `data.frame` com os dados originais de referência.
#' @param n Número de observações sintéticas a gerar.
#' @param metodo Método empírico: `"kde"` (padrão) ou `"bootstrap"`.
#' @param semente Semente aleatória opcional para reprodutibilidade.
#'
#' @return Um `data.frame` com `n` linhas (classe `sintegra_dados`).
#' @export
sintegra_empirico <- function(dados, n, metodo = c("kde", "bootstrap"), semente = NULL) {
  if (!is.data.frame(dados)) {
    stop("`dados` deve ser um `data.frame`.", call. = FALSE)
  }
  if (!is.numeric(n) || length(n) != 1 || n <= 0) {
    stop("`n` deve ser um inteiro positivo.", call. = FALSE)
  }
  n <- as.integer(n)
  metodo <- match.arg(metodo)

  if (!is.null(semente)) {
    set.seed(semente)
  }

  if (metodo == "bootstrap") {
    idx <- sample(seq_len(nrow(dados)), size = n, replace = TRUE)
    df <- dados[idx, , drop = FALSE]
    rownames(df) <- NULL
  } else {
    colunas <- lapply(dados, function(col) {
      col_limpa <- col[!is.na(col)]
      if (is.numeric(col_limpa)) {
        if (length(unique(col_limpa)) <= 1) {
          return(rep(col_limpa[1], n))
        }
        dens <- stats::density(col_limpa)
        amostra_base <- sample(col_limpa, size = n, replace = TRUE)
        ruido <- stats::rnorm(n, mean = 0, sd = dens$bw)
        amostra_base + ruido
      } else {
        tab <- table(col_limpa)
        vals <- sample(names(tab), size = n, replace = TRUE, prob = as.numeric(tab) / sum(tab))
        if (is.factor(col)) factor(vals, levels = levels(col)) else vals
      }
    })
    df <- as.data.frame(colunas, stringsAsFactors = FALSE)
  }

  attr(df, "sintegra_metodo") <- paste0("empirico_", metodo)
  attr(df, "sintegra_semente") <- semente
  class(df) <- c("sintegra_dados", "data.frame")
  df
}
