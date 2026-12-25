#' Avaliar qualidade estatística dos dados sintéticos
#'
#' Compara um conjunto de dados sintéticos contra os dados reais de referência,
#' calculando estatísticas marginais (média, desvio-padrão, teste KS) e
#' diferença de correlações para variáveis numéricas.
#'
#' @param real `data.frame` com os dados originais.
#' @param sintetico `data.frame` com os dados sintéticos gerados.
#'
#' @return Um objeto da classe `sintegra_avaliacao`.
#' @export
sintegra_avaliar <- function(real, sintetico) {
  if (!is.data.frame(real) || !is.data.frame(sintetico)) {
    stop("`real` e `sintetico` devem ser `data.frame`.", call. = FALSE)
  }

  comuns <- intersect(names(real), names(sintetico))
  if (length(comuns) == 0) {
    stop("Não há colunas em comum entre `real` e `sintetico`.", call. = FALSE)
  }

  numericas <- comuns[vapply(real[comuns], is.numeric, logical(1)) &
                        vapply(sintetico[comuns], is.numeric, logical(1))]

  resumo_num <- NULL
  if (length(numericas) > 0) {
    linhas <- lapply(numericas, function(col) {
      r <- real[[col]][!is.na(real[[col]])]
      s <- sintetico[[col]][!is.na(sintetico[[col]])]
      ks <- suppressWarnings(stats::ks.test(r, s))
      data.frame(
        variavel = col,
        media_real = mean(r),
        media_sint = mean(s),
        dp_real = stats::sd(r),
        dp_sint = stats::sd(s),
        ks_estatistica = as.numeric(ks$statistic),
        ks_p_valor = ks$p.value,
        stringsAsFactors = FALSE
      )
    })
    resumo_num <- do.call(rbind, linhas)
    rownames(resumo_num) <- NULL
  }

  diff_cor <- NULL
  if (length(numericas) >= 2) {
    cor_real <- stats::cor(real[numericas], use = "pairwise.complete.obs")
    cor_sint <- stats::cor(sintetico[numericas], use = "pairwise.complete.obs")
    diff_cor <- mean(abs(cor_real - cor_sint), na.rm = TRUE)
  }

  structure(
    list(
      n_real = nrow(real),
      n_sintetico = nrow(sintetico),
      numericas = resumo_num,
      erro_medio_correlacao = diff_cor
    ),
    class = "sintegra_avaliacao"
  )
}

#' @export
print.sintegra_avaliacao <- function(x, ...) {
  cat(sprintf("<sintegra_avaliacao: %d reais vs %d sintéticos>\n", x$n_real, x$n_sintetico))
  if (!is.null(x$numericas)) {
    cat("\nVariáveis numéricas:\n")
    print(x$numericas, digits = 4, row.names = FALSE)
  }
  if (!is.null(x$erro_medio_correlacao)) {
    cat(sprintf("\nErro médio absoluto de correlação: %.4f\n", x$erro_medio_correlacao))
  }
  invisible(x)
}
