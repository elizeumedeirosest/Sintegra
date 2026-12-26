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

  # Escore geral de fidelidade (0 a 100)
  score_marginal <- if (!is.null(resumo_num)) {
    mean(1 - resumo_num$ks_estatistica, na.rm = TRUE)
  } else {
    NA_real_
  }
  score_correlacao <- if (!is.null(diff_cor)) {
    max(0, 1 - diff_cor)
  } else {
    NA_real_
  }

  componentes <- c(score_marginal, score_correlacao)
  componentes <- componentes[!is.na(componentes)]
  escore_fidelidade <- if (length(componentes) > 0) {
    round(mean(componentes) * 100, 1)
  } else {
    NA_real_
  }

  structure(
    list(
      n_real = nrow(real),
      n_sintetico = nrow(sintetico),
      numericas = resumo_num,
      erro_medio_correlacao = diff_cor,
      escore_fidelidade = escore_fidelidade
    ),
    class = "sintegra_avaliacao"
  )
}

#' @export
print.sintegra_avaliacao <- function(x, ...) {
  .print_titulo("SINTEGRA — AVALIAÇÃO DE FIDELIDADE SINTÉTICA")
  cat(sprintf("  Observações: %d reais vs %d sintéticas\n", x$n_real, x$n_sintetico))
  if (!is.na(x$escore_fidelidade)) {
    cat(sprintf("  Escore geral de fidelidade: %.1f / 100\n", x$escore_fidelidade))
  }
  cat("\n")

  if (!is.null(x$numericas)) {
    .print_topico("COMPARAÇÃO DE VARIÁVEIS NUMÉRICAS")
    cat("  ──────────────────────────────────────────────────────────────────────────\n")
    cat(sprintf("  %-18s  %9s  %9s  %8s  %8s  %7s  %9s\n",
                "Variável", "Média(R)", "Média(S)", "DP(R)", "DP(S)", "KS", "p-valor"))
    cat("  ──────────────────────────────────────────────────────────────────────────\n")
    for (i in seq_len(nrow(x$numericas))) {
      r <- x$numericas[i, ]
      p_txt <- if (r$ks_p_valor < 0.001) "< 0.001" else sprintf("%.4f", r$ks_p_valor)
      cat(sprintf("  %-18s  %9.3f  %9.3f  %8.3f  %8.3f  %7.4f  %9s\n",
                  r$variavel, r$media_real, r$media_sint, r$dp_real, r$dp_sint,
                  r$ks_estatistica, p_txt))
    }
    cat("  ──────────────────────────────────────────────────────────────────────────\n\n")
  }

  if (!is.null(x$erro_medio_correlacao)) {
    .print_topico("ESTRUTURA DE DEPENDÊNCIA")
    cat(sprintf("  Erro médio absoluto de correlação: %.4f\n\n", x$erro_medio_correlacao))
  }

  .print_rodape()
  invisible(x)
}
