#' Comparar métodos ou bases sintéticas contra dados reais
#'
#' Compara múltiplos conjuntos de dados sintéticos (ou gera automaticamente
#' bases sintéticas pelos métodos `"parametrico"`, `"empirico_kde"` e
#' `"empirico_bootstrap"` quando nenhum conjunto é informado) em relação aos
#' dados reais, produzindo um ranking ordenado pelo escore de fidelidade.
#'
#' @param real `data.frame` contendo os dados reais de referência.
#' @param ... Bases sintéticas (`data.frame`) nomeadas ou uma única lista
#'   nomeada de bases sintéticas para comparação. Se omitido, gera e compara
#'   automaticamente os métodos `"parametrico"`, `"empirico_kde"` e
#'   `"empirico_bootstrap"` via [sintegra_sintetizar()].
#' @param n Número de observações a gerar quando os métodos padrão são
#'   executados automaticamente. Padrão: `nrow(real)`.
#' @param semente Semente aleatória opcional para reprodutibilidade na geração
#'   automática. Padrão: `NULL`.
#'
#' @return Objeto da classe `"sintegra_comparacao"` contendo:
#'   \item{ranking}{`data.frame` ordenado decrescentemente por `escore_fidelidade`,
#'     com colunas `posicao`, `metodo`, `escore_fidelidade`, `erro_correlacao` e
#'     `ks_medio`.}
#'   \item{avaliacoes}{Lista nomeada com os objetos `"sintegra_avaliacao"` de
#'     cada método.}
#'   \item{n_real}{Número de linhas da base real.}
#'
#' @export
sintegra_comparar <- function(real, ..., n = nrow(real), semente = NULL) {
  if (!is.data.frame(real)) {
    stop("`real` deve ser um data.frame.", call. = FALSE)
  }

  entradas <- list(...)

  if (length(entradas) == 0L) {
    bases <- list(
      parametrico = sintegra_parametrico(real, n = n, semente = semente),
      empirico_kde = sintegra_empirico(real, n = n, metodo = "kde", semente = semente),
      empirico_bootstrap = sintegra_empirico(real, n = n, metodo = "bootstrap", semente = semente),
      copula = sintegra_copula(real, n = n, marginal = "empirica", semente = semente)
    )
  } else if (length(entradas) == 1L && is.list(entradas[[1L]]) && !is.data.frame(entradas[[1L]])) {
    bases <- entradas[[1L]]
  } else {
    bases <- entradas
  }

  nomes <- names(bases)
  if (is.null(nomes)) {
    nomes <- paste0("Metodo_", seq_along(bases))
  } else {
    vazios <- !nzchar(nomes)
    if (any(vazios)) {
      nomes[vazios] <- paste0("Metodo_", which(vazios))
    }
  }
  names(bases) <- nomes

  avaliacoes <- vector("list", length(bases))
  names(avaliacoes) <- nomes

  escores <- numeric(length(bases))
  erros_cor <- numeric(length(bases))
  ks_medios <- numeric(length(bases))

  for (i in seq_along(bases)) {
    sint <- bases[[i]]
    if (!is.data.frame(sint)) {
      stop(sprintf("O item '%s' deve ser um data.frame.", nomes[i]), call. = FALSE)
    }
    av <- sintegra_avaliar(real, sint)
    avaliacoes[[i]] <- av
    escores[i] <- av$escore_fidelidade
    erros_cor[i] <- if (is.null(av$erro_medio_correlacao)) NA_real_ else av$erro_medio_correlacao
    ks_medios[i] <- if (!is.null(av$numericas) && nrow(av$numericas) > 0L) {
      mean(av$numericas$ks_estatistica, na.rm = TRUE)
    } else {
      NA_real_
    }
  }

  ord <- order(escores, decreasing = TRUE, na.last = TRUE)

  ranking <- data.frame(
    posicao = seq_along(ord),
    metodo = nomes[ord],
    escore_fidelidade = escores[ord],
    erro_correlacao = erros_cor[ord],
    ks_medio = ks_medios[ord],
    stringsAsFactors = FALSE
  )
  rownames(ranking) <- NULL

  structure(
    list(
      ranking = ranking,
      avaliacoes = avaliacoes[ord],
      n_real = nrow(real)
    ),
    class = "sintegra_comparacao"
  )
}

#' @export
print.sintegra_comparacao <- function(x, ...) {
  .print_titulo("SINTEGRA — COMPARAÇÃO DE MÉTODOS SINTÉTICOS")
  cat(sprintf("  Base real: %d observações | Métodos comparados: %d\n\n",
              x$n_real, nrow(x$ranking)))

  .print_topico("RANKING DE FIDELIDADE")
  cat("  ──────────────────────────────────────────────────────────────────────────\n")
  cat(sprintf("  %-7s  %-22s  %13s  %15s  %9s\n",
              "Posição", "Método", "Escore (0-100)", "Erro Correlação", "KS Médio"))
  cat("  ──────────────────────────────────────────────────────────────────────────\n")

  for (i in seq_len(nrow(x$ranking))) {
    r <- x$ranking[i, ]
    escore_txt <- if (is.na(r$escore_fidelidade)) "NA" else sprintf("%.1f", r$escore_fidelidade)
    cor_txt <- if (is.na(r$erro_correlacao)) "NA" else sprintf("%.4f", r$erro_correlacao)
    ks_txt <- if (is.na(r$ks_medio)) "NA" else sprintf("%.4f", r$ks_medio)

    cat(sprintf("  %-7d  %-22s  %13s  %15s  %9s\n",
                r$posicao, r$metodo, escore_txt, cor_txt, ks_txt))
  }
  cat("  ──────────────────────────────────────────────────────────────────────────\n\n")
  .print_rodape()
  invisible(x)
}
