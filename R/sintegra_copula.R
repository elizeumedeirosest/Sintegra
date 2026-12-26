#' Síntese de Dados via Cópula Gaussiana
#'
#' Gera um conjunto de dados sintéticos preservando a estrutura de dependência
#' entre variáveis numéricas por meio de uma cópula gaussiana, utilizando apenas
#' funções do R base (`stats`). Variáveis categóricas são amostradas de acordo
#' com suas proporções observadas.
#'
#' @param dados Um `data.frame` contendo os dados originais.
#' @param n Número inteiro positivo indicando a quantidade de observações
#'   sintéticas a serem geradas. Por padrão, utiliza `nrow(dados)`.
#' @param marginal Método para o mapeamento das distribuições marginais das
#'   variáveis numéricas: `"empirica"` (padrão, via quantis empíricos) ou
#'   `"normal"` (via distribuição normal com média e desvio padrão observados).
#' @param semente Semente aleatória opcional (inteiro) para reprodutibilidade.
#'
#' @return Um `data.frame` com classe `c("sintegra_dados", "data.frame")` e
#'   atributos `sintegra_metodo = "copula"` e `sintegra_semente = semente`.
#'
#' @examples
#' sint <- sintegra_copula(iris, n = 50, semente = 123)
#' head(sint)
#'
#' @export
sintegra_copula <- function(dados,
                            n = nrow(dados),
                            marginal = c("empirica", "normal"),
                            semente = NULL) {
  if (!is.data.frame(dados)) {
    stop("'dados' deve ser um data.frame.", call. = FALSE)
  }
  if (!is.numeric(n) || length(n) != 1L || is.na(n) || n < 1L) {
    stop("'n' deve ser um inteiro positivo.", call. = FALSE)
  }
  n <- as.integer(n)
  marginal <- match.arg(marginal)

  if (!is.null(semente)) {
    set.seed(semente)
  }

  nomes_colunas <- names(dados)
  resultado <- vector("list", length(dados))
  names(resultado) <- nomes_colunas

  idx_num <- vapply(dados, is.numeric, logical(1L))
  cols_num <- nomes_colunas[idx_num]
  cols_cat <- nomes_colunas[!idx_num]

  if (length(cols_num) > 0L) {
    mat_escores <- matrix(NA_real_, nrow = nrow(dados), ncol = length(cols_num))
    colnames(mat_escores) <- cols_num

    for (j in seq_along(cols_num)) {
      x <- dados[[cols_num[j]]]
      obs_validas <- !is.na(x)
      if (sum(obs_validas) > 0L) {
        u <- rank(x[obs_validas], ties.method = "average") / (sum(obs_validas) + 1)
        mat_escores[obs_validas, j] <- stats::qnorm(u)
      }
    }

    if (length(cols_num) == 1L) {
      z_sint <- matrix(stats::rnorm(n), ncol = 1L)
    } else {
      cor_mat <- stats::cor(mat_escores, use = "pairwise.complete.obs")
      cor_mat[is.na(cor_mat)] <- 0
      diag(cor_mat) <- 1

      ev <- eigen(cor_mat, symmetric = TRUE)
      valores <- pmax(ev$values, 0)
      raiz_cor <- ev$vectors %*% diag(sqrt(valores), nrow = length(valores)) %*% t(ev$vectors)

      z_indep <- matrix(stats::rnorm(n * length(cols_num)), nrow = n, ncol = length(cols_num))
      z_sint <- z_indep %*% raiz_cor
    }

    u_sint <- stats::pnorm(z_sint)

    for (j in seq_along(cols_num)) {
      nome_col <- cols_num[j]
      x <- dados[[nome_col]]
      u_col <- u_sint[, j]

      if (marginal == "empirica") {
        val_sint <- stats::quantile(x, probs = u_col, type = 8, na.rm = TRUE, names = FALSE)
      } else {
        media_x <- mean(x, na.rm = TRUE)
        dp_x <- stats::sd(x, na.rm = TRUE)
        if (is.na(dp_x) || dp_x == 0) {
          val_sint <- rep(media_x, n)
        } else {
          val_sint <- stats::qnorm(u_col, mean = media_x, sd = dp_x)
        }
      }

      if (is.integer(x)) {
        val_sint <- as.integer(round(val_sint))
      }
      resultado[[nome_col]] <- val_sint
    }
  }

  for (nome_col in cols_cat) {
    x <- dados[[nome_col]]
    if (length(x) == 0L) {
      resultado[[nome_col]] <- x
    } else {
      idx_amostra <- sample.int(length(x), size = n, replace = TRUE)
      resultado[[nome_col]] <- x[idx_amostra]
    }
  }

  df_sint <- as.data.frame(resultado, stringsAsFactors = FALSE)
  class(df_sint) <- c("sintegra_dados", "data.frame")
  attr(df_sint, "sintegra_metodo") <- "copula"
  attr(df_sint, "sintegra_semente") <- semente

  df_sint
}
