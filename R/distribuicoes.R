#' Definir variáveis e distribuições para geração sintética
#'
#' Cria uma especificação estruturada de variáveis e suas respectivas
#' distribuições probabilísticas para uso em [sintegra_parametrico()].
#'
#' @param ... Pares nomeados no formato `nome_variavel = dist_*()`, onde
#'   `dist_*()` é um construtor de distribuição do pacote `sintegra`.
#'
#' @return Um objeto da classe `sintegra_definicao`.
#' @export
definicao_variaveis <- function(...) {
  vars <- list(...)
  if (length(vars) == 0) {
    stop("Informe ao menos uma variável com sua distribuição.", call. = FALSE)
  }
  nomes <- names(vars)
  if (is.null(nomes) || any(nomes == "")) {
    stop("Todas as variáveis devem ser nomeadas.", call. = FALSE)
  }
  for (nm in nomes) {
    if (!inherits(vars[[nm]], "sintegra_dist")) {
      stop(sprintf("A variável '%s' deve usar um construtor `dist_*()`.", nm), call. = FALSE)
    }
  }
  structure(vars, class = "sintegra_definicao")
}

#' @export
print.sintegra_definicao <- function(x, ...) {
  .print_titulo("SINTEGRA — DEFINIÇÃO DE VARIÁVEIS")
  cat(sprintf("  Total de variáveis especificadas: %d\n\n", length(x)))
  .print_topico("ESPECIFICAÇÃO DAS DISTRIBUIÇÕES")
  cat("  ──────────────────────────────────────────────────────────────────────────\n")
  cat(sprintf("  %-22s  %-18s  %s\n", "Variável", "Distribuição", "Parâmetros"))
  cat("  ──────────────────────────────────────────────────────────────────────────\n")
  for (nm in names(x)) {
    d <- x[[nm]]
    params_txt <- paste(names(d$params), unlist(lapply(d$params, function(v) {
      if (length(v) > 3) paste0("[", length(v), " itens]") else paste(v, collapse = ", ")
    })), sep = " = ", collapse = ", ")
    cat(sprintf("  %-22s  %-18s  %s\n", nm, d$tipo, params_txt))
  }
  cat("  ──────────────────────────────────────────────────────────────────────────\n\n")
  .print_rodape()
  invisible(x)
}

nova_dist <- function(tipo, params) {
  structure(list(tipo = tipo, params = params), class = "sintegra_dist")
}

#' Construtores de distribuições probabilísticas
#'
#' Funções auxiliares para especificar distribuições contínuas, discretas
#' e categóricas em [definicao_variaveis()].
#'
#' @name distribuicoes
#' @return Um objeto da classe `sintegra_dist`.
NULL

#' @rdname distribuicoes
#' @param media Média da distribuição Normal.
#' @param dp Desvio-padrão (> 0).
#' @export
dist_normal <- function(media = 0, dp = 1) {
  if (dp <= 0) stop("`dp` deve ser maior que zero.", call. = FALSE)
  nova_dist("normal", list(media = media, dp = dp))
}

#' @rdname distribuicoes
#' @param media_log Média na escala logarítmica.
#' @param dp_log Desvio-padrão na escala logarítmica (> 0).
#' @export
dist_lognormal <- function(media_log = 0, dp_log = 1) {
  if (dp_log <= 0) stop("`dp_log` deve ser maior que zero.", call. = FALSE)
  nova_dist("lognormal", list(media_log = media_log, dp_log = dp_log))
}

#' @rdname distribuicoes
#' @param forma Parâmetro de forma (> 0).
#' @param taxa Parâmetro de taxa (> 0).
#' @export
dist_gamma <- function(forma, taxa = 1) {
  if (forma <= 0 || taxa <= 0) stop("`forma` e `taxa` devem ser > 0.", call. = FALSE)
  nova_dist("gamma", list(forma = forma, taxa = taxa))
}

#' @rdname distribuicoes
#' @param forma1 Primeiro parâmetro de forma (> 0).
#' @param forma2 Segundo parâmetro de forma (> 0).
#' @export
dist_beta <- function(forma1, forma2) {
  if (forma1 <= 0 || forma2 <= 0) stop("`forma1` e `forma2` devem ser > 0.", call. = FALSE)
  nova_dist("beta", list(forma1 = forma1, forma2 = forma2))
}

#' @rdname distribuicoes
#' @param escala Parâmetro de escala (> 0).
#' @export
dist_weibull <- function(forma, escala = 1) {
  if (forma <= 0 || escala <= 0) stop("`forma` e `escala` devem ser > 0.", call. = FALSE)
  nova_dist("weibull", list(forma = forma, escala = escala))
}

#' @rdname distribuicoes
#' @param min Limite inferior.
#' @param max Limite superior.
#' @export
dist_uniforme <- function(min = 0, max = 1) {
  if (min >= max) stop("`min` deve ser menor que `max`.", call. = FALSE)
  nova_dist("uniforme", list(min = min, max = max))
}

#' @rdname distribuicoes
#' @export
dist_exponencial <- function(taxa = 1) {
  if (taxa <= 0) stop("`taxa` deve ser maior que zero.", call. = FALSE)
  nova_dist("exponencial", list(taxa = taxa))
}

#' @rdname distribuicoes
#' @param gl Graus de liberdade (> 0).
#' @export
dist_t <- function(gl) {
  if (gl <= 0) stop("`gl` deve ser maior que zero.", call. = FALSE)
  nova_dist("t", list(gl = gl))
}

#' @rdname distribuicoes
#' @export
dist_qui_quadrado <- function(gl) {
  if (gl <= 0) stop("`gl` deve ser maior que zero.", call. = FALSE)
  nova_dist("qui_quadrado", list(gl = gl))
}

#' @rdname distribuicoes
#' @param lambda Taxa média de ocorrência (> 0).
#' @export
dist_poisson <- function(lambda) {
  if (lambda <= 0) stop("`lambda` deve ser maior que zero.", call. = FALSE)
  nova_dist("poisson", list(lambda = lambda))
}

#' @rdname distribuicoes
#' @param tamanho Número de ensaios (>= 0).
#' @param prob Probabilidade de sucesso (entre 0 e 1).
#' @export
dist_binomial <- function(tamanho, prob) {
  if (tamanho < 0 || prob < 0 || prob > 1) {
    stop("`tamanho` deve ser >= 0 e `prob` entre 0 e 1.", call. = FALSE)
  }
  nova_dist("binomial", list(tamanho = tamanho, prob = prob))
}

#' @rdname distribuicoes
#' @export
dist_binomial_negativa <- function(tamanho, prob) {
  if (tamanho <= 0 || prob <= 0 || prob > 1) {
    stop("`tamanho` deve ser > 0 e `prob` em (0, 1].", call. = FALSE)
  }
  nova_dist("binomial_negativa", list(tamanho = tamanho, prob = prob))
}

#' @rdname distribuicoes
#' @export
dist_geometrica <- function(prob) {
  if (prob <= 0 || prob > 1) stop("`prob` deve estar em (0, 1].", call. = FALSE)
  nova_dist("geometrica", list(prob = prob))
}

#' @rdname distribuicoes
#' @param categorias Vetor com os valores/categorias possíveis.
#' @param prob Vetor opcional de probabilidades (mesmo tamanho que `categorias`).
#' @export
dist_categorica <- function(categorias, prob = NULL) {
  if (length(categorias) == 0) stop("`categorias` não pode ser vazio.", call. = FALSE)
  if (!is.null(prob)) {
    if (length(prob) != length(categorias)) {
      stop("`prob` deve ter o mesmo comprimento que `categorias`.", call. = FALSE)
    }
    if (any(prob < 0) || sum(prob) == 0) {
      stop("`prob` deve conter valores não-negativos com soma > 0.", call. = FALSE)
    }
    prob <- prob / sum(prob)
  }
  nova_dist("categorica", list(categorias = categorias, prob = prob))
}

#' @rdname distribuicoes
#' @param valor Valor constante a ser repetido.
#' @export
dist_constante <- function(valor) {
  if (length(valor) != 1) stop("`valor` deve ter comprimento 1.", call. = FALSE)
  nova_dist("constante", list(valor = valor))
}
