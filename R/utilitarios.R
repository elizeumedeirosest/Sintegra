# ── UTILITÁRIOS DE FORMATAÇÃO NO CONSOLE (Padrão estatR) ─────────────────────

#' @noRd
.print_titulo <- function(titulo, w_sep = 78) {
  tit_formatado <- paste0("── ", titulo, " ")
  n_tracos <- w_sep - nchar(tit_formatado)
  if (n_tracos < 0) n_tracos <- 0
  linha_completa <- paste0(tit_formatado, strrep("─", n_tracos))
  cat(sprintf("\n\033[1;34m%s\033[0m\n\n", linha_completa))
}

#' @noRd
.print_topico <- function(texto) {
  cat(sprintf("  \033[1m▶ %s\033[0m\n", texto))
}

#' @noRd
.print_rodape <- function(w_sep = 78) {
  cat(sprintf("\033[1;34m%s\033[0m\n\n", strrep("─", w_sep)))
}
