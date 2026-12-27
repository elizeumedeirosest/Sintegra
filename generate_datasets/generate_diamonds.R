# Carregamento das funcoes do pacote sintegra
lapply(list.files("R", full.names = TRUE), source)

# Leitura da base original Diamonds
if (!requireNamespace("ggplot2", quietly = TRUE)) {
  stop("Instale o pacote ggplot2 para rodar este script.")
}
dados_base <- as.data.frame(ggplot2::diamonds)

# Geracao estratificada com 1000 observacoes por tipo de corte
cortes <- levels(dados_base$cut)
partes <- list()

for (ct in cortes) {
  sub_dados <- dados_base[dados_base$cut == ct, ]
  sint <- sintegra_copula(sub_dados, n = 1000, marginal = "empirica", semente = 42)
  sint$cut <- ct
  partes[[length(partes) + 1]] <- sint
}

bruto <- do.call(rbind, partes)
rownames(bruto) <- NULL

# Traducao e adicao de variaveis derivadas
preco_usd <- round(bruto$price, 0)
quilates <- round(bruto$carat, 2)
comprimento_mm <- round(bruto$x, 2)
largura_mm <- round(bruto$y, 2)
altura_mm <- round(bruto$z, 2)

diamonds_sintegra <- data.frame(
  quilates = quilates,
  corte = as.character(bruto$cut),
  cor = as.character(bruto$color),
  clareza = as.character(bruto$clarity),
  profundidade_pct = round(bruto$depth, 1),
  tabela_pct = round(bruto$table, 1),
  preco_usd = preco_usd,
  comprimento_mm = comprimento_mm,
  largura_mm = largura_mm,
  altura_mm = altura_mm,
  volume_mm3 = round(comprimento_mm * largura_mm * altura_mm, 2),
  preco_por_quilate_usd = round(preco_usd / pmax(0.01, quilates), 2),
  preco_brl = round(preco_usd * 5.5, 2),
  stringsAsFactors = FALSE
)

# Exportacao para a pasta do catalogo
if (!dir.exists("catalogo")) dir.create("catalogo", recursive = TRUE)
write.csv(diamonds_sintegra, "catalogo/diamonds_sintegra.csv", row.names = FALSE)
