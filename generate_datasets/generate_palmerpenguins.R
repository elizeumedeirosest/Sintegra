# Carregamento das funcoes do pacote sintegra
lapply(list.files("R", full.names = TRUE), source)

# Leitura da base original Palmer Penguins
if (!requireNamespace("palmerpenguins", quietly = TRUE)) {
  stop("Instale o pacote palmerpenguins para rodar este script.")
}
dados_reais <- as.data.frame(palmerpenguins::penguins)

# Comparacao entre os metodos disponiveis
comparacao <- sintegra_comparar(dados_reais, n = nrow(dados_reais), semente = 42)
print(comparacao)

# Geracao da versao sintetica final com o metodo de copula
palmerpenguins_sintegra <- sintegra_copula(dados_reais, n = nrow(dados_reais), marginal = "empirica", semente = 42)

# Avaliacao detalhada da base gerada
avaliacao <- sintegra_avaliar(dados_reais, palmerpenguins_sintegra)
print(avaliacao)

# Exportacao para a pasta do catalogo
if (!dir.exists("catalogo")) dir.create("catalogo", recursive = TRUE)
write.csv(palmerpenguins_sintegra, "catalogo/palmerpenguins_sintegra.csv", row.names = FALSE)
