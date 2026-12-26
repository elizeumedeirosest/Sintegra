# Carregamento das funcoes do pacote sintegra
lapply(list.files("R", full.names = TRUE), source)

# Leitura da base original Mtcars
dados_reais <- mtcars

# Comparacao entre os metodos disponiveis
comparacao <- sintegra_comparar(dados_reais, n = nrow(dados_reais), semente = 42)
print(comparacao)

# Geracao da versao sintetica final com o metodo de copula
mtcars_sintegra <- sintegra_copula(dados_reais, n = nrow(dados_reais), marginal = "empirica", semente = 42)

# Avaliacao detalhada da base gerada
avaliacao <- sintegra_avaliar(dados_reais, mtcars_sintegra)
print(avaliacao)

# Exportacao para a pasta do catalogo
if (!dir.exists("catalogo")) dir.create("catalogo", recursive = TRUE)
write.csv(mtcars_sintegra, "catalogo/mtcars_sintegra.csv", row.names = FALSE)
