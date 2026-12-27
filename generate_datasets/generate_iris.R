# Carregamento das funcoes do pacote sintegra
lapply(list.files("R", full.names = TRUE), source)

# Leitura e traducao da base original Iris
dados_base <- data.frame(
  comprimento_sepala_cm = iris$Sepal.Length,
  largura_sepala_cm = iris$Sepal.Width,
  comprimento_petala_cm = iris$Petal.Length,
  largura_petala_cm = iris$Petal.Width,
  especie = as.character(iris$Species),
  stringsAsFactors = FALSE
)

# Geracao estratificada com 1000 observacoes por especie
especies <- unique(dados_base$especie)
partes <- list()

for (esp in especies) {
  sub_dados <- dados_base[dados_base$especie == esp, ]
  sint <- sintegra_copula(sub_dados, n = 1000, marginal = "empirica", semente = 42)
  sint$especie <- esp
  partes[[length(partes) + 1]] <- sint
}

iris_sintegra <- do.call(rbind, partes)
rownames(iris_sintegra) <- NULL
n_obs <- nrow(iris_sintegra)

# Variaveis geometricas e morfologicas
iris_sintegra$area_sepala_cm2 <- round(iris_sintegra$comprimento_sepala_cm * iris_sintegra$largura_sepala_cm, 3)
iris_sintegra$area_petala_cm2 <- round(iris_sintegra$comprimento_petala_cm * iris_sintegra$largura_petala_cm, 3)
iris_sintegra$razao_petala_sepala <- round(iris_sintegra$area_petala_cm2 / iris_sintegra$area_sepala_cm2, 3)

set.seed(42)
altura_base <- ifelse(
  iris_sintegra$especie == "virginica", 75,
  ifelse(iris_sintegra$especie == "versicolor", 60, 42)
)
iris_sintegra$altura_planta_cm <- round(
  altura_base + 4.5 * (iris_sintegra$comprimento_sepala_cm - mean(iris_sintegra$comprimento_sepala_cm)) +
    rnorm(n_obs, 0, 3.5), 1
)
iris_sintegra$diametro_flor_cm <- round(
  (iris_sintegra$comprimento_sepala_cm + iris_sintegra$comprimento_petala_cm) * 0.85 + rnorm(n_obs, 0, 0.4), 2
)
lambda_flores <- ifelse(iris_sintegra$especie == "virginica", 4, ifelse(iris_sintegra$especie == "versicolor", 3, 2))
iris_sintegra$numero_flores_haste <- pmax(1, rpois(n_obs, lambda = lambda_flores))

# Ecologia e janela temporal de floracao
iris_sintegra$habitat_predominante <- ifelse(
  iris_sintegra$especie == "setosa", "Pradaria umida",
  ifelse(iris_sintegra$especie == "versicolor", "Brejo e margem", "Area alagada")
)
iris_sintegra$periodo_floracao <- ifelse(
  iris_sintegra$especie == "setosa", "Primavera inicial", "Primavera tardia"
)
datas_flor <- seq(as.Date("2024-04-01"), as.Date("2024-07-31"), by = "day")
iris_sintegra$data_floracao <- sample(datas_flor, size = n_obs, replace = TRUE)

# Exportacao para a pasta do catalogo
if (!dir.exists("catalogo")) dir.create("catalogo", recursive = TRUE)
write.csv(iris_sintegra, "catalogo/iris_sintegra.csv", row.names = FALSE)
