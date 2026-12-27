# Carregamento das funcoes do pacote sintegra
lapply(list.files("R", full.names = TRUE), source)

# Leitura da base original Titanic
if (!requireNamespace("titanic", quietly = TRUE)) {
  stop("Instale o pacote titanic para rodar este script.")
}
bruto <- titanic::titanic_train

# Selecao das colunas relevantes e remocao de ausentes
dados_base <- data.frame(
  sobreviveu = bruto$Survived,
  classe = bruto$Pclass,
  sexo = bruto$Sex,
  idade = bruto$Age,
  irmaos_conjuges = bruto$SibSp,
  pais_filhos = bruto$Parch,
  tarifa = bruto$Fare,
  porto_embarque = bruto$Embarked,
  stringsAsFactors = FALSE
)
dados_base <- na.omit(dados_base[dados_base$porto_embarque != "", ])

# Geracao estratificada com 2500 observacoes por status de sobrevivencia
status_lista <- c(0, 1)
partes <- list()

for (st in status_lista) {
  sub_dados <- dados_base[dados_base$sobreviveu == st, ]
  sint <- sintegra_copula(sub_dados, n = 2500, marginal = "empirica", semente = 42)
  sint$sobreviveu <- ifelse(st == 1, "Sim", "Nao")
  partes[[length(partes) + 1]] <- sint
}

titanic_sintegra <- do.call(rbind, partes)
rownames(titanic_sintegra) <- NULL

# Ajustes e variaveis derivadas
titanic_sintegra$classe <- round(titanic_sintegra$classe, 0)
titanic_sintegra$sexo <- ifelse(titanic_sintegra$sexo == "female", "Feminino", "Masculino")
titanic_sintegra$idade <- round(pmax(0.5, titanic_sintegra$idade), 1)
titanic_sintegra$irmaos_conjuges <- round(pmax(0, titanic_sintegra$irmaos_conjuges), 0)
titanic_sintegra$pais_filhos <- round(pmax(0, titanic_sintegra$pais_filhos), 0)
titanic_sintegra$tarifa <- round(pmax(0, titanic_sintegra$tarifa), 2)

titanic_sintegra$tamanho_familia <- titanic_sintegra$irmaos_conjuges + titanic_sintegra$pais_filhos + 1
titanic_sintegra$viajando_sozinho <- ifelse(titanic_sintegra$tamanho_familia == 1, "Sim", "Nao")
titanic_sintegra$faixa_etaria <- ifelse(
  titanic_sintegra$idade < 12, "Crianca",
  ifelse(titanic_sintegra$idade < 18, "Adolescente",
    ifelse(titanic_sintegra$idade < 60, "Adulto", "Idoso"))
)

# Exportacao para a pasta do catalogo
if (!dir.exists("catalogo")) dir.create("catalogo", recursive = TRUE)
write.csv(titanic_sintegra, "catalogo/titanic_sintegra.csv", row.names = FALSE)
