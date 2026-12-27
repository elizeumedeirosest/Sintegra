# Carregamento das funcoes do pacote sintegra
lapply(list.files("R", full.names = TRUE), source)

# Leitura da base original Mtcars
dados_base <- mtcars

# Geracao estratificada com 1000 observacoes por numero de cilindros
cilindros <- sort(unique(dados_base$cyl))
partes <- list()

for (c_val in cilindros) {
  sub_dados <- dados_base[dados_base$cyl == c_val, ]
  sint <- sintegra_copula(sub_dados, n = 1000, marginal = "empirica", semente = 42)
  sint$cyl <- c_val
  partes[[length(partes) + 1]] <- sint
}

bruto <- do.call(rbind, partes)
rownames(bruto) <- NULL
n_obs <- nrow(bruto)

# Traducao e conversao de unidades para o sistema metrico
peso_kg <- round(bruto$wt * 453.592, 1)
km_l <- round(bruto$mpg * 0.425144, 2)
potencia_hp <- round(bruto$hp, 0)

set.seed(42)
torque_nm <- round(potencia_hp * 1.35 + bruto$cyl * 12 + rnorm(n_obs, 0, 15), 1)
vel_max_kmh <- round(125 + 0.35 * potencia_hp - 0.015 * peso_kg + rnorm(n_obs, 0, 6), 1)
capacidade_tanque_l <- round(pmax(35, 42 + bruto$cyl * 4.5 + rnorm(n_obs, 0, 4)), 1)
autonomia_km <- round(capacidade_tanque_l * km_l, 0)

tipo_tracao <- ifelse(bruto$cyl == 8, "Traseira", ifelse(bruto$am >= 0.5, "Dianteira", "Integral"))
pais_fabricacao <- ifelse(bruto$cyl == 8, "EUA", ifelse(bruto$am >= 0.5, "Japao", "Europa"))
datas_teste <- seq(as.Date("1973-01-01"), as.Date("1974-12-31"), by = "day")

mtcars_sintegra <- data.frame(
  km_l = km_l,
  cilindros = bruto$cyl,
  cilindrada_pol3 = round(bruto$disp, 1),
  potencia_hp = potencia_hp,
  relacao_eixo = round(bruto$drat, 2),
  peso_kg = peso_kg,
  tempo_quarto_milha_s = round(bruto$qsec, 2),
  motor_v_ou_linha = ifelse(bruto$vs >= 0.5, "Em linha", "Em V"),
  transmissao = ifelse(bruto$am >= 0.5, "Manual", "Automatico"),
  marchas = round(bruto$gear, 0),
  carburadores = round(bruto$carb, 0),
  peso_potencia_kg_hp = round(peso_kg / potencia_hp, 2),
  torque_nm = torque_nm,
  vel_max_kmh = vel_max_kmh,
  capacidade_tanque_l = capacidade_tanque_l,
  autonomia_km = autonomia_km,
  tipo_tracao = tipo_tracao,
  pais_fabricacao = pais_fabricacao,
  data_teste = sample(datas_teste, size = n_obs, replace = TRUE),
  stringsAsFactors = FALSE
)

# Exportacao para a pasta do catalogo
if (!dir.exists("catalogo")) dir.create("catalogo", recursive = TRUE)
write.csv(mtcars_sintegra, "catalogo/mtcars_sintegra.csv", row.names = FALSE)
