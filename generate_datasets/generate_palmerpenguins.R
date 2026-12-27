# Carregamento das funcoes do pacote sintegra
lapply(list.files("R", full.names = TRUE), source)

# Leitura da base bruta para incluir isotopos estaveis
if (!requireNamespace("palmerpenguins", quietly = TRUE)) {
  stop("Instale o pacote palmerpenguins para rodar este script.")
}
bruto <- as.data.frame(palmerpenguins::penguins_raw)

# Selecao e traducao das colunas relevantes
dados_base <- data.frame(
  especie = sub(" .*", "", bruto$Species),
  ilha = bruto$Island,
  comprimento_bico_mm = bruto$`Culmen Length (mm)`,
  profundidade_bico_mm = bruto$`Culmen Depth (mm)`,
  comprimento_nadadeira_mm = bruto$`Flipper Length (mm)`,
  massa_corporal_g = bruto$`Body Mass (g)`,
  sexo = tolower(bruto$Sex),
  delta_15_n = bruto$`Delta 15 N (o/oo)`,
  delta_13_c = bruto$`Delta 13 C (o/oo)`,
  stringsAsFactors = FALSE
)
dados_base <- na.omit(dados_base)

# Geracao estratificada com 1000 por especie e 500 por sexo
especies <- c("Adelie", "Chinstrap", "Gentoo")
sexos <- c("female", "male")
partes <- list()

for (esp in especies) {
  for (sx in sexos) {
    sub_dados <- dados_base[dados_base$especie == esp & dados_base$sexo == sx, ]
    sint <- sintegra_copula(sub_dados, n = 500, marginal = "empirica", semente = 42)
    sint$especie <- esp
    sint$sexo <- ifelse(sx == "female", "femea", "macho")
    partes[[length(partes) + 1]] <- sint
  }
}

palmerpenguins_sintegra <- do.call(rbind, partes)
rownames(palmerpenguins_sintegra) <- NULL
n_obs <- nrow(palmerpenguins_sintegra)

# Variaveis derivadas de morfologia
palmerpenguins_sintegra$razao_bico <- round(
  palmerpenguins_sintegra$comprimento_bico_mm / palmerpenguins_sintegra$profundidade_bico_mm, 3
)
palmerpenguins_sintegra$indice_massa_nadadeira <- round(
  palmerpenguins_sintegra$massa_corporal_g / (palmerpenguins_sintegra$comprimento_nadadeira_mm^2), 4
)

set.seed(42)
base_comp <- ifelse(
  palmerpenguins_sintegra$especie == "Gentoo", 78,
  ifelse(palmerpenguins_sintegra$especie == "Chinstrap", 71, 69)
)
ajuste_nad <- 0.18 * (palmerpenguins_sintegra$comprimento_nadadeira_mm - mean(palmerpenguins_sintegra$comprimento_nadadeira_mm))
ajuste_massa <- 0.002 * (palmerpenguins_sintegra$massa_corporal_g - mean(palmerpenguins_sintegra$massa_corporal_g))
palmerpenguins_sintegra$comprimento_total_cm <- round(
  base_comp + ajuste_nad + ajuste_massa + rnorm(n_obs, 0, 1.8), 1
)
palmerpenguins_sintegra$envergadura_cm <- round(
  (palmerpenguins_sintegra$comprimento_nadadeira_mm * 0.24) + rnorm(n_obs, 0, 1.2), 1
)
palmerpenguins_sintegra$largura_bico_mm <- round(
  (palmerpenguins_sintegra$profundidade_bico_mm * 0.72) + rnorm(n_obs, 0, 0.8), 2
)

# Variaveis de forrageamento e ecologia
prof_base <- ifelse(palmerpenguins_sintegra$especie == "Gentoo", 75, 32)
palmerpenguins_sintegra$profundidade_mergulho_m <- round(
  pmax(5, prof_base + 0.01 * (palmerpenguins_sintegra$massa_corporal_g - mean(palmerpenguins_sintegra$massa_corporal_g)) + rnorm(n_obs, 0, 10)), 1
)
palmerpenguins_sintegra$duracao_mergulho_s <- round(
  pmax(20, 45 + 1.4 * palmerpenguins_sintegra$profundidade_mergulho_m + rnorm(n_obs, 0, 12)), 1
)
palmerpenguins_sintegra$duracao_viagem_h <- round(
  pmax(1.5, 6 + 0.04 * palmerpenguins_sintegra$profundidade_mergulho_m + rnorm(n_obs, 0, 1.5)), 2
)
palmerpenguins_sintegra$velocidade_natacao_ms <- round(
  pmax(1.2, 1.8 + 0.008 * (palmerpenguins_sintegra$comprimento_nadadeira_mm - 180) + rnorm(n_obs, 0, 0.15)), 2
)
palmerpenguins_sintegra$distancia_forrageamento_km <- round(
  pmax(2, palmerpenguins_sintegra$duracao_viagem_h * palmerpenguins_sintegra$velocidade_natacao_ms * 1.1 + rnorm(n_obs, 0, 2)), 2
)
palmerpenguins_sintegra$dieta_principal <- ifelse(
  palmerpenguins_sintegra$delta_15_n >= 9.0, "Peixes",
  ifelse(palmerpenguins_sintegra$delta_13_c >= -25.0, "Lulas", "Krill")
)

# Coordenadas geograficas reais das ilhas do Arquipelago Palmer
ilhas_coords <- data.frame(
  ilha = c("Biscoe", "Dream", "Torgersen"),
  lat = c(-65.433, -64.733, -64.766),
  lon = c(-65.500, -64.233, -64.083)
)
coords_lista <- lapply(seq_len(n_obs), function(i) {
  ancora <- ilhas_coords[ilhas_coords$ilha == as.character(palmerpenguins_sintegra$ilha[i]), ]
  sintegra_espacial_pontos(ancora, n = 1, raio_km = 2, semente = 42 + i)
})
coords_df <- do.call(rbind, coords_lista)
palmerpenguins_sintegra$lat <- round(coords_df$lat, 5)
palmerpenguins_sintegra$lon <- round(coords_df$lon, 5)

# Data de coleta na temporada reprodutiva antartica
datas_temporada <- seq(as.Date("2008-11-01"), as.Date("2009-02-28"), by = "day")
palmerpenguins_sintegra$data_coleta <- sample(datas_temporada, size = n_obs, replace = TRUE)

# Exportacao para a pasta do catalogo
if (!dir.exists("catalogo")) dir.create("catalogo", recursive = TRUE)
write.csv(palmerpenguins_sintegra, "catalogo/palmerpenguins_sintegra.csv", row.names = FALSE)
