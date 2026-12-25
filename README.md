<p align="center">
  <img src="logo/logo_sem_fundo.png" alt="Sintegra Logo" width="220" />
</p>

# Sintegra

**Laboratório de Geração e Simulação de Dados Sintéticos**

Pacote em R e catálogo aberto para geração, simulação e validação estatística de dados sintéticos com foco em transparência e reprodutibilidade.

## Instalação (em desenvolvimento)

```r
# devtools::install_local(".")
```

## Exemplo rápido

```r
library(sintegra)

# 1. Geração paramétrica (do zero)
espec <- definicao_variaveis(
  especie = dist_categorica(c("Adelie", "Gentoo"), prob = c(0.6, 0.4)),
  massa_g = dist_normal(media = 4200, dp = 800)
)
dados_param <- sintegra_parametrico(espec, n = 200, semente = 42)

# 2. Geração empírica (a partir de dados reais)
dados_emp <- sintegra_empirico(iris, n = 150, metodo = "kde", semente = 42)

# 3. Avaliação estatística
sintegra_avaliar(iris, dados_emp)
```
