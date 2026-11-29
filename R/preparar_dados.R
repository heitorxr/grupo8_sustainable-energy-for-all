

# PROJETO: Sustainable Energy for All
# Arquivo: preparar_dados.R
# Objetivo: importar, classificar e explorar os dados

library(tidyverse)

dados <- read_csv("dados/brutos/energy_cleaned.csv")

# Carregar função de classificação regional
source("R/agrupar_regioes.R")

# Classificar localidades
resultado <- agrupar_regioes(dados)

# Conferir distribuição regional
resultado$paises %>%
  count(regiao, name = "observacoes")

# Analisar valores ausentes
resultado$paises %>%
  summarise(
    across(
      where(is.numeric),
      ~ sum(is.na(.x))
    )
  ) %>%
  pivot_longer(
    everything(),
    names_to = "indicador",
    values_to = "ausentes"
  ) %>%
  arrange(desc(ausentes))

# Verificar duplicidades
resultado$paises %>%
  count(country_code, yr) %>%
  filter(n > 1)

# Calcular disponibilidade dos indicadores
disponibilidade <- resultado$paises %>%
  summarise(
    across(
      where(is.numeric),
      ~ sum(!is.na(.x))
    )
  ) %>%
  pivot_longer(
    everything(),
    names_to = "indicador",
    values_to = "disponiveis"
  ) %>%
  mutate(
    percentual = round(
      disponiveis / nrow(resultado$paises) * 100,
      1
    )
  ) %>%
  arrange(desc(percentual))

# Exibir disponibilidade
#print(disponibilidade, n = 50)



# Disponibilidade dos indicadores por região


indicadores_selecionados <- c(
  "perc_renewable_of_total_electricity_output",
  "renewable_energy_installed_capacity_gigawatts",
  "renewable_energy_electricity_output_gigawatt_hours",
  "share_of_renewable_capacity_in_total_capacity_pct",
  "renewable_energy_consumption_tfec_pct",
  "energy_intensity_level_primary_energy_megajoules_per_usd_2005_ppp",
  "hydro_energy_consumption_terajoules"
)

disponibilidade_regional <- resultado$paises %>%
  group_by(regiao) %>%
  summarise(
    across(
      all_of(indicadores_selecionados),
      ~ round(mean(!is.na(.x)) * 100, 1)
    ),
    .groups = "drop"
  )

#print(disponibilidade_regional)

# Exibir todas as colunas da disponibilidade regional
print(disponibilidade_regional, width = Inf)

cobertura_anual <- resultado$paises %>%
  group_by(regiao, yr) %>%
  summarise(
    across(
      all_of(indicadores_selecionados[1:4]),
      ~ round(mean(!is.na(.x)) * 100, 1)
    ),
    .groups = "drop"
  )

#print(cobertura_anual, n = 30, width = Inf)
