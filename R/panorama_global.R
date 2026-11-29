library(tidyverse)
library(DT)
source("R/dado_analise.R")

dados_analise %>%
  summarise(
    primeiro_ano = min(yr, na.rm = TRUE),
    ultimo_ano = max(yr, na.rm = TRUE),
    localidades = n_distinct(country_code),
    observacoes = n()
  )


panorama_global <- dados_analise %>%
  group_by(yr) %>%
  summarise(
    participacao_renovavel_media = mean(
      perc_renewable_of_total_electricity_output,
      na.rm = TRUE
    ),
    n_participacao = sum(
      !is.na(perc_renewable_of_total_electricity_output)
    ),
    
    capacidade_renovavel_media = mean(
      renewable_energy_installed_capacity_gigawatts,
      na.rm = TRUE
    ),
    n_capacidade = sum(
      !is.na(renewable_energy_installed_capacity_gigawatts)
    ),
    
    consumo_renovavel_medio = mean(
      renewable_energy_consumption_tfec_pct,
      na.rm = TRUE
    ),
    n_consumo = sum(
      !is.na(renewable_energy_consumption_tfec_pct)
    ),
    
    localidades = n_distinct(country_code),
    .groups = "drop"
  )

tabela_panorama <- panorama_global %>%
  mutate(
    participacao_renovavel_media = round(
      participacao_renovavel_media, 2
    ),
    capacidade_renovavel_media = round(
      capacidade_renovavel_media, 3
    ),
    consumo_renovavel_medio = round(
      consumo_renovavel_medio, 2
    )
  )

#print(tabela_panorama, n = 21)

grafico_participacao <- ggplot(
  panorama_global,
  aes(
    x = yr,
    y = participacao_renovavel_media
  )
) +
  geom_line(
    color = "#238B70",
    linewidth = 1.2
  ) +
  geom_point(
    color = "#238B70",
    size = 2
  ) +
  labs(
    title = "Evolução da participação renovável",
    subtitle = "Média simples entre localidades (1990–2010)",
    x = "Ano",
    y = "Participação renovável média (%)",
    caption = "Fonte: Sustainable Energy for All / TidyTuesday"
  ) +
  theme_minimal()

#print(grafico_participacao)

grafico_capacidade <- ggplot(
  panorama_global,
  aes(
    x = yr,
    y = capacidade_renovavel_media
  )
) +
  geom_line(
    color = "#2878B5",
    linewidth = 1.2
  ) +
  geom_point(
    color = "#2878B5",
    size = 2
  ) +
  labs(
    title = "Evolução da capacidade renovável instalada",
    subtitle = "Média simples entre localidades (1990–2010)",
    x = "Ano",
    y = "Capacidade média instalada (GW)",
    caption = "Fonte: Sustainable Energy for All / TidyTuesday"
  ) +
  theme_minimal()

#print(grafico_capacidade)

grafico_consumo <- ggplot(
  panorama_global,
  aes(
    x = yr,
    y = consumo_renovavel_medio
  )
) +
  geom_line(
    color = "#D28A35",
    linewidth = 1.2
  ) +
  geom_point(
    color = "#D28A35",
    size = 2
  ) +
  labs(
    title = "Evolução do consumo de energia renovável",
    subtitle = "Média simples entre localidades (1990–2010)",
    x = "Ano",
    y = "Consumo renovável médio (% do consumo final)",
    caption = "Fonte: Sustainable Energy for All / TidyTuesday"
  ) +
  theme_minimal()

#print(grafico_consumo)



