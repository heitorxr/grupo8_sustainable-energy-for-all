


library(tidyverse)

source("R/dado_analise.R")

# Calcular as médias de cada indicador por região e ano
panorama_regional <- dados_analise %>%
  group_by(regiao, yr) %>%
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

# Criar tabela com valores arredondados
tabela_regional <- panorama_regional %>%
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


# Gráfico 1: participação renovável por região

grafico_participacao_regional <- ggplot(
  panorama_regional,
  aes(
    x = yr,
    y = participacao_renovavel_media,
    color = regiao
  )
) +
  geom_line(linewidth = 1) +
  geom_point(size = 1.8) +
  labs(
    title = "Participação de energia renovável por região",
    subtitle = "Média das localidades, entre 1990 e 2010",
    x = "Ano",
    y = "Participação renovável média (%)",
    color = "Região"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold"),
    legend.position = "bottom"
  )

# Exibir gráfico
print(grafico_participacao_regional)


# Gráfico 2: capacidade instalada por região

grafico_capacidade_regional <- ggplot(
  panorama_regional,
  aes(
    x = yr,
    y = capacidade_renovavel_media,
    color = regiao
  )
) +
  geom_line(linewidth = 1) +
  geom_point(size = 1.8) +
  labs(
    title = "Capacidade instalada de energia renovável por região",
    subtitle = "Média das localidades, entre 1990 e 2010",
    x = "Ano",
    y = "Capacidade média instalada (GW)",
    color = "Região"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold"),
    legend.position = "bottom"
  )

print(grafico_capacidade_regional)


# Gráfico 3: consumo de energia renovável por região

grafico_consumo_regional <- ggplot(
  panorama_regional,
  aes(
    x = yr,
    y = consumo_renovavel_medio,
    color = regiao
  )
) +
  geom_line(linewidth = 1) +
  geom_point(size = 1.8) +
  labs(
    title = "Consumo de energia renovável por região",
    subtitle = "Média das localidades, entre 1990 e 2010",
    x = "Ano",
    y = "Consumo renovável médio (%)",
    color = "Região"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold"),
    legend.position = "bottom"
  )

print(grafico_consumo_regional)


# Comparação regional: 1990 e 2009

comparacao_regional <- panorama_regional %>%
  filter(yr %in% c(1990, 2009)) %>%
  select(
    regiao,
    yr,
    participacao_renovavel_media,
    capacidade_renovavel_media,
    consumo_renovavel_medio
  ) %>%
  arrange(regiao, yr)

print(comparacao_regional, n = 10)
