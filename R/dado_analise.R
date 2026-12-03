# PROJETO: Sustainable Energy for All
# Arquivo: dados_analise.R
# Objetivo: preparar indicadores para o Shiny

library(tidyverse)

# Importar e classificar os dados
dados <- read_csv(
  "dados/brutos/energy_cleaned.csv",
  show_col_types = FALSE
)

source("R/agrupar_regioes.R")

resultado <- agrupar_regioes(dados)

# Selecionar indicadores principais
dados_analise <- resultado$paises %>%
  select(
    country_name,
    country_code,
    yr,
    regiao,
    perc_renewable_of_total_electricity_output,
    renewable_energy_installed_capacity_gigawatts,
    renewable_energy_consumption_tfec_pct,
    energy_intensity_level_primary_energy_megajoules_per_usd_2005_ppp,
    access_electricity_rural_pop_pct,
    energy_intensity_agricultural_sector_megajoules_per_usd_2005,
    access_electricity_urban_pop_pct,
    energy_intensity_industrial_sector_megajoules_per_usd_2005
  )

# Conferir a estrutura
#glimpse(dados_analise)

# Conferir as primeiras observações
#head(dados_analise)



# Calcular médias regionais por ano


evolucao_regional <- dados_analise %>%
  group_by(regiao, yr) %>%
  summarise(
    participacao_renovaveis = mean(
      perc_renewable_of_total_electricity_output,
      na.rm = TRUE
    ),
    localidades_disponiveis = sum(
      !is.na(perc_renewable_of_total_electricity_output)
    ),
    .groups = "drop"
  )

# Conferir resultado
#print(evolucao_regional, n = 30)



# Gráfico de evolução regional


grafico_evolucao <- ggplot(
  evolucao_regional,
  aes(
    x = yr,
    y = participacao_renovaveis,
    color = regiao
  )
) +
  geom_line(linewidth = 1) +
  geom_point(size = 1.5) +
  labs(
    title = "Participação de energias renováveis na geração elétrica",
    subtitle = "Média simples das localidades por região (1990–2010)",
    x = "Ano",
    y = "Participação (%)",
    color = "Região"
  ) +
  theme_minimal()

#print(grafico_evolucao)

diagnostico_2010 <- dados_analise %>%
  filter(yr %in% c(2009, 2010)) %>%
  group_by(regiao, yr) %>%
  summarise(
    localidades_disponiveis = sum(
      !is.na(perc_renewable_of_total_electricity_output)
    ),
    media = mean(
      perc_renewable_of_total_electricity_output,
      na.rm = TRUE
    ),
    mediana = median(
      perc_renewable_of_total_electricity_output,
      na.rm = TRUE
    ),
    minimo = min(
      perc_renewable_of_total_electricity_output,
      na.rm = TRUE
    ),
    maximo = max(
      perc_renewable_of_total_electricity_output,
      na.rm = TRUE
    ),
    .groups = "drop"
  )

#print(diagnostico_2010)

diagnostico_zeros <- dados_analise %>%
  filter(yr == 2010) %>%
  group_by(regiao) %>%
  summarise(
    total = sum(!is.na(
      perc_renewable_of_total_electricity_output
    )),
    zeros = sum(
      perc_renewable_of_total_electricity_output == 0,
      na.rm = TRUE
    ),
    positivos = sum(
      perc_renewable_of_total_electricity_output > 0,
      na.rm = TRUE
    ),
    percentual_zeros = zeros / total * 100,
    .groups = "drop"
  )

#print(diagnostico_zeros)

comparacao_anos <- dados_analise %>%
  filter(yr %in% c(2009, 2010)) %>%
  select(
    country_name,
    country_code,
    regiao,
    yr,
    valor = perc_renewable_of_total_electricity_output
  ) %>%
  pivot_wider(
    names_from = yr,
    values_from = valor,
    names_prefix = "ano_"
  ) %>%
  filter(
    !is.na(ano_2009),
    !is.na(ano_2010)
  ) %>%
  mutate(
    variacao = ano_2010 - ano_2009
  ) %>%
  arrange(variacao)

#print(comparacao_anos, n = 30)

indicadores_diagnostico <- c(
  "perc_renewable_of_total_electricity_output",
  "renewable_energy_installed_capacity_gigawatts",
  "renewable_energy_consumption_tfec_pct",
  "energy_intensity_level_primary_energy_megajoules_per_usd_2005_ppp",
  "access_electricity_rural_pop_pct",
  "energy_intensity_agricultural_sector_megajoules_per_usd_2005",
  "access_electricity_urban_pop_pct",
  "energy_intensity_industrial_sector_megajoules_per_usd_2005"
)

diagnostico_indicadores <- dados_analise %>%
  filter(yr %in% c(2009, 2010)) %>%
  select(regiao, yr, all_of(indicadores_diagnostico)) %>%
  pivot_longer(
    cols = all_of(indicadores_diagnostico),
    names_to = "indicador",
    values_to = "valor"
  ) %>%
  group_by(indicador, regiao, yr) %>%
  summarise(
    total = sum(!is.na(valor)),
    zeros = sum(valor == 0, na.rm = TRUE),
    percentual_zeros = zeros / total * 100,
    media = mean(valor, na.rm = TRUE),
    .groups = "drop"
  )

#print(diagnostico_indicadores, n = 50)

zeros_por_ano <- dados_analise %>%
  group_by(regiao, yr) %>%
  summarise(
    total = sum(!is.na(
      perc_renewable_of_total_electricity_output
    )),
    zeros = sum(
      perc_renewable_of_total_electricity_output == 0,
      na.rm = TRUE
    ),
    percentual_zeros = zeros / total * 100,
    .groups = "drop"
  )

# Visualizar os anos mais recentes (opcional)
# zeros_por_ano %>%
#   filter(yr >= 2005) %>%
#   print(n = 40)

grafico_zeros <- ggplot(
  zeros_por_ano,
  aes(
    x = yr,
    y = percentual_zeros,
    color = regiao
  )
) +
  geom_line(linewidth = 1) +
  geom_point(size = 1.5) +
  labs(
    title = "Proporção de localidades com valor zero",
    subtitle = "Participação renovável na geração elétrica (1990–2010)",
    x = "Ano",
    y = "Localidades com valor zero (%)",
    color = "Região"
  ) +
  theme_minimal()

#print(grafico_zeros)

paises_suspeitos <- dados_analise %>%
  filter(yr %in% c(2009, 2010)) %>%
  select(
    country_name,
    country_code,
    regiao,
    yr,
    participacao = perc_renewable_of_total_electricity_output,
    capacidade = renewable_energy_installed_capacity_gigawatts,
    consumo = renewable_energy_consumption_tfec_pct
  ) %>%
  pivot_wider(
    names_from = yr,
    values_from = c(participacao, capacidade, consumo),
    names_glue = "{.value}_{yr}"
  ) %>%
  filter(
    !is.na(participacao_2009),
    participacao_2009 > 0,
    participacao_2010 == 0
  ) %>%
  arrange(regiao, country_name)

#print(paises_suspeitos, n = 50)

resumo_suspeitos <- paises_suspeitos %>%
  summarise(
    total_paises = n(),
    
    capacidade_positiva = sum(
      capacidade_2010 > 0,
      na.rm = TRUE
    ),
    
    consumo_positivo = sum(
      consumo_2010 > 0,
      na.rm = TRUE
    ),
    
    capacidade_e_consumo_positivos = sum(
      capacidade_2010 > 0 &
        consumo_2010 > 0,
      na.rm = TRUE
    )
  )

#print(resumo_suspeitos)

# Visualização dos países suspeitos (opcional)
# paises_suspeitos %>%
#   filter(
#     capacidade_2010 > 0,
#     consumo_2010 > 0
#   ) %>%
#   select(
#     country_name,
#     regiao,
#     participacao_2009,
#     participacao_2010,
#     capacidade_2009,
#     capacidade_2010,
#     consumo_2009,
#     consumo_2010
#   ) %>%
#   print(n = 30)

diagnostico_consumo <- paises_suspeitos %>%
  summarise(
    total = n(),
    
    consumo_ausente = sum(is.na(consumo_2010)),
    
    consumo_zero = sum(
      consumo_2010 == 0,
      na.rm = TRUE
    ),
    
    consumo_positivo = sum(
      consumo_2010 > 0,
      na.rm = TRUE
    ),
    
    capacidade_positiva = sum(
      capacidade_2010 > 0,
      na.rm = TRUE
    )
  )

#print(diagnostico_consumo)

verificacao_geracao <- resultado$paises %>%
  filter(
    country_code %in% paises_suspeitos$country_code,
    yr %in% c(2009, 2010)
  ) %>%
  select(
    country_name,
    country_code,
    regiao,
    yr,
    participacao = perc_renewable_of_total_electricity_output,
    geracao_renovavel = renewable_energy_electricity_output_gigawatt_hours,
    geracao_total = total_electricity_output_gigawatt_hours
  ) %>%
  pivot_wider(
    names_from = yr,
    values_from = c(
      participacao,
      geracao_renovavel,
      geracao_total
    ),
    names_glue = "{.value}_{yr}"
  ) %>%
  arrange(regiao, country_name)

#print(verificacao_geracao, n = 40)

resumo_geracao <- verificacao_geracao %>%
  summarise(
    total_paises = n(),
    
    renovavel_zero_2010 = sum(
      geracao_renovavel_2010 == 0,
      na.rm = TRUE
    ),
    
    geracao_total_positiva_2010 = sum(
      geracao_total_2010 > 0,
      na.rm = TRUE
    ),
    
    geracao_total_zero_2010 = sum(
      geracao_total_2010 == 0,
      na.rm = TRUE
    ),
    
    geracao_total_ausente_2010 = sum(
      is.na(geracao_total_2010)
    )
  )

#print(resumo_geracao)

# verificacao_geracao %>%
#   select(
#     country_name,
#     geracao_renovavel_2009,
#     geracao_renovavel_2010,
#     geracao_total_2009,
#     geracao_total_2010
#   ) %>%
#   #print(n = 40)

diagnostico_base_2010 <- resultado$paises %>%
  filter(yr %in% c(2009, 2010)) %>%
  select(
    country_name,
    country_code,
    yr,
    geracao_renovavel =
      renewable_energy_electricity_output_gigawatt_hours,
    geracao_total =
      total_electricity_output_gigawatt_hours
  ) %>%
  pivot_wider(
    names_from = yr,
    values_from = c(geracao_renovavel, geracao_total),
    names_glue = "{.value}_{yr}"
  ) %>%
  summarise(
    localidades = n(),
    
    total_zero_2009 = sum(
      geracao_total_2009 == 0,
      na.rm = TRUE
    ),
    
    total_zero_2010 = sum(
      geracao_total_2010 == 0,
      na.rm = TRUE
    ),
    
    total_positivo_2009_zero_2010 = sum(
      geracao_total_2009 > 0 &
        geracao_total_2010 == 0,
      na.rm = TRUE
    )
  )

#print(diagnostico_base_2010)

localidades_zero_2010 <- resultado$paises %>%
  filter(yr %in% c(2009, 2010)) %>%
  select(
    country_name,
    country_code,
    yr,
    geracao_total =
      total_electricity_output_gigawatt_hours
  ) %>%
  pivot_wider(
    names_from = yr,
    values_from = geracao_total,
    names_prefix = "geracao_"
  ) %>%
  filter(
    geracao_2009 > 0,
    geracao_2010 == 0
  ) %>%
  arrange(country_name)

#print

distribuicao_zeros_regiao <- resultado$paises %>%
  filter(yr %in% c(2009, 2010)) %>%
  select(
    country_name,
    country_code,
    regiao,
    yr,
    geracao_total =
      total_electricity_output_gigawatt_hours
  ) %>%
  pivot_wider(
    names_from = yr,
    values_from = geracao_total,
    names_prefix = "geracao_"
  ) %>%
  filter(
    geracao_2009 > 0,
    geracao_2010 == 0
  ) %>%
  count(regiao, name = "localidades_afetadas") %>%
  mutate(
    percentual = round(
      localidades_afetadas / sum(localidades_afetadas) * 100,
      1
    )
  ) %>%
  arrange(desc(localidades_afetadas))

#print(distribuicao_zeros_regiao)

proporcao_afetada <- resultado$paises %>%
  filter(yr == 2009) %>%
  count(regiao, name = "total_localidades") %>%
  left_join(
    distribuicao_zeros_regiao,
    by = "regiao"
  ) %>%
  mutate(
    localidades_afetadas = coalesce(
      localidades_afetadas, 0L
    ),
    percentual_afetado = round(
      localidades_afetadas / total_localidades * 100,
      1
    )
  ) %>%
  arrange(desc(percentual_afetado))

#print(proporcao_afetada)

diagnostico_indicadores_2010 <- resultado$paises %>%
  filter(yr == 2010) %>%
  summarise(
    localidades = n(),
    
    geracao_total_zero = sum(
      total_electricity_output_gigawatt_hours == 0,
      na.rm = TRUE
    ),
    
    geracao_renovavel_zero = sum(
      renewable_energy_electricity_output_gigawatt_hours == 0,
      na.rm = TRUE
    ),
    
    consumo_renovavel_zero = sum(
      renewable_energy_consumption_terajoules == 0,
      na.rm = TRUE
    ),
    
    capacidade_renovavel_zero = sum(
      renewable_energy_installed_capacity_gigawatts == 0,
      na.rm = TRUE
    ),
    
    acesso_eletricidade_zero = sum(
      access_electricity_total_pop_pct == 0,
      na.rm = TRUE
    )
  )
