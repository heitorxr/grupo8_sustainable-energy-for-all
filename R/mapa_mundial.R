indicadores_mapa <- tibble::tribble(
  ~indicador, ~rotulo, ~unidade,
  "perc_renewable_of_total_electricity_output",
  "Participação renovável na geração elétrica", "%",
  "renewable_energy_installed_capacity_gigawatts",
  "Capacidade instalada de energia renovável", "GW",
  "renewable_energy_consumption_tfec_pct",
  "Participação renovável no consumo final", "%"
)

preparar_dados_mapa <- function(dados) {
  # Empilha somente os indicadores usados por Rafael, sem alterar zeros ou NAs.
  dados %>%
    select(country_name, country_code, regiao, yr,
           all_of(indicadores_mapa$indicador)) %>%
    pivot_longer(
      cols = all_of(indicadores_mapa$indicador),
      names_to = "indicador", values_to = "valor"
    )
}

preparar_malha_mapa <- function(dados) {
  # As unidades cartográficas separam territórios como Guiana Francesa e Réunion.
  malha <- rnaturalearth::ne_countries(
    scale = 50, type = "map_units", returnclass = "sf"
  )
  codigos <- unique(dados$country_code)

  # O código do Banco Mundial resolve nomes históricos sem mudar a base.
  malha %>%
    mutate(
      country_code = case_when(
        gu_a3 %in% codigos ~ gu_a3,
        wb_a3 %in% codigos ~ wb_a3,
        iso_a3_eh %in% codigos ~ iso_a3_eh,
        iso_a3_eh == "PSE" & "WBG" %in% codigos ~ "WBG",
        TRUE ~ NA_character_
      ),
      nome_mapa = coalesce(name_pt, name)
    ) %>%
    select(country_code, nome_mapa)
}

desenhar_mapa <- function(malha, dados, ano, coluna) {
  indicador <- indicadores_mapa %>% filter(indicador == coluna)
  stopifnot(nrow(indicador) == 1L)
  unidade <- indicador$unidade
  rotulo <- indicador$rotulo
  recorte <- dados %>% filter(yr == ano, indicador == coluna)
  stopifnot(!anyDuplicated(recorte$country_code))

  # Mantém a mesma escala ao trocar de ano, para permitir a comparação visual.
  limite <- if (unidade == "%") 100 else {
    max(dados$valor[dados$indicador == coluna], na.rm = TRUE)
  }
  desenho <- malha %>%
    left_join(recorte, by = "country_code", na_matches = "never") %>%
    mutate(
      nome = coalesce(country_name, nome_mapa),
      numero = trimws(formatC(valor, format = "fg", digits = 4,
                             decimal.mark = ",", big.mark = ".")),
      medida = if_else(is.na(valor), "Sem dados",
                       paste(numero, .env$unidade)),
      texto = paste0(htmltools::htmlEscape(nome), "<br>Ano: ", ano,
                     "<br>", .env$rotulo, ": ", medida)
    )

  # A cor representa o valor de cada localidade, não a média de sua região.
  ggplot(desenho, aes(fill = valor, text = texto)) +
    geom_sf(colour = "white", linewidth = 0.15) +
    coord_sf() +
    scale_fill_gradient(
      low = "#EDF8E9", high = "#238B70",
      limits = c(0, limite), na.value = "#D9D9D9",
      name = unidade,
      labels = scales::label_number(decimal.mark = ",", big.mark = ".")
    ) +
    labs(x = NULL, y = NULL) +
    theme_void() +
    theme(legend.position = "right",
          plot.margin = margin(5, 5, 5, 5))
}

mapa_mundial_ui <- function(id, anos) {
  ns <- shiny::NS(id)
  escolhas <- setNames(
    indicadores_mapa$indicador,
    paste0(indicadores_mapa$rotulo, " (", indicadores_mapa$unidade, ")")
  )
  shiny::tabPanel(
    "Mapa mundial",
    shiny::h2("Mapa mundial"),
    shiny::p("Explore os indicadores da análise regional por país ou território."),
    shiny::sidebarLayout(
      shiny::sidebarPanel(
        shiny::selectInput(ns("indicador"), "Selecione o indicador:", escolhas),
        shiny::sliderInput(
          ns("ano"), "Selecione o ano:", min = min(anos), max = max(anos),
          value = if (2009 %in% anos) 2009 else max(anos), step = 1, sep = ""
        )
      ),
      shiny::mainPanel(
        shiny::h3(shiny::textOutput(ns("titulo"))),
        shiny::conditionalPanel(
          condition = "input.ano == 2010", ns = ns,
          shiny::wellPanel(
            shiny::strong("Atenção: dados de 2010"),
            shiny::p("O ano de 2010 apresenta redução na disponibilidade de dados ",
                     "e possíveis inconsistências nos registros. ",
                     "Interprete os resultados com cautela.")
          )
        ),
        plotly::plotlyOutput(ns("mapa"), height = "430px"),
        shiny::p(shiny::textOutput(ns("cobertura"))),
        shiny::p("Cinza indica falta de dados. Os valores iguais a zero foram mantidos."),
        shiny::tags$small("Malha: Natural Earth. As fronteiras não mudam com o ano escolhido."),
        shiny::hr(),
        shiny::h3("Tabela de dados"),
        DT::DTOutput(ns("tabela")),
        shiny::tags$p(
          class = "text-muted",
          shiny::tags$small(shiny::textOutput(ns("sem_contorno"), inline = TRUE))
        )
      )
    )
  )
}

mapa_mundial_server <- function(id, dados) {
  longo <- preparar_dados_mapa(dados)
  malha <- preparar_malha_mapa(dados)
  codigos_malha <- unique(malha$country_code)
  fora_malha <- dados %>%
    distinct(country_code, country_name) %>%
    filter(!country_code %in% codigos_malha)

  shiny::moduleServer(id, function(input, output, session) {
    # A seleção usa os valores da base, sem recalcular as médias regionais.
    recorte <- shiny::reactive({
      shiny::req(input$ano, input$indicador)
      longo %>% filter(yr == input$ano, indicador == input$indicador)
    })

    output$titulo <- shiny::renderText({
      shiny::req(input$indicador, input$ano)
      rotulo <- indicadores_mapa$rotulo[match(input$indicador, indicadores_mapa$indicador)]
      paste(rotulo, "em", input$ano)
    })

    output$mapa <- plotly::renderPlotly({
      shiny::req(input$ano, input$indicador)
      grafico <- desenhar_mapa(malha, longo, input$ano, input$indicador)
      # É a conversão de ggplot2 para plotly apresentada nos slides da aula.
      plotly::ggplotly(grafico, tooltip = "text") %>%
        plotly::config(
          displaylogo = FALSE,
          modeBarButtons = list(c("zoom2d", "pan2d", "zoomIn2d",
                                  "zoomOut2d", "autoScale2d"))
        )
    })

    output$cobertura <- shiny::renderText({
      atual <- recorte()
      com_dados <- !is.na(atual$valor)
      no_mapa <- com_dados & atual$country_code %in% codigos_malha
      paste0(sum(com_dados), " de ", nrow(atual),
             " localidades têm dados; ", sum(no_mapa), " aparecem no mapa.")
    })

    output$sem_contorno <- shiny::renderText({
      if (nrow(fora_malha) == 0) return("")
      paste0("Sem contorno nesta malha: ",
             paste(fora_malha$country_name, collapse = ", "),
             ". Essas localidades continuam na tabela.")
    })

    output$tabela <- DT::renderDT({
      tabela <- recorte() %>%
        arrange(country_name) %>%
        transmute(
          Localidade = country_name, Código = country_code,
          Região = regiao, Valor = valor,
          Situação = case_when(
            is.na(valor) ~ "Sem dados",
            !country_code %in% codigos_malha ~ "Sem contorno",
            TRUE ~ "No mapa"
          )
        )
      # A tabela inclui também localidades que não têm contorno na malha.
      DT::datatable(tabela, rownames = FALSE,
                    options = list(pageLength = 10, scrollX = TRUE)) %>%
        DT::formatSignif("Valor", digits = 4, mark = ".", dec.mark = ",")
    })
  })
}
