preparar_intensidade <- function(dados) {
  # Mantém os nomes em inglês e os valores exatamente como vieram da base.
  dados %>%
    select(
      country_name, country_code, regiao, yr,
      intensidade = energy_intensity_level_primary_energy_megajoules_per_usd_2005_ppp
    )
}

desenhar_intensidade <- function(dados) {
  # Ausências não viram zero; cada ponto mantém o valor original da localidade.
  desenho <- dados %>%
    filter(is.finite(intensidade)) %>%
    mutate(
      regiao = factor(regiao, levels = c("África", "Américas", "Ásia", "Europa", "Oceania")),
      texto = paste0(htmltools::htmlEscape(country_name), "<br>", regiao,
                     "<br>", formatC(intensidade, format = "f", digits = 2,
                                      decimal.mark = ","), " MJ/US$ (PPC de 2005)")
    )

  ggplot(desenho, aes(regiao, intensidade, group = regiao, text = texto)) +
    geom_boxplot(aes(regiao, intensidade), inherit.aes = FALSE,
                 outlier.shape = NA, fill = "#EDF8E9", colour = "#238B70", width = 0.6) +
    # O deslocamento é só visual e não altera os valores de intensidade.
    geom_point(position = position_jitter(width = 0.12, height = 0, seed = 1),
               colour = "#238B70", alpha = 0.65, size = 1.8) +
    coord_flip() +
    labs(x = NULL, y = "MJ/US$ (PPC de 2005)") +
    theme_minimal()
}

resumir_intensidade <- function(dados) {
  # Cada localidade com valor finito conta uma vez; zero continua válido.
  dados %>%
    group_by(regiao) %>%
    summarise(
      localidades = sum(is.finite(intensidade)),
      ausentes = sum(!is.finite(intensidade)),
      q1 = quantile(intensidade[is.finite(intensidade)], 0.25, names = FALSE),
      mediana = median(intensidade[is.finite(intensidade)]),
      q3 = quantile(intensidade[is.finite(intensidade)], 0.75, names = FALSE),
      .groups = "drop"
    ) %>%
    arrange(regiao)
}

intensidade_ui <- function(id, dados) {
  ns <- shiny::NS(id)
  regioes <- sort(unique(dados$regiao))
  anos <- sort(unique(dados$yr))
  shiny::tabPanel(
    "Intensidade energética",
    shiny::h2("Intensidade energética"),
    shiny::p("Compare a distribuição da energia primária utilizada por unidade de PIB entre as cinco macrorregiões."),
    shiny::sidebarLayout(
      shiny::sidebarPanel(
        shiny::sliderInput(ns("ano"), "Ano", min = min(anos), max = max(anos),
                           value = if (2009 %in% anos) 2009 else max(anos), step = 1, sep = ""),
        shiny::checkboxGroupInput(ns("regioes"), "Macrorregiões", regioes, selected = regioes)
      ),
      shiny::mainPanel(
        shiny::h3(shiny::textOutput(ns("titulo"))),
        plotly::plotlyOutput(ns("grafico"), height = "360px"),
        shiny::p(shiny::textOutput(ns("cobertura"))),
        shiny::p("A caixa vai de Q1 a Q3 e a linha indica a mediana. Os pontos mostram as localidades com dados; passe o mouse para identificá-las."),
        shiny::hr(),
        shiny::h3("Resumo por macrorregião"),
        DT::DTOutput(ns("tabela")),
        shiny::p("A intensidade também depende da estrutura econômica e não deve ser interpretada isoladamente como eficiência."),
        shiny::tags$small("Fonte: Sustainable Energy for All. Unidade da base: MJ/US$ (PPC de 2005). Implementação com apoio de IA.")
      )
    )
  )
}

intensidade_server <- function(id, dados) {
  preparados <- preparar_intensidade(dados)
  shiny::moduleServer(id, function(input, output, session) {
    # Os filtros alteram apenas esta aba, sem recalcular os indicadores anteriores.
    recorte <- shiny::reactive({
      shiny::req(input$ano)
      preparados %>% filter(yr == input$ano, regiao %in% input$regioes)
    })
    resumo <- shiny::reactive(resumir_intensidade(recorte()))

    output$titulo <- shiny::renderText(paste("Distribuição em", input$ano))
    output$grafico <- plotly::renderPlotly({
      atual <- recorte()
      shiny::validate(
        shiny::need(length(input$regioes) > 0, "Selecione pelo menos uma macrorregião."),
        shiny::need(any(is.finite(atual$intensidade)), "Sem valores disponíveis para esta seleção.")
      )
      plotly::ggplotly(desenhar_intensidade(atual), tooltip = "text") %>%
        plotly::config(displaylogo = FALSE,
                       modeBarButtons = list(c("zoom2d", "pan2d", "zoomIn2d",
                                                "zoomOut2d", "autoScale2d")))
    })

    output$cobertura <- shiny::renderText({
      atual <- recorte()
      if (length(input$regioes) == 0) return("Selecione pelo menos uma macrorregião.")
      disponiveis <- sum(is.finite(atual$intensidade))
      paste0(disponiveis, " de ", nrow(atual), " localidades têm dados; ",
             nrow(atual) - disponiveis, " sem dados.")
    })

    output$tabela <- DT::renderDT({
      tabela <- resumo() %>% transmute(
        Região = regiao, `Com dados` = localidades, `Sem dados` = ausentes,
        Q1 = q1, Mediana = mediana, Q3 = q3
      )
      DT::datatable(tabela, rownames = FALSE,
                    options = list(dom = "t", paging = FALSE, scrollX = TRUE)) %>%
        DT::formatRound(c("Q1", "Mediana", "Q3"), digits = 2, dec.mark = ",", mark = ".")
    })
  })
}
