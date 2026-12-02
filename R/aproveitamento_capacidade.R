preparar_aproveitamento <- function(paises) {
  stopifnot(!anyDuplicated(paises[c("country_code", "yr")]))
  paises %>%
    transmute(country_name, country_code, regiao, yr,
              geracao = renewable_energy_electricity_output_gigawatt_hours,
              capacidade = renewable_energy_installed_capacity_gigawatts,
              horas = 24 * (365 + lubridate::leap_year(yr)),
              fator = if_else(is.finite(capacidade) & capacidade > 0 &
                                is.finite(geracao) & geracao >= 0,
                              100 * geracao / (horas * capacidade), NA_real_),
              situacao = case_when(
                !is.finite(capacidade) ~ "Capacidade ausente",
                capacidade == 0 ~ "Capacidade zero",
                capacidade < 0 ~ "Capacidade negativa",
                !is.finite(geracao) ~ "Geração ausente",
                geracao < 0 ~ "Geração negativa",
                geracao == 0 ~ "Geração registrada como zero",
                fator > 100 ~ "Acima de 100%",
                TRUE ~ "Comparável"
              ),
              comparavel = if_else(situacao == "Comparável", fator, NA_real_)) %>%
    group_by(regiao, yr) %>%
    mutate(mediana = median(comparavel, na.rm = TRUE),
           localidades = sum(!is.na(comparavel))) %>%
    ungroup() %>% arrange(country_code, yr)
}

grafico_aproveitamento <- function(dados, comparar) {
  series <- transmute(dados, yr, serie = "Localidade", valor = comparavel)
  if (comparar) {
    series <- bind_rows(series, transmute(dados, yr, serie = "Mediana regional", valor = mediana))
  }
  # Conectar apenas anos consecutivos com valores comparáveis.
  pontos <- filter(series, is.finite(valor)) %>% arrange(serie, yr) %>%
    group_by(serie) %>% mutate(proximo = lead(yr), seguinte = lead(valor)) %>% ungroup()
  ggplot(pontos, aes(yr, valor, colour = serie)) +
    geom_segment(data = filter(pontos, proximo == yr + 1),
                 aes(xend = proximo, yend = seguinte)) +
    geom_point(aes(shape = serie), size = 2.3) +
    scale_colour_manual(values = c("Localidade" = "#238B70", "Mediana regional" = "#845638")) +
    scale_x_continuous(limits = range(dados$yr) + c(-0.25, 0.25),
                       breaks = intersect(pretty(range(dados$yr)), dados$yr)) +
    labs(x = "Ano", y = "Fator de capacidade aparente (%)", colour = NULL, shape = NULL) +
    theme_minimal() + theme(legend.position = "bottom")
}

aproveitamento_ui <- function(id, dados) {
  ns <- shiny::NS(id)
  regioes <- sort(unique(dados$regiao))
  anos <- range(dados$yr)
  shiny::tabPanel("Aproveitamento da capacidade",
    shiny::h2("Aproveitamento da capacidade elétrica renovável"),
    shiny::p("Como a geração anual se compara ao que a capacidade instalada permitiria gerar em operação contínua?"),
    shiny::sidebarLayout(
      shiny::sidebarPanel(
        shiny::selectInput(ns("regiao"), "Região", regioes, selected = "Américas"),
        shiny::selectInput(ns("local"), "Localidade", choices = NULL),
        shiny::sliderInput(ns("periodo"), "Período", min = anos[1], max = anos[2],
                           value = anos, step = 1, sep = ""),
        shiny::checkboxInput(ns("comparar"), "Exibir mediana regional", TRUE)
      ),
      shiny::mainPanel(
        shiny::h3(shiny::textOutput(ns("titulo"))),
        shiny::plotOutput(ns("grafico"), height = "320px"),
        shiny::wellPanel(shiny::textOutput(ns("variacao"))),
        shiny::p("O cálculo considera as horas do ano, incluindo anos bissextos. A capacidade anual pode incluir instalações que operaram por apenas parte do ano."),
        shiny::p("As séries e a variação usam fatores positivos de até 100%. A mediana dá o mesmo peso a cada localidade com valor comparável. Consulte na tabela as lacunas, os zeros registrados e os valores acima de 100%."),
        shiny::hr(), shiny::h3("Geração, capacidade e cobertura anual"),
        DT::DTOutput(ns("tabela"))
      )
    )
  )
}

aproveitamento_server <- function(id, dados) {
  shiny::moduleServer(id, function(input, output, session) {
    shiny::observeEvent(input$regiao, {
      locais <- dados %>% filter(regiao == input$regiao) %>%
        distinct(country_code, country_name) %>% arrange(country_name)
      selecao <- if ("BRA" %in% locais$country_code) "BRA" else first(locais$country_code)
      shiny::updateSelectInput(session, "local", choices = setNames(locais$country_code, locais$country_name),
                               selected = selecao)
    })
    recorte <- shiny::reactive({
      shiny::req(input$local, input$periodo, input$regiao)
      atual <- filter(dados, regiao == input$regiao, country_code == input$local,
                      between(yr, input$periodo[1], input$periodo[2]))
      shiny::req(nrow(atual) > 0)
      atual
    })
    output$titulo <- shiny::renderText(paste("Evolução em", first(recorte()$country_name)))
    output$grafico <- shiny::renderPlot({
      d <- recorte()
      comparar <- isTRUE(input$comparar)
      shiny::validate(shiny::need(any(is.finite(d$comparavel)) ||
                                    (comparar && any(is.finite(d$mediana))),
                                  "Sem valores comparáveis nesta seleção. Consulte a tabela."))
      grafico_aproveitamento(d, comparar)
    })
    output$variacao <- shiny::renderText({
      v <- filter(recorte(), is.finite(comparavel))
      if (nrow(v) < 2) return("A variação exige pelo menos dois anos comparáveis para a localidade.")
      diferenca <- last(v$comparavel) - first(v$comparavel)
      paste0("Variação de ", first(v$yr), " a ", last(v$yr), ": ",
             formatC(diferenca, format = "f", digits = 2, flag = "+", decimal.mark = ","),
             " pontos percentuais.")
    })
    output$tabela <- DT::renderDT({
      tabela <- recorte() %>% transmute(Ano = yr, `Geração (GWh)` = geracao,
        `Capacidade (GW)` = capacidade, `Fator (%)` = fator, Situação = situacao,
        `Mediana regional (%)` = mediana, `Localidades comparáveis na região` = localidades)
      DT::datatable(tabela, rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE)) %>%
        DT::formatRound(c(2, 3, 4, 6), digits = 2, dec.mark = ",", mark = ".")
    })
  })
}
