# Proposta e implementação da aba: arthurhpe, com assistência do Codex na implementação.
# Consumo final por tecnologia, em TJ, conforme o dicionário SE4ALL.
fontes_tj <- c(
  "Hídrica" = "hydro_energy_consumption_terajoules",
  "Biomassa tradicional" = "traditional_biomass_consumption_terajoules",
  "Biomassa moderna" = "modern_biomass_consumption_terajoules",
  "Biocombustíveis líquidos" = "liquid_biofuels_consumption_terajoules",
  "Biogás" = "biogas_consumption_terajoules",
  "Eólica" = "wind_energy_consumption_terajoules",
  "Solar" = "solar_energy_consumption_terajoules",
  "Geotérmica" = "geothermal_energy_consumption_terajoules",
  "Resíduos" = "waste_energy_consumption_terajoules",
  "Marinha" = "marine_consumption_terajoules"
)

preparar_composicao <- function(paises) {
  stopifnot(!anyDuplicated(paises[c("country_code", "yr")]))
  valores <- as.matrix(paises[unname(fontes_tj)])
  soma <- rowSums(valores)
  observadas <- rowSums(is.finite(valores))
  total <- paises$renewable_energy_consumption_terajoules
  situacao <- case_when(
    rowSums(valores < 0, na.rm = TRUE) > 0 ~ "Consumo negativo",
    observadas < length(fontes_tj) ~ "Fontes incompletas",
    !is.finite(total) ~ "Total ausente",
    total <= 0 ~ "Total sem valor positivo",
    abs(soma - total) > pmax(0.01, total * 1e-6) | soma <= 0 ~ "Soma divergente",
    TRUE ~ "Validada"
  )
  # Após reconciliar o total, normalizar pela soma elimina resíduos de arredondamento.
  denominador <- ifelse(situacao == "Validada", soma, NA_real_)
  paises %>%
    select(country_name, country_code, yr, all_of(fontes_tj)) %>%
    mutate(situacao = situacao, observadas = observadas,
           total_renovavel = total, hhi = rowSums((valores / denominador)^2)) %>%
    pivot_longer(all_of(names(fontes_tj)), names_to = "fonte", values_to = "tj") %>%
    mutate(fonte = factor(fonte, levels = names(fontes_tj)),
           participacao = if_else(is.finite(tj) & tj >= 0 &
                                    is.finite(total_renovavel) & total_renovavel > 0,
                                  100 * tj / total_renovavel, NA_real_))
}

grafico_composicao <- function(dados, unidade, periodo) {
  cores <- setNames(c("#238B70", "#825332", "#C78B50", "#8064A2", "#497A36",
                     "#437DA2", "#E9AE31", "#B44F52", "#6A7076", "#70BFC3"),
                   names(fontes_tj))
  dados %>%
    filter(is.finite(.data[[unidade]]), .data[[unidade]] >= 0) %>%
    ggplot(aes(yr, .data[[unidade]], fill = fonte)) +
    geom_col(width = 0.8) +
    scale_fill_manual(values = cores) +
    scale_x_continuous(limits = periodo + c(-0.5, 0.5),
                       breaks = scales::breaks_pretty(n = 7)(seq(periodo[1], periodo[2])) |>
                         intersect(seq(periodo[1], periodo[2]))) +
    labs(x = "Ano", y = if (unidade == "tj") "Consumo observado (TJ)" else "Participação (%)",
         fill = NULL) +
    theme_minimal() + theme(legend.position = "bottom") +
    guides(fill = guide_legend(nrow = 3, byrow = TRUE))
}

composicao_ui <- function(id, dados) {
  ns <- shiny::NS(id)
  anos <- range(dados$yr)
  tabPanel("Composição das fontes",
    h2("Composição das fontes renováveis"),
    p("Quais fontes predominam no consumo renovável da localidade e como essa composição muda ao longo do tempo?"),
    sidebarLayout(
      sidebarPanel(
        selectInput(ns("local"), "Localidade", choices = character(0)),
        sliderInput(ns("periodo"), "Período", min = anos[1], max = anos[2], value = anos, step = 1, sep = ""),
        checkboxGroupInput(ns("fontes"), "Fontes visíveis", names(fontes_tj), selected = names(fontes_tj)),
        radioButtons(ns("unidade"), "Unidade do gráfico",
                     c("Participação no consumo renovável (%)" = "participacao", "Consumo observado (TJ)" = "tj"))
      ),
      mainPanel(
        h3("Consumo por fonte"), textOutput(ns("cobertura")),
        plotOutput(ns("grafico"), height = "350px"),
        wellPanel(h4("Concentração da matriz completa"), textOutput(ns("resumo"))),
        hr(), h3("Consumo e participação por ano"),
        p("A variação, em pontos percentuais, usa o primeiro ano validado do período como referência. Células vazias indicam dados indisponíveis."),
        DTOutput(ns("tabela"))
      )
    )
  )
}

composicao_server <- function(id, dados) {
  moduleServer(id, function(input, output, session) {
    # A elegibilidade usa toda a série, independentemente do período e das fontes visíveis.
    localidades <- reactive({
      unidade <- req(input$unidade)
      dados %>%
        filter(is.finite(.data[[unidade]]), .data[[unidade]] >= 0) %>%
        distinct(country_code, country_name) %>%
        arrange(country_name)
    })
    observeEvent(input$unidade, {
      opcoes <- localidades()
      codigos <- opcoes$country_code
      atual <- input$local
      preferencia <- if (isTruthy(atual)) atual else "DEU"
      selecao <- if (preferencia %in% codigos) preferencia else head(codigos, 1)
      updateSelectInput(session, "local", choices = setNames(codigos, opcoes$country_name),
                        selected = selecao)
    })
    recorte <- reactive({
      validate(need(nrow(localidades()) > 0, "Nenhuma localidade com dados para esta unidade."))
      req(input$local, input$periodo)
      dados %>% filter(country_code == input$local, between(yr, input$periodo[1], input$periodo[2]))
    })
    validos <- reactive(recorte() %>% filter(situacao == "Validada") %>% arrange(yr))
    visiveis <- reactive({
      validate(need(length(input$fontes) > 0, "Selecione pelo menos uma fonte."))
      base <- validos() %>% filter(yr == min(yr, Inf)) %>% select(fonte, inicial = participacao)
      recorte() %>% filter(fonte %in% input$fontes) %>% left_join(base, by = "fonte") %>%
        mutate(variacao = participacao - inicial) %>% arrange(yr, fonte)
    })
    output$cobertura <- renderText({
      legenda <- if (input$unidade == "tj") "As barras somam o consumo observado das fontes visíveis." else
        "Cada parcela é o consumo observado da fonte dividido pelo total renovável publicado para aquele ano. Fontes sem dados ficam em branco."
      sprintf("%s HHI disponível em %d de %d anos.", legenda, n_distinct(validos()$yr), n_distinct(recorte()$yr))
    })
    output$resumo <- renderText({
      v <- validos()
      if (!nrow(v)) return("Sem composição validada no período.")
      fim <- filter(v, yr == max(yr))
      lideres <- filter(fim, near(participacao, max(participacao)))$fonte
      fmt <- function(x) formatC(x, format = "f", digits = 3, decimal.mark = ",")
      paste0("Em ", max(v$yr), ", predominou: ", paste(lideres, collapse = ", "),
             ". HHI de ", fmt(last(v$hhi)), " (escala de 0 a 1). ",
             if (min(v$yr) < max(v$yr)) paste0("Em ", min(v$yr), ", o HHI era ", fmt(first(v$hhi)), ". "))
    })
    output$grafico <- renderPlot({
      v <- visiveis()
      req(input$unidade)
      validate(need(any(is.finite(v[[input$unidade]]) & v[[input$unidade]] >= 0),
                    "Sem valores disponíveis para esta unidade e seleção. Consulte a tabela ou altere os filtros."))
      grafico_composicao(v, input$unidade, input$periodo)
    })
    output$tabela <- renderDT({
      tabela <- visiveis() %>%
        select(Ano = yr, Fonte = fonte, `Consumo (TJ)` = tj, `Participação (%)` = participacao,
               `Variação (p.p.)` = variacao, `HHI da matriz` = hhi,
               `Fontes observadas` = observadas, Situação = situacao)
      datatable(tabela, rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE)) %>%
        formatRound(3:5, 2, dec.mark = ",", mark = ".") %>%
        formatRound(6, 3, dec.mark = ",", mark = ".")
    })
  })
}
