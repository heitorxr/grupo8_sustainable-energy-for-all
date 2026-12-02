# Módulo: Aba 6 — Eficiência, Perdas e Matriz Renovável (Correlações)
# Autor: Julio César Souza Freitas

indicadores_correlacao <- tibble::tribble(
  ~variavel, ~rotulo,
  "perc_renewable_of_total_electricity_output", "Participação renovável na eletricidade (%)",
  "renewable_energy_consumption_tfec_pct", "Consumo de energia renovável (% TFEC)",
  "energy_intensity_level_primary_energy_megajoules_per_usd_2005_ppp", "Intensidade energética primária (MJ/US$)",
  "energy_intensity_industrial_sector_megajoules_per_usd_2005", "Intensidade energética industrial (MJ/US$)",
  "transmission_and_distribution_losses_pct", "Perdas na transmissão e distribuição (%)",
  "thermal_efficiency_in_power_supply_pct", "Eficiência térmica na geração (%)"
)

correlacao_energia_ui <- function(id, dados_completos) {
  ns <- shiny::NS(id)
  escolhas <- setNames(indicadores_correlacao$variavel, indicadores_correlacao$rotulo)
  regioes <- sort(unique(dados_completos$regiao))
  anos <- sort(unique(dados_completos$yr))
  
  shiny::tabPanel(
    "Correlações Energéticas",
    shiny::h2("Relação entre Matriz Renovável, Eficiência e Perdas"),
    shiny::p(
      "Investigue a associação estatística entre participação renovável, intensidade energética, ",
      "eficiência térmica e perdas de transmissão entre os países."
    ),
    shiny::sidebarLayout(
      shiny::sidebarPanel(
        shiny::selectInput(
          ns("eixo_x"),
          "Variável do Eixo X:",
          choices = escolhas,
          selected = "perc_renewable_of_total_electricity_output"
        ),
        shiny::selectInput(
          ns("eixo_y"),
          "Variável do Eixo Y:",
          choices = escolhas,
          selected = "transmission_and_distribution_losses_pct"
        ),
        shiny::sliderInput(
          ns("ano"),
          "Selecione o ano:",
          min = min(anos),
          max = max(anos),
          value = if (2009 %in% anos) 2009 else max(anos),
          step = 1,
          sep = ""
        ),
        shiny::checkboxGroupInput(
          ns("regioes"),
          "Macrorregiões:",
          choices = regioes,
          selected = regioes
        ),
        shiny::checkboxInput(
          ns("tendencia"),
          "Exibir linha de tendência linear",
          value = TRUE
        )
      ),
      shiny::mainPanel(
        shiny::h3(shiny::textOutput(ns("titulo"))),
        shiny::conditionalPanel(
          condition = "input.ano == 2010",
          ns = ns,
          shiny::wellPanel(
            shiny::strong("Atenção: dados de 2010"),
            shiny::p(
              "O ano de 2010 possui menor cobertura amostral e possíveis zeros atípicos. ",
              "Interprete os coeficientes com cautela."
            )
          )
        ),
        plotly::plotlyOutput(ns("grafico"), height = "380px"),
        shiny::p(shiny::textOutput(ns("resumo_global"))),
        shiny::hr(),
        shiny::h3("Coeficientes de correlação por macrorregião"),
        DT::DTOutput(ns("tabela")),
        shiny::tags$small("Nota: r = correlação linear de Pearson; rho = correlação de postos de Spearman.")
      )
    )
  )
}

correlacao_energia_server <- function(id, dados_completos) {
  cores_regioes <- c(
    "África" = "#D95F02",
    "Américas" = "#2878B5",
    "Ásia" = "#E6AB02",
    "Europa" = "#238B70",
    "Oceania" = "#7570B3"
  )
  
  shiny::moduleServer(id, function(input, output, session) {
    recorte <- shiny::reactive({
      shiny::req(input$eixo_x, input$eixo_y, input$ano)
      dados_completos %>%
        filter(yr == input$ano, regiao %in% input$regioes) %>%
        transmute(
          country_name,
          regiao,
          x = .data[[input$eixo_x]],
          y = .data[[input$eixo_y]]
        ) %>%
        filter(is.finite(x), is.finite(y))
    })
    
    rotulo_x <- shiny::reactive({
      indicadores_correlacao$rotulo[match(input$eixo_x, indicadores_correlacao$variavel)]
    })
    
    rotulo_y <- shiny::reactive({
      indicadores_correlacao$rotulo[match(input$eixo_y, indicadores_correlacao$variavel)]
    })
    
    output$titulo <- shiny::renderText({
      paste0(rotulo_y(), " vs. ", rotulo_x(), " (", input$ano, ")")
    })
    
    output$resumo_global <- shiny::renderText({
      df <- recorte()
      if (nrow(df) < 3) return("Amostra insuficiente (menos de 3 países com pares válidos) para calcular correlação.")
      r_pearson <- cor(df$x, df$y, method = "pearson")
      r_spearman <- cor(df$x, df$y, method = "spearman")
      paste0(
        "Amostra filtrada: ", nrow(df), " localidades com pares válidos | ",
        "Pearson (r) = ", formatC(r_pearson, format = "f", digits = 3, decimal.mark = ","), " | ",
        "Spearman (rho) = ", formatC(r_spearman, format = "f", digits = 3, decimal.mark = ","), "."
      )
    })
    
    output$grafico <- plotly::renderPlotly({
      df <- recorte()
      shiny::validate(
        shiny::need(length(input$regioes) > 0, "Selecione pelo menos uma macrorregião."),
        shiny::need(nrow(df) >= 2, "Sem pares de dados suficientes para exibir o gráfico nesta seleção.")
      )
      
      df <- df %>%
        mutate(
          texto = paste0(
            htmltools::htmlEscape(country_name), " (", regiao, ")",
            "<br>X: ", formatC(x, format = "f", digits = 2, decimal.mark = ","),
            "<br>Y: ", formatC(y, format = "f", digits = 2, decimal.mark = ",")
          )
        )
      
      p <- ggplot(df, aes(x = x, y = y, color = regiao, text = texto)) +
        geom_point(size = 2.4, alpha = 0.8) +
        scale_color_manual(values = cores_regioes) +
        labs(
          x = rotulo_x(),
          y = rotulo_y(),
          color = "Macrorregião"
        ) +
        theme_minimal() +
        theme(legend.position = "bottom")
      
      if (isTRUE(input$tendencia) && nrow(df) >= 3) {
        p <- p + geom_smooth(aes(group = 1), method = "lm", se = FALSE, color = "#333333", linetype = "dashed", linewidth = 0.8)
      }
      
      plotly::ggplotly(p, tooltip = "text") %>%
        plotly::config(
          displaylogo = FALSE,
          modeBarButtons = list(c("zoom2d", "pan2d", "zoomIn2d", "zoomOut2d", "autoScale2d"))
        )
    })
    
    output$tabela <- DT::renderDT({
      df <- recorte()
      shiny::validate(
        shiny::need(nrow(df) > 0, "Sem dados disponíveis para esta seleção.")
      )
      
      tabela_cor <- df %>%
        group_by(`Macrorregião` = regiao) %>%
        summarise(
          `Países (n)` = n(),
          `Pearson (r)` = if (n() >= 3 && sd(x) > 0 && sd(y) > 0) cor(x, y, method = "pearson") else NA_real_,
          `Spearman (rho)` = if (n() >= 3 && sd(x) > 0 && sd(y) > 0) cor(x, y, method = "spearman") else NA_real_,
          `Média Eixo X` = mean(x),
          `Média Eixo Y` = mean(y),
          .groups = "drop"
        )
      
      DT::datatable(
        tabela_cor,
        rownames = FALSE,
        options = list(dom = "t", paging = FALSE, scrollX = TRUE)
      ) %>%
        DT::formatRound(c("Pearson (r)", "Spearman (rho)"), digits = 3, dec.mark = ",") %>%
        DT::formatRound(c("Média Eixo X", "Média Eixo Y"), digits = 2, dec.mark = ",")
    })
  })
}