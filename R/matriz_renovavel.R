# Módulo: Aba 5 — Composição da Matriz Renovável
# Autor: Julio César Souza Freitas

fontes_renoveis_meta <- tibble::tribble(
  ~fonte, ~rotulo,
  "traditional_biomass_consumption_tfec_pct", "Biomassa tradicional",
  "modern_biomass_energy_consumption_tfec_pct", "Biomassa moderna",
  "hydro_energy_consumption_tfec_pct", "Hidrelétrica",
  "liquid_biofuels_energy_consumption_tfec_pct", "Biocombustíveis líquidos",
  "solar_energy_consumption_tfec_pct", "Solar",
  "wind_energy_consumption_tfec_pct", "Eólica",
  "geothermal_energy_consumption_tfec_pct", "Geotérmica"
)

fontes_renoveis_tj <- tibble::tribble(
  ~fonte, ~rotulo,
  "traditional_biomass_consumption_terajoules", "Biomassa tradicional",
  "modern_biomass_consumption_terajoules", "Biomassa moderna",
  "hydro_energy_consumption_terajoules", "Hidrelétrica",
  "liquid_biofuels_consumption_terajoules", "Biocombustíveis líquidos",
  "solar_energy_consumption_terajoules", "Solar",
  "wind_energy_consumption_terajoules", "Eólica",
  "geothermal_energy_consumption_terajoules", "Geotérmica"
)

preparar_matriz_renovavel <- function(dados_completos) {
  pct <- dados_completos %>%
    select(country_name, country_code, regiao, yr, all_of(fontes_renoveis_meta$fonte)) %>%
    pivot_longer(
      cols = all_of(fontes_renoveis_meta$fonte),
      names_to = "fonte",
      values_to = "valor"
    ) %>%
    left_join(fontes_renoveis_meta, by = "fonte") %>%
    mutate(unidade = "% do consumo final (TFEC)")
  
  tj <- dados_completos %>%
    select(country_name, country_code, regiao, yr, all_of(fontes_renoveis_tj$fonte)) %>%
    pivot_longer(
      cols = all_of(fontes_renoveis_tj$fonte),
      names_to = "fonte",
      values_to = "valor"
    ) %>%
    left_join(fontes_renoveis_tj, by = "fonte") %>%
    mutate(unidade = "Terajoules (TJ)")
  
  bind_rows(pct, tj)
}

matriz_renovavel_ui <- function(id, dados_completos) {
  ns <- shiny::NS(id)
  regioes <- c("Todas as regiões", sort(unique(dados_completos$regiao)))
  anos <- sort(unique(dados_completos$yr))
  
  shiny::tabPanel(
    "Matriz Renovável",
    shiny::h2("Composição da Matriz Renovável"),
    shiny::p(
      "Analise a participação de cada fonte renovável (biomassa tradicional e moderna, ",
      "hidrelétrica, biocombustíveis, solar, eólica e geotérmica) no consumo final de energia."
    ),
    shiny::sidebarLayout(
      shiny::sidebarPanel(
        shiny::selectInput(
          ns("regiao"),
          "Selecione a macrorregião:",
          choices = regioes,
          selected = "Todas as regiões"
        ),
        shiny::selectInput(
          ns("unidade"),
          "Unidade de medida:",
          choices = c(
            "Participação no consumo final (%)" = "% do consumo final (TFEC)",
            "Consumo absoluto médio (TJ)" = "Terajoules (TJ)"
          ),
          selected = "% do consumo final (TFEC)"
        ),
        shiny::sliderInput(
          ns("periodo"),
          "Selecione o período:",
          min = min(anos),
          max = max(anos),
          value = c(min(anos), 2009),
          step = 1,
          sep = ""
        )
      ),
      shiny::mainPanel(
        shiny::h3(shiny::textOutput(ns("titulo"))),
        shiny::conditionalPanel(
          condition = "input.periodo[0] <= 2010 && input.periodo[1] >= 2010",
          ns = ns,
          shiny::wellPanel(
            shiny::strong("Atenção: dados de 2010"),
            shiny::p(
              "O ano de 2010 apresenta redução na disponibilidade de dados em diversos indicadores. ",
              "Interprete os resultados desse ano com cautela."
            )
          )
        ),
        plotly::plotlyOutput(ns("grafico"), height = "380px"),
        shiny::p(
          "Nota: as médias simples por fonte são empilhadas para evidenciar a mudança estrutural ",
          "entre biomassa tradicional e fontes renováveis modernas."
        ),
        shiny::hr(),
        shiny::h3("Resumo estatístico por fonte renovável"),
        DT::DTOutput(ns("tabela")),
        shiny::tags$small("Fonte: Sustainable Energy for All (TidyTuesday 2026).")
      )
    )
  )
}

matriz_renovavel_server <- function(id, dados_completos) {
  dados_longo <- preparar_matriz_renovavel(dados_completos)
  
  paleta_fontes <- c(
    "Biomassa tradicional" = "#8C510A",
    "Hidrelétrica" = "#2878B5",
    "Biomassa moderna" = "#238B70",
    "Biocombustíveis líquidos" = "#66C2A5",
    "Solar" = "#E6AB02",
    "Eólica" = "#41B6C4",
    "Geotérmica" = "#D95F02"
  )
  
  shiny::moduleServer(id, function(input, output, session) {
    recorte <- shiny::reactive({
      shiny::req(input$regiao, input$unidade, input$periodo)
      df <- dados_longo %>%
        filter(
          unidade == input$unidade,
          yr >= input$periodo[1],
          yr <= input$periodo[2]
        )
      if (input$regiao != "Todas as regiões") {
        df <- df %>% filter(regiao == input$regiao)
      }
      df
    })
    
    output$titulo <- shiny::renderText({
      paste0("Evolução por fonte — ", input$regiao, " (", input$periodo[1], "–", input$periodo[2], ")")
    })
    
    output$grafico <- plotly::renderPlotly({
      serie <- recorte() %>%
        group_by(yr, rotulo) %>%
        summarise(
          media = mean(valor, na.rm = TRUE),
          n_paises = sum(!is.na(valor)),
          .groups = "drop"
        ) %>%
        filter(is.finite(media)) %>%
        mutate(
          rotulo = factor(rotulo, levels = names(paleta_fontes)),
          texto = paste0(
            "Ano: ", yr,
            "<br>Fonte: ", rotulo,
            "<br>Média: ", formatC(media, format = "f", digits = 2, decimal.mark = ",", big.mark = "."),
            "<br>Localidades com dados: ", n_paises
          )
        )
      
      shiny::validate(
        shiny::need(nrow(serie) > 0, "Sem dados disponíveis para os filtros selecionados.")
      )
      
      p <- ggplot(serie, aes(x = yr, y = media, fill = rotulo, text = texto)) +
        geom_col(position = "stack", width = 0.78) +
        scale_fill_manual(values = paleta_fontes) +
        labs(
          x = "Ano",
          y = input$unidade,
          fill = "Fonte renovável"
        ) +
        theme_minimal() +
        theme(legend.position = "bottom")
      
      plotly::ggplotly(p, tooltip = "text") %>%
        plotly::config(
          displaylogo = FALSE,
          modeBarButtons = list(c("zoom2d", "pan2d", "zoomIn2d", "zoomOut2d", "autoScale2d"))
        )
    })
    
    output$tabela <- DT::renderDT({
      resumo <- recorte() %>%
        group_by(Fonte = rotulo) %>%
        summarise(
          `Observações válidas` = sum(!is.na(valor)),
          `Média` = mean(valor, na.rm = TRUE),
          `Mediana` = median(valor, na.rm = TRUE),
          `Desvio padrão` = sd(valor, na.rm = TRUE),
          `Máximo` = max(valor, na.rm = TRUE),
          .groups = "drop"
        ) %>%
        arrange(desc(`Média`))
      
      DT::datatable(
        resumo,
        rownames = FALSE,
        options = list(dom = "t", paging = FALSE, scrollX = TRUE)
      ) %>%
        DT::formatRound(c("Média", "Mediana", "Desvio padrão", "Máximo"), digits = 2, dec.mark = ",", mark = ".")
    })
  })
}