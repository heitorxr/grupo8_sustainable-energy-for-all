source("R/dado_analise.R")

preparar_urbano_industria <- function(dados_analise) {
  # seleção dos dados
  dados_analise %>%
    select(
      country_name, country_code, regiao, yr,
      capacidade_renovavel = renewable_energy_installed_capacity_gigawatts,
      intensidade_industrial = energy_intensity_industrial_sector_megajoules_per_usd_2005,
      acesso_urbano = access_electricity_urban_pop_pct
    )
}

resumir_urbano_industria <- function(dados_analise) {
  # resolução de NAs
  dados_analise %>%
    group_by(yr) %>%
    summarise(
      localidades_capacidade = sum(is.finite(capacidade_renovavel)),
      ausentes_capacidade = sum(!is.finite(capacidade_renovavel)),
      media_capacidade_renovavel = if (any(is.finite(capacidade_renovavel))) {
        mean(capacidade_renovavel[is.finite(capacidade_renovavel)])
      } else {
        NA_real_
      },
      localidades_industrial = sum(is.finite(intensidade_industrial)),
      ausentes_industrial = sum(!is.finite(intensidade_industrial)),
      media_intensidade_industrial = if (any(is.finite(intensidade_industrial))) {
        mean(intensidade_industrial[is.finite(intensidade_industrial)])
      } else {
        NA_real_
      },
      localidades_urbano = sum(is.finite(acesso_urbano)),
      ausentes_urbano = sum(!is.finite(acesso_urbano)),
      media_acesso_urbano = if (any(is.finite(acesso_urbano))) {
        mean(acesso_urbano[is.finite(acesso_urbano)])
      } else {
        NA_real_
      },
      .groups = "drop"
    ) %>%
    arrange(yr)
}

resumir_marcos_1990_2000_2010_ui <- function(dados_analise) {
  # calculo de medias
  dados_analise %>%
    filter(yr %in% c(1990, 2000, 2010)) %>%
    group_by(yr) %>%
    summarise(
      media_capacidade_renovavel = if (any(is.finite(capacidade_renovavel))) {
        mean(capacidade_renovavel[is.finite(capacidade_renovavel)])
      } else {
        NA_real_
      },
      media_intensidade_industrial = if (any(is.finite(intensidade_industrial))) {
        mean(intensidade_industrial[is.finite(intensidade_industrial)])
      } else {
        NA_real_
      },
      media_acesso_urbano = if (any(is.finite(acesso_urbano))) {
        mean(acesso_urbano[is.finite(acesso_urbano)])
      } else {
        NA_real_
      },
      .groups = "drop"
    ) %>%
    mutate(yr = factor(yr, levels = c(1990, 2000, 2010))) %>%
    arrange(yr)
}

desenhar_urbano_industria <- function(resumo_anual) {
  # agrupamento e padronização dos tamanhos
  medias_cap <- resumo_anual$media_capacidade_renovavel[is.finite(resumo_anual$media_capacidade_renovavel)]
  medias_ind <- resumo_anual$media_intensidade_industrial[is.finite(resumo_anual$media_intensidade_industrial)]
  
  max_cap <- if (length(medias_cap) > 0) max(medias_cap) else 1
  max_ind <- if (length(medias_ind) > 0) max(medias_ind) else 1
  fator_escala <- if (max_ind > 0) max_cap / max_ind else 1
  
  niveis_indicador <- c(
    "Capacidade renovável instalada (GW)",
    "Intensidade energética industrial (MJ/US$)"
  )
  
  desenho <- resumo_anual %>%
    tidyr::pivot_longer(
      cols = c(media_capacidade_renovavel, media_intensidade_industrial),
      names_to = "metrica",
      values_to = "valor_real"
    ) %>%
    filter(is.finite(valor_real)) %>%
    mutate(
      indicador = factor(
        dplyr::case_when(
          metrica == "media_capacidade_renovavel" ~ niveis_indicador[1],
          metrica == "media_intensidade_industrial" ~ niveis_indicador[2]
        ),
        levels = niveis_indicador
      ),
      valor_plot = dplyr::if_else(
        metrica == "media_intensidade_industrial",
        valor_real * fator_escala,
        valor_real
      ),
      ano_rotulo = factor(yr),
      texto = paste0(
        "Ano: ", yr, "<br>",
        htmltools::htmlEscape(as.character(indicador)), "<br>",
        "Média anual: ", formatC(valor_real, format = "f", digits = 2, decimal.mark = ",")
      )
    )
  
  ggplot(desenho, aes(x = ano_rotulo, y = valor_plot, fill = indicador, text = texto)) +
    geom_col(position = position_dodge(width = 0.78), width = 0.7) +
    scale_fill_manual(
      values = c(
        "Capacidade renovável instalada (GW)" = "#1F618D",
        "Intensidade energética industrial (MJ/US$)" = "#C0392B"
      ),
      drop = FALSE
    ) +
    scale_y_continuous(
      name = "Média da capacidade renovável (GW)",
      sec.axis = ggplot2::sec_axis(
        ~ . / fator_escala,
        name = "Média da intensidade industrial (MJ/US$)"
      )
    ) +
    labs(x = "Ano", fill = NULL) +
    theme_minimal() +
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1),
      legend.position = "bottom",
      legend.box.margin = ggplot2::margin(t = 14, r = 0, b = 0, l = 0),
      plot.margin = ggplot2::margin(t = 10, r = 10, b = 18, l = 10)
    )
}

urbano_industria_ui <- function(id, dados_analise) {
  ns <- shiny::NS(id)
  regioes <- sort(unique(dados_analise$regiao))
  anos <- sort(unique(dados_analise$yr))
  shiny::tabPanel(
    "Energia industrial",
    shiny::h2("Capacidade renovável instalada e intensidade energética industrial por ano"),
    shiny::p(
      "Comparação anual da média da capacidade renovável instalada (GW) ",
      "e o valor médio anual da intensidade energética no setor industrial por dólar, ",
      "com resumo para 1990, 2000 e 2010 incluindo o acesso urbano à eletricidade."
    ),
    shiny::sidebarLayout(
      shiny::sidebarPanel(
        shiny::sliderInput(
          ns("anos"), "Intervalo de anos",
          min = min(anos), max = max(anos),
          value = c(min(anos), max(anos)),
          step = 1, sep = ""
        ),
        selectInput(
          inputId = ns("regiao"),
          label = "Selecione a região:",
          choices = c("Todas" = "Todas", stats::setNames(regioes, regioes)),
          selected = "Todas"
        )
      ),
      shiny::mainPanel(
        shiny::h3(shiny::textOutput(ns("titulo"))),
        plotly::plotlyOutput(ns("grafico"), height = "410px"),
        shiny::p(shiny::textOutput(ns("cobertura"))),
        shiny::p(
          "Barras lado a lado mostram a média anual de cada indicador no recorte selecionado; ",
          "passe o mouse para ver o valor médio exato de cada série."
        ),
        shiny::hr(),
        shiny::h3("Médias em 1990, 2000 e 2010"),
        DT::DTOutput(ns("tabela")),
        shiny::p(
          "A tabela apresenta as médias (sobre valores finitos) nos anos de 1990, 2000 e 2010 ",
          "para os dois indicadores do gráfico e para o percentual de acesso urbano à eletricidade."
        ),
        shiny::tags$small(
          "Fonte: Sustainable Energy for All. Unidades: GW de capacidade renovável, MJ/US$ (2005) na indústria e % urbano com eletricidade."
        )
      )
    )
  )
}

urbano_industria_server <- function(id, dados_analise) {
  preparados <- preparar_urbano_industria(dados_analise)
  shiny::moduleServer(id, function(input, output, session) {
    # filtros
    recorte <- shiny::reactive({
      shiny::req(input$anos, input$regiao)
      df <- preparados %>%
        filter(
          yr >= input$anos[1],
          yr <= input$anos[2]
        )
      
      if (!identical(input$regiao, "Todas")) {
        df <- df %>% filter(regiao == input$regiao)
      }
      
      df
    })
    
    recorte_regiao <- shiny::reactive({
      shiny::req(input$regiao)
      if (identical(input$regiao, "Todas")) {
        preparados
      } else {
        preparados %>% filter(regiao == input$regiao)
      }
    })
    
    resumo <- shiny::reactive(resumir_urbano_industria(recorte()))
    marcos <- shiny::reactive(resumir_marcos_1990_2000_2010_ui(recorte_regiao()))
    
    output$titulo <- shiny::renderText({
      shiny::req(input$anos)
      if (input$anos[1] == input$anos[2]) {
        paste("Médias anuais em", input$anos[1])
      } else {
        paste("Médias anuais de", input$anos[1], "a", input$anos[2])
      }
    })
    
    output$grafico <- plotly::renderPlotly({
      atual <- recorte()
      res <- resumo()
      tem_dado <- any(is.finite(res$media_capacidade_renovavel)) ||
        any(is.finite(res$media_intensidade_industrial))
      
      shiny::validate(
        shiny::need(nrow(atual) > 0 && tem_dado, "Sem valores disponíveis para esta seleção.")
      )
      
      # Cada indicador usa seus valores originais e um eixo com a unidade correspondente.
      plotly::plot_ly(res, x = ~as.character(yr)) %>%
        plotly::add_bars(
          y = ~media_capacidade_renovavel, yaxis = "y", offsetgroup = "capacidade",
          name = "Capacidade renovável instalada (GW)", marker = list(color = "#1F618D"),
          text = ~paste0("Ano: ", yr, "<br>Média da capacidade renovável (GW): ",
                         formatC(media_capacidade_renovavel, format = "f", digits = 2, decimal.mark = ",")),
          hoverinfo = "text", textposition = "none"
        ) %>%
        plotly::add_bars(
          y = ~media_intensidade_industrial, yaxis = "y2", offsetgroup = "intensidade",
          name = "Intensidade energética industrial (MJ/US$)", marker = list(color = "#C0392B"),
          text = ~paste0("Ano: ", yr, "<br>Média da intensidade industrial (MJ/US$): ",
                         formatC(media_intensidade_industrial, format = "f", digits = 2, decimal.mark = ",")),
          hoverinfo = "text", textposition = "none"
        ) %>%
        plotly::layout(
          barmode = "group",
          xaxis = list(title = "Ano", type = "category"),
          yaxis = list(title = "Média da capacidade renovável (GW)", rangemode = "tozero"),
          yaxis2 = list(title = "Média da intensidade industrial (MJ/US$)",
                        overlaying = "y", side = "right", rangemode = "tozero", showgrid = FALSE),
          margin = list(b = 95, l = 65, r = 85),
          legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.32)
        ) %>%
        plotly::config(
          displaylogo = FALSE,
          modeBarButtons = list(
            c("zoom2d", "pan2d", "zoomIn2d", "zoomOut2d", "autoScale2d")
          )
        )
    })
    
    output$cobertura <- shiny::renderText({
      atual <- recorte()
      if (length(input$regiao) == 0) return("Selecione pelo menos uma macrorregião.")
      disp_cap <- sum(is.finite(atual$capacidade_renovavel))
      disp_ind <- sum(is.finite(atual$intensidade_industrial))
      paste0(
        "Registros no recorte: ", nrow(atual), " | ",
        "Com capacidade renovável: ", disp_cap, " (", nrow(atual) - disp_cap, " sem dados) | ",
        "Com intensidade industrial: ", disp_ind, " (", nrow(atual) - disp_ind, " sem dados)."
      )
    })
    
    output$tabela <- DT::renderDT({
      shiny::validate(
        shiny::need(nrow(marcos()) > 0 || !identical(input$regiao, ""), "Seleção inválida.")
      )
      
      tabela <- marcos() %>%
        transmute(
          Ano = as.character(yr),
          `Média capacidade renovável (GW)` = media_capacidade_renovavel,
          `Média intensidade ind. (MJ/US$)` = media_intensidade_industrial,
          `Média acesso urbano eletricidade (%)` = media_acesso_urbano
        )
      
      DT::datatable(
        tabela,
        rownames = FALSE,
        options = list(dom = "t", paging = FALSE, scrollX = TRUE)
      ) %>%
        DT::formatRound(
          c(
            "Média capacidade renovável (GW)",
            "Média intensidade ind. (MJ/US$)",
            "Média acesso urbano eletricidade (%)"
          ),
          digits = 2,
          dec.mark = ",",
          mark = "."
        )
    })
  })
}