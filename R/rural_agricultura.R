source("R/dado_analise.R")

preparar_rural_agricultura <- function(dados_analise) {
  # seleção dos dados
  dados_analise %>%
    select(
      country_name, country_code, regiao, yr,
      capacidade_renovavel = renewable_energy_installed_capacity_gigawatts,
      intensidade_agricola = energy_intensity_agricultural_sector_megajoules_per_usd_2005,
      acesso_rural = access_electricity_rural_pop_pct
    )
}

resumir_rural_agricultura <- function(dados_analise) {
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
      localidades_agricola = sum(is.finite(intensidade_agricola)),
      ausentes_agricola = sum(!is.finite(intensidade_agricola)),
      media_intensidade_agricola = if (any(is.finite(intensidade_agricola))) {
        mean(intensidade_agricola[is.finite(intensidade_agricola)])
      } else {
        NA_real_
      },
      localidades_rural = sum(is.finite(acesso_rural)),
      ausentes_rural = sum(!is.finite(acesso_rural)),
      media_acesso_rural = if (any(is.finite(acesso_rural))) {
        mean(acesso_rural[is.finite(acesso_rural)])
      } else {
        NA_real_
      },
      .groups = "drop"
    ) %>%
    arrange(yr)
}

resumir_marcos_1990_2000_2010 <- function(dados_analise) {
  # calculos de médias
  dados_analise %>%
    filter(yr %in% c(1990, 2000, 2010)) %>%
    group_by(yr) %>%
    summarise(
      media_capacidade_renovavel = if (any(is.finite(capacidade_renovavel))) {
        mean(capacidade_renovavel[is.finite(capacidade_renovavel)])
      } else {
        NA_real_
      },
      media_intensidade_agricola = if (any(is.finite(intensidade_agricola))) {
        mean(intensidade_agricola[is.finite(intensidade_agricola)])
      } else {
        NA_real_
      },
      media_acesso_rural = if (any(is.finite(acesso_rural))) {
        mean(acesso_rural[is.finite(acesso_rural)])
      } else {
        NA_real_
      },
      .groups = "drop"
    ) %>%
    mutate(yr = factor(yr, levels = c(1990, 2000, 2010))) %>%
    arrange(yr)
}

desenhar_rural_agricultura <- function(resumo_anual) {
  # agrupamento e conexao de tamanhos das unidades
  medias_cap <- resumo_anual$media_capacidade_renovavel[is.finite(resumo_anual$media_capacidade_renovavel)]
  medias_agro <- resumo_anual$media_intensidade_agricola[is.finite(resumo_anual$media_intensidade_agricola)]
  
  max_cap <- if (length(medias_cap) > 0) max(medias_cap) else 1
  max_agro <- if (length(medias_agro) > 0) max(medias_agro) else 1
  fator_escala <- if (max_agro > 0) max_cap / max_agro else 1
  
  niveis_indicador <- c(
    "Capacidade renovável instalada (GW)",
    "Intensidade energética agrícola (MJ/US$)"
  )
  
  desenho <- resumo_anual %>%
    tidyr::pivot_longer(
      cols = c(media_capacidade_renovavel, media_intensidade_agricola),
      names_to = "metrica",
      values_to = "valor_real"
    ) %>%
    filter(is.finite(valor_real)) %>%
    mutate(
      indicador = factor(
        dplyr::case_when(
          metrica == "media_capacidade_renovavel" ~ niveis_indicador[1],
          metrica == "media_intensidade_agricola" ~ niveis_indicador[2]
        ),
        levels = niveis_indicador
      ),
      valor_plot = dplyr::if_else(
        metrica == "media_intensidade_agricola",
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
        "Capacidade renovável instalada (GW)" = "#238B70",
        "Intensidade energética agrícola (MJ/US$)" = "#E69F00"
      ),
      drop = FALSE
    ) +
    scale_y_continuous(
      name = "Média da capacidade renovável (GW)",
      sec.axis = ggplot2::sec_axis(
        ~ . / fator_escala,
        name = "Média da intensidade agrícola (MJ/US$)"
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

rural_agricultura_ui <- function(id, dados_analise) {
  ns <- shiny::NS(id)
  regioes <- sort(unique(dados_analise$regiao))
  anos <- sort(unique(dados_analise$yr))
  shiny::tabPanel(
    "Energia Agrícola",
    shiny::h2("Capacidade renovável instalada, intensidade agrícola e acesso rural"),
    shiny::p(
      "Comparação anual da média da capacidade renovável instalada (GW) ",
      "e a intensidade energética agrícola por dólar, com resumo para 1990, 2000 e 2010 ",
      "incluindo o acesso rural à eletricidade."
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
        plotly::plotlyOutput(ns("grafico"), height = "380px"),
        shiny::p(shiny::textOutput(ns("cobertura"))),
        shiny::p(
          "Barras lado a lado mostram a média anual de cada indicador no recorte selecionado; ",
          "passe o mouse para ver o valor médio exato de cada série."
        ),
        shiny::hr(),
        shiny::h3("Médias em 1990, 2000 e 2010"),
        DT::DTOutput(ns("tabela")),
        shiny::p(
          "A tabela apresenta as médias nos anos de 1990, 2000 e 2010 ",
          "para os dois indicadores do gráfico e para o percentual de acesso rural à eletricidade."
        ),
        shiny::tags$small(
          "Fonte: Sustainable Energy for All. Unidades: GW de capacidade renovável, MJ/US$ (2005) na agricultura e % rural com eletricidade."
        )
      )
    )
  )
}

rural_agricultura_server <- function(id, dados_analise) {
  preparados <- preparar_rural_agricultura(dados_analise)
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
    
    resumo <- shiny::reactive(resumir_rural_agricultura(recorte()))
    marcos <- shiny::reactive(resumir_marcos_1990_2000_2010(recorte_regiao()))
    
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
        any(is.finite(res$media_intensidade_agricola))
      
      shiny::validate(
        shiny::need(nrow(atual) > 0 && tem_dado, "Sem valores disponíveis para esta seleção.")
      )
      
      # Cada indicador usa seus valores originais e um eixo com a unidade correspondente.
      plotly::plot_ly(res, x = ~as.character(yr)) %>%
        plotly::add_bars(
          y = ~media_capacidade_renovavel, yaxis = "y", offsetgroup = "capacidade",
          name = "Capacidade renovável instalada (GW)", marker = list(color = "#238B70"),
          text = ~paste0("Ano: ", yr, "<br>Média da capacidade renovável (GW): ",
                         formatC(media_capacidade_renovavel, format = "f", digits = 2, decimal.mark = ",")),
          hoverinfo = "text", textposition = "none"
        ) %>%
        plotly::add_bars(
          y = ~media_intensidade_agricola, yaxis = "y2", offsetgroup = "intensidade",
          name = "Intensidade energética agrícola (MJ/US$)", marker = list(color = "#E69F00"),
          text = ~paste0("Ano: ", yr, "<br>Média da intensidade agrícola (MJ/US$): ",
                         formatC(media_intensidade_agricola, format = "f", digits = 2, decimal.mark = ",")),
          hoverinfo = "text", textposition = "none"
        ) %>%
        plotly::layout(
          barmode = "group",
          xaxis = list(title = "Ano", type = "category"),
          yaxis = list(title = "Média da capacidade renovável (GW)", rangemode = "tozero"),
          yaxis2 = list(title = "Média da intensidade agrícola (MJ/US$)",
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
      disp_agro <- sum(is.finite(atual$intensidade_agricola))
      paste0(
        "Região: ", input$regiao, " | ",
        "Registros no recorte: ", nrow(atual), " | ",
        "Com capacidade renovável: ", disp_cap, " (", nrow(atual) - disp_cap, " sem dados) | ",
        "Com intensidade agricola: ", disp_agro, " (", nrow(atual) - disp_agro, " sem dados)."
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
          `Média intensidade agro (MJ/US$)` = media_intensidade_agricola,
          `Média acesso rural eletricidade (%)` = media_acesso_rural
        )
      
      DT::datatable(
        tabela,
        rownames = FALSE,
        options = list(dom = "t", paging = FALSE, scrollX = TRUE)
      ) %>%
        DT::formatRound(
          c(
            "Média capacidade renovável (GW)",
            "Média intensidade agro (MJ/US$)",
            "Média acesso rural eletricidade (%)"
          ),
          digits = 2,
          dec.mark = ",",
          mark = "."
        )
    })
  })
}