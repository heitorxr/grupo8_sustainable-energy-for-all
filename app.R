library(shiny)
library(tidyverse)
library(DT)

source("R/dado_analise.R")
source("R/panorama_global.R")
source("R/analise_regional.R")
source("R/mapa_mundial.R")
source("R/intensidade_energetica.R")
source("R/aproveitamento_capacidade.R")
aproveitamento <- preparar_aproveitamento(resultado$paises)
source("R/matriz_renovavel.R")
source("R/correlacao_energia.R")
source("R/composicao_fontes.R")
dados_composicao <- preparar_composicao(resultado$paises)
source("R/rural_agricultura.R")
source("R/urbano_industria.R")


ui <- fluidPage(
  
  titlePanel("Sustainable Energy for All"),
  
  tabsetPanel(
    
    # ABA 1: PANORAMA GLOBAL
    tabPanel(
      "Panorama Global",
      
      h2("Panorama Global"),
      
      p(
        "Explore a evolução dos indicadores de energia renovável ",
        "entre 1990 e 2010."
      ),
      
      fluidRow(
        
        column(
          4,
          wellPanel(
            h4("Valor inicial"),
            h3(textOutput("kpi_inicio"))
          )
        ),
        
        column(
          4,
          wellPanel(
            h4("Valor final"),
            h3(textOutput("kpi_fim"))
          )
        ),
        
        column(
          4,
          wellPanel(
            h4("Variação no período"),
            h3(textOutput("kpi_variacao"))
          )
        )
        
      ),
      
      sidebarLayout(
        
        sidebarPanel(
          
          selectInput(
            inputId = "indicador",
            label = "Selecione o indicador:",
            choices = c(
              "Participação renovável (%)" =
                "participacao_renovavel_media",
              "Capacidade instalada (GW)" =
                "capacidade_renovavel_media",
              "Consumo renovável (%)" =
                "consumo_renovavel_medio"
            ),
            selected = "participacao_renovavel_media"
          ),
          
          sliderInput(
            inputId = "periodo",
            label = "Selecione o período:",
            min = min(panorama_global$yr),
            max = max(panorama_global$yr),
            value = c(
              min(panorama_global$yr),
              max(panorama_global$yr)
            ),
            step = 1,
            sep = ""
          )
          
        ),
        
        mainPanel(
          
          h3("Evolução do indicador"),
          
          conditionalPanel(
            condition = "input.periodo[0] <= 2010 && input.periodo[1] >= 2010",
            
            wellPanel(
              strong("Atenção: dados de 2010"),
              
              p(
                "O ano de 2010 apresenta uma redução na disponibilidade ",
                "de dados em alguns indicadores e possíveis inconsistências ",
                "nos registros. Interprete os resultados desse período ",
                "com cautela."
              )
            )
          ),
          
          plotOutput(
            "grafico_dinamico",
            height = "280px"
          ),
          
          hr(),
          
          h3("Tabela de dados"),
          
          DTOutput("tabela_dinamica")
          
        )
        
      )
    ),
    
    # ABA 2: ANÁLISE REGIONAL
    tabPanel(
      "Análise Regional",
      
      h2("Análise Regional"),
      
      p(
        "Compare a evolução dos indicadores de energia renovável ",
        "entre as cinco regiões."
      ),
      
      sidebarLayout(
        
        sidebarPanel(
          
          selectInput(
            inputId = "regiao_selecionada",
            label = "Selecione a região:",
            choices = sort(unique(panorama_regional$regiao)),
            selected = "Américas"
          ),
          
          selectInput(
            inputId = "indicador_regional",
            label = "Selecione o indicador:",
            choices = c(
              "Participação renovável (%)" =
                "participacao_renovavel_media",
              "Capacidade instalada (GW)" =
                "capacidade_renovavel_media",
              "Consumo renovável (%)" =
                "consumo_renovavel_medio"
            ),
            selected = "participacao_renovavel_media"
          ),
          
          sliderInput(
            inputId = "periodo_regional",
            label = "Selecione o período:",
            min = min(panorama_regional$yr),
            max = max(panorama_regional$yr),
            value = c(
              min(panorama_regional$yr),
              max(panorama_regional$yr)
            ),
            step = 1,
            sep = ""
          )
          
        ),
        
        mainPanel(
          
          h3("Evolução regional"),
          
          conditionalPanel(
            condition = "input.periodo_regional[0] <= 2010 && input.periodo_regional[1] >= 2010",
            
            wellPanel(
              strong("Atenção: dados de 2010"),
              
              p(
                "O ano de 2010 apresenta redução na disponibilidade ",
                "de dados e possíveis inconsistências nos registros. ",
                "Interprete os resultados com cautela."
              )
            )
          ),
          
          plotOutput(
            "grafico_regional_dinamico",
            height = "280px"
          ),
          
          hr(),
          
          h3("Tabela regional"),
          
          DTOutput("tabela_regional_dinamica")
          
        )
        
      )
    ),

    mapa_mundial_ui("mapa", sort(unique(dados_analise$yr))),
    intensidade_ui("intensidade", dados_analise),
    aproveitamento_ui("aproveitamento", aproveitamento),
    matriz_renovavel_ui("matriz", resultado$paises),
    correlacao_energia_ui("correlacao", resultado$paises),
    composicao_ui("composicao", dados_composicao),
    rural_agricultura_ui("rural_agro", dados_analise),
    urbano_industria_ui("urbano_ind", dados_analise)
    
  )
)



server <- function(input, output, session) {

  mapa_mundial_server("mapa", dados_analise)
  intensidade_server("intensidade", dados_analise)
  aproveitamento_server("aproveitamento", aproveitamento)
  matriz_renovavel_server("matriz", resultado$paises)
  correlacao_energia_server("correlacao", resultado$paises)
  composicao_server("composicao", dados_composicao)
  rural_agricultura_server("rural_agro", dados_analise)
  urbano_industria_server("urbano_ind", dados_analise)
  
  # Filtrar os dados pelo período escolhido
  dados_filtrados <- reactive({
    
    panorama_global %>%
      filter(
        yr >= input$periodo[1],
        yr <= input$periodo[2]
      )
    
  })
  # Calcular indicadores-resumo
  resumo_kpis <- reactive({
    
    dados <- dados_filtrados()
    
    coluna <- input$indicador
    
    dados <- dados %>%
      arrange(yr)
    
    valor_inicio <- dados[[coluna]][1]
    
    valor_fim <- dados[[coluna]][nrow(dados)]
    
    variacao <- valor_fim - valor_inicio
    
    list(
      inicio = valor_inicio,
      fim = valor_fim,
      variacao = variacao
    )
    
  })
  
  
  # Exibir valor inicial
  output$kpi_inicio <- renderText({
    
    formatC(
      resumo_kpis()$inicio,
      format = "f",
      digits = 2,
      decimal.mark = ","
    )
    
  })
  
  
  # Exibir valor final
  output$kpi_fim <- renderText({
    
    formatC(
      resumo_kpis()$fim,
      format = "f",
      digits = 2,
      decimal.mark = ","
    )
    
  })
  
  
  # Exibir variação
  output$kpi_variacao <- renderText({
    
    variacao <- resumo_kpis()$variacao
    
    paste0(
      ifelse(variacao > 0, "+", ""),
      formatC(
        variacao,
        format = "f",
        digits = 2,
        decimal.mark = ","
      )
    )
    
  })
  
  # Criar o gráfico dinamicamente
  output$grafico_dinamico <- renderPlot({
    
    dados <- dados_filtrados()
    
    coluna <- input$indicador
    
    titulo_eixo <- switch(
      coluna,
      participacao_renovavel_media =
        "Participação renovável média (%)",
      
      capacidade_renovavel_media =
        "Capacidade média instalada (GW)",
      
      consumo_renovavel_medio =
        "Consumo renovável médio (%)"
    )
    
    ggplot(
      dados,
      aes(
        x = yr,
        y = .data[[coluna]]
      )
    ) +
      
      geom_line(
        color = "#238B70",
        linewidth = 1.2
      ) +
      
      geom_point(
        color = "#238B70",
        size = 2
      ) +
      
      labs(
        title = "Evolução do indicador selecionado",
        x = "Ano",
        y = titulo_eixo
      ) +
      
      theme_minimal()
    
  })
  
  
  
  # Criar a tabela dinâmica
  output$tabela_dinamica <- renderDT({
    
    tabela_filtrada <- tabela_panorama %>%
      filter(
        yr >= input$periodo[1],
        yr <= input$periodo[2]
      )
    
    datatable(
      tabela_filtrada,
      options = list(
        pageLength = 10,
        scrollX = TRUE
      ),
      rownames = FALSE
    )
    
  })
  
  # ---------------------------------
  # ANÁLISE REGIONAL
  # ---------------------------------
  
  # Filtrar dados pela região e período
  dados_regionais_filtrados <- reactive({
    
    panorama_regional %>%
      filter(
        regiao == input$regiao_selecionada,
        yr >= input$periodo_regional[1],
        yr <= input$periodo_regional[2]
      )
    
  })
  
  # Criar gráfico regional dinâmico
  output$grafico_regional_dinamico <- renderPlot({
    
    dados <- dados_regionais_filtrados()
    
    coluna <- input$indicador_regional
    
    titulo_eixo <- switch(
      coluna,
      participacao_renovavel_media =
        "Participação renovável média (%)",
      
      capacidade_renovavel_media =
        "Capacidade média instalada (GW)",
      
      consumo_renovavel_medio =
        "Consumo renovável médio (%)"
    )
    
    ggplot(
      dados,
      aes(
        x = yr,
        y = .data[[coluna]]
      )
    ) +
      
      geom_line(
        color = "#238B70",
        linewidth = 1.2
      ) +
      
      geom_point(
        color = "#238B70",
        size = 2
      ) +
      
      labs(
        title = paste(
          "Evolução em",
          input$regiao_selecionada
        ),
        x = "Ano",
        y = titulo_eixo
      ) +
      
      theme_minimal()
    
  })
  
  # Criar tabela regional dinâmica
  output$tabela_regional_dinamica <- renderDT({
    
    tabela_filtrada <- tabela_regional %>%
      filter(
        regiao == input$regiao_selecionada,
        yr >= input$periodo_regional[1],
        yr <= input$periodo_regional[2]
      )
    
    datatable(
      tabela_filtrada,
      options = list(
        pageLength = 10,
        scrollX = TRUE
      ),
      rownames = FALSE
    )
    
  })
  
}

shinyApp(
  ui = ui,
  server = server
)
