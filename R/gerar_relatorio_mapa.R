gerar_relatorio_mapa <- function(
    arquivo_saida = file.path("relatorios", "relatorio_mapa.html")) {
  suppressPackageStartupMessages(library(tidyverse))
  library(htmltools)
  source("R/agrupar_regioes.R", local = TRUE)
  source("R/mapa_mundial.R", local = TRUE)

  # Usa os dados e a classificação que já fazem parte do projeto.
  dados <- read_csv("dados/brutos/energy_cleaned.csv", show_col_types = FALSE) %>%
    agrupar_regioes() %>% pluck("paises")
  longo <- preparar_dados_mapa(dados)
  resumo <- longo %>%
    filter(yr == 2009) %>%
    group_by(indicador) %>%
    summarise(localidades = sum(!is.na(valor)),
              media = mean(valor, na.rm = TRUE),
              mediana = median(valor, na.rm = TRUE), .groups = "drop") %>%
    left_join(indicadores_mapa, by = "indicador")
  analise <- list(resumo = resumo, longo = longo, dados = dados)

  numero <- function(valor, casas = 2) {
    formatC(valor, format = "f", digits = casas,
            decimal.mark = ",", big.mark = ".")
  }

  # Mantém a ordem dos indicadores usada no aplicativo.
  tabela <- analise$resumo %>%
    mutate(ordem = match(indicador, unique(analise$longo$indicador))) %>%
    arrange(ordem) %>% select(-ordem)
  brasil <- analise$dados %>% filter(yr == 2009, country_code == "BRA")
  stopifnot(nrow(tabela) == 3, nrow(brasil) == 1)

  linhas <- pmap(tabela, function(indicador, localidades, media, mediana, rotulo, unidade) {
    casas <- if (unidade == "GW") 3 else 2
    tags$tr(
      tags$td(paste0(rotulo, " (", unidade, ")")),
      tags$td(localidades), tags$td(numero(media, casas)),
      tags$td(numero(mediana, casas))
    )
  })

  # Gera o mapa temporário e o incorpora ao HTML.
  figura <- tempfile(fileext = ".png")
  on.exit(unlink(figura), add = TRUE)
  malha <- preparar_malha_mapa(dados)
  grafico <- desenhar_mapa(malha, longo, 2009,
                           "perc_renewable_of_total_electricity_output")
  ggsave(figura, grafico, width = 10, height = 5, dpi = 140, bg = "white")
  imagem <- base64enc::dataURI(file = figura, mime = "image/png")
  css <- "body{font-family:'Helvetica Neue',Helvetica,Arial,sans-serif;font-size:14px;line-height:1.5;color:#333;background:white;margin:0;}main{max-width:940px;margin:0 auto;padding:25px 20px 35px;}h1{font-size:34px;line-height:1.15;font-weight:500;margin:0 0 24px;}h2{font-size:25px;font-weight:500;line-height:1.2;margin:28px 0 12px;}p{margin:0 0 12px;}table{border-collapse:collapse;width:100%;font-size:13px;}th,td{text-align:right;padding:7px 9px;border-bottom:1px solid #ddd;}th:first-child,td:first-child{text-align:left;}th{border-top:1px solid #ddd;}tbody tr:nth-child(odd){background:#f8f8f8;}.tabela{overflow-x:auto;margin:16px 0;}figure{margin:20px 0;}img{display:block;width:100%;height:auto;}figcaption,.notas{font-size:12px;color:#666;}figcaption{margin-top:6px;}.notas{margin-top:25px;padding-top:12px;border-top:1px solid #ddd;}@media(max-width:600px){main{padding:20px 15px;}h1{font-size:28px;}h2{font-size:23px;}}"

  pagina <- tags$html(
    lang = "pt-BR",
    tags$head(tags$meta(charset = "utf-8"),
              tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
              tags$title("Mapa mundial da energia renovável"), tags$style(HTML(css))),
    tags$body(tags$main(
      tags$h1("Mapa mundial da energia renovável"),
      tags$h2("1 Introdução"),
      tags$p("Esta análise compara a participação das fontes renováveis na geração elétrica, a capacidade instalada e a participação renovável no consumo final de energia. O mapa permite observar as diferenças entre países e territórios."),

      tags$h2("2 Materiais e métodos"),
      tags$p("Foram consideradas as 228 localidades da base Sustainable Energy for All. O recorte principal foi 2009, devido às possíveis inconsistências e à redução da cobertura em 2010. As médias são simples, calculadas entre as localidades com dados, sem ponderação. Zeros e valores ausentes foram mantidos."),

      tags$h2("3 Resultados e discussão"),
      tags$div(class = "tabela", tags$table(
        tags$caption("Tabela 1. Resumo dos indicadores em 2009."),
        tags$thead(tags$tr(tags$th("Indicador"), tags$th("Localidades com dados"),
                          tags$th("Média"), tags$th("Mediana"))),
        tags$tbody(linhas)
      )),
      tags$p(paste0(
        "Na capacidade instalada, a diferença entre média e mediana indica que os maiores valores influenciam o resumo. Os indicadores de geração e consumo também precisam ser lidos separadamente. No Brasil, a participação renovável foi de ",
        numero(brasil$perc_renewable_of_total_electricity_output),
        "% na geração elétrica e de ", numero(brasil$renewable_energy_consumption_tfec_pct),
        "% no consumo final."
      )),
      tags$figure(
        tags$img(src = imagem, alt = "Mapa da participação renovável na geração elétrica em 2009, com escala de zero a cem por cento em tons de verde e contornos sem valores em cinza."),
        tags$figcaption("Figura 1. Participação renovável na geração elétrica em 2009. Cinza indica que não há valor associado ao contorno.")
      ),


      tags$div(class = "notas",
        tags$p("Gibraltar e Antilhas Neerlandesas permanecem nos resumos, mas não aparecem nesta malha."),
        tags$p("Fonte: Sustainable Energy for All, arquivo energy_cleaned.csv do projeto. Malha cartográfica: Natural Earth. Cálculos e gráfico produzidos em R."),
        tags$p("Relatório preparado com apoio de inteligência artificial; os cálculos e o gráfico foram conferidos por execução em R.")
      )
    ))
  )
  # Cria a pasta de destino se ela ainda não existir.
  dir.create(dirname(arquivo_saida), recursive = TRUE, showWarnings = FALSE)
  save_html(pagina, file = arquivo_saida)
  cat("OK: relatório HTML criado com tabela e mapa incorporado.\n")
}
