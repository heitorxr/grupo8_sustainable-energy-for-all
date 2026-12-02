gerar_relatorio_intensidade <- function(
    raiz_projeto = ".",
    arquivo_saida = file.path("relatorios", "relatorio_intensidade.html")) {
  suppressPackageStartupMessages(library(tidyverse))
  stopifnot(requireNamespace("htmltools", quietly = TRUE),
            requireNamespace("base64enc", quietly = TRUE))
  source(file.path(raiz_projeto, "R/agrupar_regioes.R"), local = TRUE, encoding = "UTF-8")
  source(file.path(raiz_projeto, "R/intensidade_energetica.R"), local = TRUE, encoding = "UTF-8")

  # Reutiliza a classificação e os cálculos da aba sem alterar o CSV original.
  dados <- read_csv(file.path(raiz_projeto, "dados/brutos/energy_cleaned.csv"),
                    show_col_types = FALSE) %>%
    agrupar_regioes() %>% pluck("paises") %>%
    preparar_intensidade() %>% filter(yr == 2009)
  resumo <- resumir_intensidade(dados)
  cobertura <- sum(is.finite(dados$intensidade))
  ausentes <- sum(!is.finite(dados$intensidade))
  numero <- function(valor) formatC(valor, format = "f", digits = 2,
                                    decimal.mark = ",", big.mark = ".")

  # Impede que mudanças nos dados tornem os números do texto aprovado incorretos.
  maior <- slice_max(resumo, mediana, n = 1)
  menor <- slice_min(resumo, mediana, n = 1)
  stopifnot(nrow(dados) == 228, cobertura == 181, ausentes == 47,
            nrow(resumo) == 5, nrow(maior) == 1, nrow(menor) == 1,
            maior$regiao == "África", menor$regiao == "Oceania",
            numero(maior$mediana) == "9,55", numero(menor$mediana) == "5,08")
  tabela <- resumo %>% transmute(
    Região = regiao, `Com dados` = as.character(localidades),
    `Sem dados` = as.character(ausentes), Q1 = numero(q1),
    Mediana = numero(mediana), Q3 = numero(q3)
  )
  linhas <- pmap(tabela, function(...) {
    htmltools::tags$tr(lapply(list(...), htmltools::tags$td))
  })

  # Usa os mesmos pontos e caixas da aba; aumenta apenas a fonte para o relatório.
  grafico <- desenhar_intensidade(dados) + theme(text = element_text(size = 14))
  desenho <- ggplot_build(grafico)
  stopifnot(nrow(desenho$data[[1]]) == 5, nrow(desenho$data[[2]]) == cobertura,
            isTRUE(all.equal(sort(desenho$data[[2]]$y),
                             sort(dados$intensidade[is.finite(dados$intensidade)]))))
  figura <- tempfile(fileext = ".png")
  on.exit(unlink(figura), add = TRUE)
  ggsave(figura, grafico, width = 5, height = 4.7, dpi = 140, bg = "white")
  imagem <- base64enc::dataURI(file = figura, mime = "image/png")
  tags <- htmltools::tags
  css <- "body{font-family:'Helvetica Neue',Helvetica,Arial,sans-serif;font-size:14px;line-height:1.5;color:#333;background:white;margin:0;}main{max-width:940px;margin:0 auto;padding:25px 20px 35px;}h1{font-size:34px;line-height:1.15;font-weight:500;margin:0 0 24px;}h2{font-size:25px;font-weight:500;line-height:1.2;margin:28px 0 12px;}p{margin:0 0 12px;}table{border-collapse:collapse;width:100%;font-size:13px;}th,td{text-align:right;padding:7px 9px;border-bottom:1px solid #ddd;}th:first-child,td:first-child{text-align:left;}th{border-top:1px solid #ddd;}tbody tr:nth-child(odd){background:#f8f8f8;}.tabela{overflow-x:auto;margin:16px 0;}figure{max-width:700px;margin:20px 0;}img{display:block;width:100%;height:auto;}.notas{font-size:12px;color:#666;margin-top:25px;padding-top:12px;border-top:1px solid #ddd;}@media(max-width:600px){main{padding:20px 15px;}h1{font-size:28px;}h2{font-size:23px;}}"

  pagina <- tags$html(
    lang = "pt-BR",
    tags$head(tags$meta(charset = "utf-8"),
              tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
              tags$title("Intensidade energética por macrorregião"),
              tags$style(htmltools::HTML(css))),
    tags$body(tags$main(
      tags$h1("Intensidade energética por macrorregião"),
      tags$h2("1 Introdução"),
      tags$p("Esta análise compara a distribuição da intensidade energética entre as cinco macrorregiões, usando a base Sustainable Energy for All."),
      tags$h2("2 Materiais e métodos"),
      tags$p("Foi utilizado o recorte de 2009 e o indicador de energia primária por unidade de PIB, em MJ/US$ (PPC de 2005). As medianas e os quartis foram calculados entre as localidades com dados, sem ponderação por PIB ou população. Valores ausentes não foram substituídos por zero."),
      tags$h2("3 Resultados e discussão"),
      tags$p("Das 228 localidades, 181 apresentaram valores disponíveis e 47 estavam sem dados. A África apresentou a maior mediana, de 9,55 MJ/US$, e a Oceania, a menor, de 5,08 MJ/US$."),
      tags$div(class = "tabela", tags$table(
        tags$caption("Tabela 1. Resumo da intensidade energética por macrorregião em 2009."),
        tags$thead(tags$tr(lapply(names(tabela), tags$th))),
        tags$tbody(linhas)
      )),
      tags$figure(
        tags$img(src = imagem, alt = "Intensidade energética por macrorregião — 2009"),
        tags$figcaption(style = "font-size:12px;color:#666;margin-top:6px;",
          "Figura 1. Distribuição da intensidade energética nas cinco macrorregiões em 2009, em MJ/US$ (PPC de 2005). As caixas vão de Q1 a Q3, a linha interna indica a mediana e os pontos representam as localidades com dados.")
      ),
      tags$div(class = "notas", tags$p("Fonte: Sustainable Energy for All, arquivo energy_cleaned.csv. Relatório preparado com apoio de inteligência artificial; cálculos e gráfico em R."))
    ))
  )
  # Cria a pasta de destino se ela ainda não existir.
  dir.create(dirname(arquivo_saida), recursive = TRUE, showWarnings = FALSE)
  htmltools::save_html(pagina, file = arquivo_saida)

  cat("OK: relatório HTML criado com texto aprovado, tabela e boxplot incorporado.\n")
  invisible(arquivo_saida)
}
