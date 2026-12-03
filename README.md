# Grupo 8 — Sustainable Energy for All

Trabalho final de análise de dados em R e aplicativo Shiny.

Dados: TidyTuesday 2026, semana 21 — 26/05/2026.

Link do Vídeo(disponibilizado no UFPR virtual): https://drive.google.com/drive/folders/1S6bHiEUagxyKooi0futOqZtavgQJRK4k?usp=drive_link 

## Integrantes

- Heitor Cardoso Fernandes (@heitorxr)
- Rafael Gonçalves Gaspar (@rgoncalvesgaspar)
- Julio César Souza Freitas (@juliofrs)
- Arthur Henrique Pereira (@arthurhpe)
- Kaue Klingelfus Badia (@KklingB)

## Executar o aplicativo

Abra `grupo8_sustainable-energy-for-all.Rproj` no RStudio ou use a raiz do repositório como diretório de trabalho.

Se necessário, instale as dependências:

```r
install.packages(c(
  "shiny", "tidyverse", "DT", "plotly",
  "sf", "rnaturalearth", "rnaturalearthdata"
))
```

Inicie o aplicativo:

```r
shiny::runApp(".")
```

## Relatórios para correção

Os relatórios HTML já compilados estão na pasta `relatorios/`. Após baixar o repositório, abra-os no navegador; não é necessário executar o aplicativo.

- **Relatório geral:** [`relatorios/relatorio.html`](relatorios/relatorio.html)
- **Mapa mundial:** [`relatorios/relatorio_mapa.html`](relatorios/relatorio_mapa.html)
- **Intensidade energética:** [`relatorios/relatorio_intensidade.html`](relatorios/relatorio_intensidade.html)
- **Aproveitamento da capacidade:** [`relatorios/relatorio_aproveitamento.html`](relatorios/relatorio_aproveitamento.html)
- **Energia setorial (agricultura e indústria):** [`relatorios/relatorio_energiasetorial.html`](relatorios/relatorio_energiasetorial.html)

As fontes `.Rmd` permanecem na raiz e os geradores em `R/`. Para recompilar os Rmd nessa pasta, informe `output_dir = "relatorios"` ao `rmarkdown::render()`.
