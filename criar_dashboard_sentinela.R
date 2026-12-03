# criar_dashboard_sentinela.R
# Gera sentinela.qmd e sentinela.css (página HTML Quarto, identidade visual do
# "Resumo semanal SRAG") do painel de desempenho da
# Vigilância Sentinela de SG, 15ª RS Maringá.
#
# O .qmd gerado NÃO lê o DBF. Ele lê apenas tabelas agregadas em dados_agregados/.
# Esse é o ponto de corte de privacidade: só agregados vão para o repositório público.
#
# Como usar (RStudio, com a pasta do projeto como diretório de trabalho):
#   1. source("criar_dashboard_sentinela.R")
#   2. Se dados_agregados/ ainda não existir, o script cria dados DEMO (ilustrativos).
#      Quando você tiver os agregados reais, grave-os nos mesmos nomes e colunas
#      (ver CONTRATO DE DADOS abaixo) e rode de novo. Os arquivos reais nunca são
#      sobrescritos.
#   3. quarto render sentinela.qmd   (ou RENDERIZAR <- TRUE abaixo)
#
# Pacotes: dplyr, tidyr, readr, ggplot2, gt, scales, quarto (opcional).

UNIDADES   <- c("UPA Zona Sul", "UPA Sarandi")
ARQUIVO_QMD <- "sentinela.qmd"
ARQUIVO_CSS <- "sentinela-v8.css"  # nome versionado: evita CSS antigo preso no cache do navegador
PASTA_DADOS <- "dados_agregados"
RENDERIZAR  <- FALSE

# ---------------------------------------------------------------------------
# CONTRATO DE DADOS (todos em dados_agregados/, CSV UTF-8, separador vírgula)
#
# indicadores_trimestre.csv
#   unidade, periodo (ex.: "2026-T3"), indicador (1:9 e 14), valor,
#   numerador, denominador
#   -> valor em % para os indicadores percentuais; ind. 3 em amostras por SE
#
# indicadores_se.csv
#   unidade, se (ex.: 202640 = ano e SE), indicador, valor
#
# fichas_se.csv
#   unidade, se, fichas
#
# resultado_proporcao_sg.csv      (Ind. 10)
#   unidade, se, atend_sg, atend_gerais
#
# resultado_positividade.csv      (Ind. 11)
#   unidade, virus, positivos, testados
#
# resultado_virus_se.csv          (Ind. 12)
#   unidade, se, virus, n
#
# resultado_virus_faixa.csv       (Ind. 13)
#   unidade, faixa_etaria, virus, n
#
# [Inferência] Estes nomes de colunas são uma proposta deste script, não vêm
# dos PDFs. Os cálculos de cada indicador (numerador, denominador, variáveis do
# Sivep-Gripe) devem seguir o Caderno de Análise e a NT 9, e ficam em outro script.
# Antes de publicar, avalie suprimir ou agrupar células com poucos casos.
# ---------------------------------------------------------------------------

# ---------------------------------------------------------------------------
# Dados DEMO (só para o painel renderizar antes dos dados reais)
# ---------------------------------------------------------------------------
gerar_dados_demo <- function(pasta, unidades) {
  dir.create(pasta, showWarnings = FALSE, recursive = TRUE)
  set.seed(15)
  ses <- 202640:202647
  inds <- c(1:9, 14)

  trimestre <- expand.grid(unidade = unidades, indicador = inds,
                           stringsAsFactors = FALSE)
  trimestre$periodo <- "2026-T3"
  trimestre$valor <- ifelse(trimestre$indicador == 3,
                            round(runif(nrow(trimestre), 1, 8), 1),
                            round(runif(nrow(trimestre), 35, 100)))
  trimestre$denominador <- ifelse(trimestre$indicador == 3, NA,
                                  sample(40:200, nrow(trimestre), TRUE))
  trimestre$numerador <- ifelse(trimestre$indicador == 3, NA,
                                round(trimestre$valor / 100 * trimestre$denominador))
  trimestre <- trimestre[, c("unidade", "periodo", "indicador", "valor",
                             "numerador", "denominador")]
  readr::write_csv(trimestre, file.path(pasta, "indicadores_trimestre.csv"))

  se <- expand.grid(unidade = unidades, se = ses, indicador = c(2, 3, 5, 7, 9),
                    stringsAsFactors = FALSE)
  se$valor <- ifelse(se$indicador == 3,
                     round(runif(nrow(se), 0, 7), 1),
                     round(runif(nrow(se), 20, 100)))
  readr::write_csv(se, file.path(pasta, "indicadores_se.csv"))

  fichas <- expand.grid(unidade = unidades, se = ses, stringsAsFactors = FALSE)
  fichas$fichas <- sample(5:40, nrow(fichas), TRUE)
  readr::write_csv(fichas, file.path(pasta, "fichas_se.csv"))

  prop <- expand.grid(unidade = unidades, se = ses, stringsAsFactors = FALSE)
  prop$atend_gerais <- sample(600:1500, nrow(prop), TRUE)
  prop$atend_sg <- round(prop$atend_gerais * runif(nrow(prop), 0.03, 0.12))
  readr::write_csv(prop, file.path(pasta, "resultado_proporcao_sg.csv"))

  virus <- c("Influenza A", "Influenza B", "VSR", "SARS-CoV-2", "Outros")
  pos <- expand.grid(unidade = unidades, virus = virus, stringsAsFactors = FALSE)
  pos$testados <- 120
  pos$positivos <- sample(0:30, nrow(pos), TRUE)
  readr::write_csv(pos, file.path(pasta, "resultado_positividade.csv"))

  vse <- expand.grid(unidade = unidades, se = ses, virus = virus,
                     stringsAsFactors = FALSE)
  vse$n <- sample(0:8, nrow(vse), TRUE)
  readr::write_csv(vse, file.path(pasta, "resultado_virus_se.csv"))

  faixas <- c("0-4", "5-14", "15-29", "30-59", "60+")
  vf <- expand.grid(unidade = unidades, faixa_etaria = faixas, virus = virus,
                    stringsAsFactors = FALSE)
  vf$n <- sample(0:10, nrow(vf), TRUE)
  readr::write_csv(vf, file.path(pasta, "resultado_virus_faixa.csv"))
  invisible(TRUE)
}

# ---------------------------------------------------------------------------
# CSS (identidade visual do "Resumo semanal SRAG", 15ª RS)
# ---------------------------------------------------------------------------
css_sentinela <- r"-----(@import url('https://fonts.googleapis.com/css2?family=Inter:wght@400;500;600;700&display=swap');
body{margin:0;background:#F4F6F7;font-family:Inter,system-ui,sans-serif;color:#1A2B33}
#quarto-content,#quarto-document-content{background:transparent}
.sg-wrap{box-sizing:border-box;width:100%;max-width:1280px;margin:0 auto;padding:24px;display:flex;flex-direction:column;gap:16px}
.sg-top{display:flex;flex-wrap:wrap;justify-content:space-between;align-items:flex-end;gap:12px}
.sg-top h1{margin:0;font-size:36px;line-height:1.1;font-weight:700;color:#1B3A5C;border:0;padding:0}
.sg-top p{margin:6px 0 0;font-size:16px;font-weight:600;color:#1D5C52}
.sg-badge{padding:6px 12px;border:1px solid #B45309;border-radius:999px;font-size:13px;font-weight:600;color:#8A3F06;background:#FEF3E2}
.sg-row{display:flex;flex-wrap:wrap;gap:16px;align-items:stretch}
.sg-card{border-radius:6px;overflow:hidden;background:#fff;box-shadow:0 1px 2px rgba(0,0,0,.1);min-width:0;display:flex;flex-direction:column}
.sg-hd{padding:10px 16px;color:#fff;font-weight:700;font-size:18px}
.sg-hd p{margin:0}
.sg-hd.verde{background:#1D5C52}
.sg-hd.azul{background:#1B3A5C}
.sg-hd.roxo{background:#5B4A8A}
.sg-hd.vermelho{background:#8A2E22}
.sg-body{padding:16px;flex:1;box-sizing:border-box}
.sg-body.verde{background:#E6F1EE}
.sg-body.azul{background:#E8EFF6}
.sg-body.roxo{background:#EEEAF5}
.sg-body.vermelho{background:#FBE9E7}
.sg-body p{margin:0}
.sg-body img{max-width:100%;height:auto}
.sg-body figure{margin:0}
.cols{display:flex;flex-wrap:wrap;gap:24px}
.cols>div{flex:1 1 160px}
.tiles{display:grid;grid-template-columns:repeat(auto-fit,minmax(200px,1fr));gap:16px}
.tile{margin-bottom:10px}
.big{font-size:40px;font-weight:700;line-height:1.1;margin:0}
.mid{font-size:28px;font-weight:700;line-height:1.1;margin:0}
.lbl{font-size:14px;line-height:1.35;color:#33444C;margin:4px 0 0}
.lbl.b{font-weight:600}
.src{font-size:12px;line-height:1.4;color:#4F5F67;margin:12px 0 0}
.yr{display:grid;grid-template-columns:repeat(auto-fit,minmax(110px,1fr));gap:8px;margin-top:6px}
.yr b{display:block;font-size:20px}
.yr span{font-size:13px;color:#33444C}
.sg-wrap .big.verde,.sg-wrap .mid.verde,.sg-wrap b.verde{color:#1D5C52}
.sg-wrap .big.azul,.sg-wrap .mid.azul,.sg-wrap b.azul{color:#1B3A5C}
.sg-wrap .big.roxo,.sg-wrap .mid.roxo,.sg-wrap b.roxo{color:#4A3A78}
.sg-wrap .big.vermelho,.sg-wrap .mid.vermelho,.sg-wrap b.vermelho{color:#8A2E22}
.sg-wrap .sg-hd,.sg-wrap .sg-hd *{color:#fff !important}
.sg-body.verde .lbl,.sg-body.azul .lbl,.sg-body.roxo .lbl{color:#33444C}
.sg-body.vermelho .lbl{color:#5E1F17}
.sg-tb{width:100%;border-collapse:collapse;font-size:15px}
.sg-tb th{background:#D6E3F0;color:#1B3A5C;font-weight:700;padding:9px 12px;text-align:left}
.sg-tb td{padding:9px 12px;border-bottom:1px solid #D3DEE8;vertical-align:middle}
.sg-tb tr.g td{background:#E8EFF6;color:#1B3A5C;font-weight:700;font-size:13px}
.chip{display:inline-block;font-size:12px;font-weight:600;border-radius:999px;padding:2px 9px;white-space:nowrap;margin-left:4px}
.c-meta{background:#1D5C52;color:#fff}
.c-ressalva{background:#E6F1EE;color:#1D5C52;border:1px solid #1D5C52}
.c-baixo{background:#FEF3E2;color:#8A3F06;border:1px solid #B45309}
.c-baixissimo{background:#8A2E22;color:#fff}
.c-acima{background:#5B4A8A;color:#fff}
.c-silencioso{background:#4F5F67;color:#fff}
.c-semdado{background:#E1E5E8;color:#4F5F67}
.sg-legenda{display:flex;flex-wrap:wrap;gap:8px;margin-top:12px}
.sg-wrap .nav-tabs{border-bottom:2px solid #D3DEE8}
.sg-wrap .nav-tabs .nav-link{color:#33444C;font-weight:600;font-size:16px;border:0}
.sg-wrap .nav-tabs .nav-link.active{color:#1B3A5C;background:transparent;border-bottom:3px solid #1B3A5C}
.sg-wrap .tab-content{padding-top:16px}
.sg-wrap .tab-content>.tab-pane>*+*{margin-top:16px}
)-----"

# ---------------------------------------------------------------------------
# Texto do .qmd
# ---------------------------------------------------------------------------
cabecalho_e_setup <- r"-----(---
pagetitle: "Vigilância Sentinela de SG — 15ª RS"
lang: pt
format:
  html:
    page-layout: custom
    css: sentinela-v8.css
    toc: false
    code-tools: false
execute:
  echo: false
  warning: false
  message: false
---

```{r}
#| label: setup
library(dplyr)
library(tidyr)
library(readr)
library(ggplot2)
library(scales)

pasta <- "dados_agregados"
ler <- function(x) read_csv(file.path(pasta, x), show_col_types = FALSE)

ind_tri   <- ler("indicadores_trimestre.csv")
ind_se    <- ler("indicadores_se.csv")
fichas_se <- ler("fichas_se.csv")
r_prop    <- ler("resultado_proporcao_sg.csv")
r_pos     <- ler("resultado_positividade.csv")
r_vse     <- ler("resultado_virus_se.csv")
r_vfx     <- ler("resultado_virus_faixa.csv")

ordem_unid <- c({{ORDEM_UNIDADES}})
ordenar <- function(d) mutate(d, unidade = factor(unidade, levels = ordem_unid))
r_prop <- ordenar(r_prop); r_pos <- ordenar(r_pos)
r_vse  <- ordenar(r_vse);  r_vfx <- ordenar(r_vfx)

periodo_atual <- max(ind_tri$periodo)
ind_tri <- filter(ind_tri, periodo == periodo_atual)
un <- intersect(ordem_unid, unique(ind_tri$unidade))
se_todas <- sort(unique(fichas_se$se))

# Vírus por SE com zeros nas semanas sem identificação
vse_c <- r_vse |> mutate(se = as.integer(se)) |>
  group_by(unidade, se, virus) |> summarise(n = sum(n), .groups = "drop") |>
  complete(unidade, se = se_todas, virus, fill = list(n = 0))

# Faixas etárias em ordem natural
niveis_faixa <- c("Menor de 1 ano", "1 a 4 anos", "5 a 19 anos", "20 a 39 anos",
                  "40 a 59 anos", "60 anos ou mais")
niveis_faixa <- c(intersect(niveis_faixa, unique(r_vfx$faixa_etaria)),
                  setdiff(unique(r_vfx$faixa_etaria), niveis_faixa))
r_vfx <- mutate(r_vfx, faixa_etaria = factor(faixa_etaria, levels = niveis_faixa))
gerado <- format(file.mtime(file.path(pasta, "indicadores_trimestre.csv")), "%d/%m/%Y")

nomes <- c(
  `1`  = "SE com envio de dados agregados",
  `2`  = "SE com coleta de amostras",
  `3`  = "Média de amostras por SE",
  `4`  = "Homogeneidade do envio de amostras",
  `5`  = "Registros que atendem à definição de caso",
  `6`  = "Raça/cor, escolaridade e antiviral preenchidos",
  `7`  = "Amostras processadas por RT-PCR",
  `8`  = "Resultado de RT-PCR em até 10 dias",
  `9`  = "Casos encerrados em até 60 dias",
  `14` = "Contato com animais preenchido (estadual)"
)
grupos <- c(`1`="Processo", `2`="Processo", `3`="Processo", `4`="Processo",
            `5`="Qualidade", `6`="Qualidade", `7`="Qualidade", `8`="Qualidade",
            `9`="Qualidade", `14`="Qualidade")
ordem_ind <- intersect(c(1:9, 14), unique(ind_tri$indicador))

# Faixas do Caderno de Análise (MS) e da NT 9 (SESA-PR).
# [Inferência] Limites com valores decimais (ex.: 80,5) não estão definidos nos
# PDFs; aqui "meta atingida" = valor > 80, e o ind. 3 usa < 4 como "abaixo".
classificar <- function(ind, v) {
  case_when(
    is.na(v)               ~ "Sem dado",
    ind == 3 & v == 0      ~ "Silencioso",
    ind == 3 & v < 4       ~ "Abaixo do recomendado",
    ind == 3 & v <= 20     ~ "Dentro do recomendado",
    ind == 3               ~ "Acima do recomendado",
    v == 0                 ~ "Silencioso",
    v <= 20                ~ "Baixíssimo desempenho",
    v <= 80                ~ "Baixo desempenho",
    ind == 7 & v < 95      ~ "Meta atingida com ressalva",
    TRUE                   ~ "Meta atingida"
  )
}
na_meta <- c("Meta atingida", "Meta atingida com ressalva", "Dentro do recomendado")

# Cores dos gráficos (paleta do Resumo semanal SRAG)
cores <- c(
  "Meta atingida"              = "#1D5C52",
  "Meta atingida com ressalva" = "#8CBFB3",
  "Dentro do recomendado"      = "#1D5C52",
  "Baixo desempenho"           = "#E0A44A",
  "Baixíssimo desempenho"      = "#8A2E22",
  "Abaixo do recomendado"      = "#E0A44A",
  "Acima do recomendado"       = "#5B4A8A",
  "Silencioso"                 = "#7C8A91",
  "Sem dado"                   = "#D5DCE0"
)
cor_texto <- c(
  "Meta atingida" = "white", "Meta atingida com ressalva" = "#0F3A33",
  "Dentro do recomendado" = "white", "Baixo desempenho" = "#4A2A05",
  "Baixíssimo desempenho" = "white", "Abaixo do recomendado" = "#4A2A05",
  "Acima do recomendado" = "white", "Silencioso" = "white", "Sem dado" = "#33444C"
)
chip_css <- c(
  "Meta atingida" = "c-meta", "Dentro do recomendado" = "c-meta",
  "Meta atingida com ressalva" = "c-ressalva",
  "Baixo desempenho" = "c-baixo", "Abaixo do recomendado" = "c-baixo",
  "Baixíssimo desempenho" = "c-baixissimo", "Acima do recomendado" = "c-acima",
  "Silencioso" = "c-silencioso", "Sem dado" = "c-semdado"
)
pal_virus <- c("#1D5C52", "#1B3A5C", "#5B4A8A", "#B45309", "#8A2E22", "#4F9A8B", "#7A8FA6")
pal_unid  <- rep_len(c("#1D5C52", "#5B4A8A", "#1B3A5C"), length(ordem_unid))
# Cor fixa por vírus (a mesma em todos os gráficos). Vírus novos ficam em cinza.
cor_virus_fixa <- c("Influenza A" = "#1D5C52", "Influenza B" = "#4F9A8B",
                    "SARS-CoV-2" = "#1B3A5C", "VSR" = "#5B4A8A",
                    "Rinovírus" = "#B45309", "Metapneumovírus" = "#8A2E22",
                    "Adenovírus" = "#7A8FA6")
cores_virus <- function(v) {
  v <- unique(as.character(v))
  out <- setNames(rep("#9AA7AD", length(v)), v)
  k <- intersect(v, names(cor_virus_fixa))
  out[k] <- cor_virus_fixa[k]
  out
}

# Formatação
fmt <- function(ind, v) {
  vapply(seq_along(v), function(k) {
    x <- v[k]; i <- if (length(ind) == 1) ind else ind[k]
    if (is.na(x)) "sem dado"
    else if (i == 3) format(round(x, 1), nsmall = 1, decimal.mark = ",", trim = TRUE)
    else paste0(format(round(x, 1), decimal.mark = ",", trim = TRUE), "%")
  }, character(1))
}
fmt0 <- function(ind, v) ifelse(ind == 3, sprintf("%.1f", v), sprintf("%.0f", v))
pct <- function(p) paste0(format(round(100 * p, 1), decimal.mark = ",", trim = TRUE), "%")
num <- function(x) ifelse(is.na(x), "–", format(round(x), big.mark = ".", decimal.mark = ",", trim = TRUE))
fator_se <- function(se) {
  niveis <- sort(unique(se))
  lab <- if (length(unique(niveis %/% 100)) > 1)
    paste0(niveis %/% 100, "-", sprintf("%02d", niveis %% 100)) else sprintf("%02d", niveis %% 100)
  factor(se, levels = niveis, labels = lab)
}

# Helpers de HTML (cartões do Resumo semanal SRAG)
esc  <- htmltools::htmlEscape
emit <- function(x) cat("\n```{=html}\n", x, "\n```\n", sep = "")
chip <- function(classe) sprintf('<span class="chip %s">%s</span>', chip_css[[classe]], esc(classe))
card <- function(titulo, cor, corpo, flex = "1 1 320px")
  sprintf('<div class="sg-card" style="flex:%s"><div class="sg-hd %s"><p>%s</p></div><div class="sg-body %s">%s</div></div>',
          flex, cor, esc(titulo), cor, corpo)
grade_un <- function(vals, cor)
  paste0('<div class="yr">',
         paste0('<div><span>', esc(names(vals)), '</span><b class="', cor, '">', vals, '</b></div>', collapse = ""),
         '</div>')
tile <- function(titulo, vals, cor)
  paste0('<div class="tile"><p class="lbl b">', esc(titulo), '</p>', grade_un(vals, cor), '</div>')
pega <- function(ind, col = "valor") {
  vapply(un, function(u) {
    v <- ind_tri[[col]][ind_tri$unidade == u & ind_tri$indicador == ind]
    if (length(v)) as.numeric(v[1]) else NA_real_
  }, numeric(1))
}

ind_tri <- ind_tri |>
  mutate(classe = classificar(indicador, valor),
         nome   = nomes[as.character(indicador)],
         grupo  = grupos[as.character(indicador)])

tema <- theme_minimal(base_size = 13) +
  theme(panel.grid.minor = element_blank(), legend.position = "bottom",
        text = element_text(colour = "#33444C"),
        plot.background = element_rect(fill = NA, colour = NA))
esc_x <- scale_x_discrete(breaks = function(x) x[seq(1, length(x), by = 3)])
tema_g <- tema + theme(text = element_text(size = 14, colour = "#33444C"),
                       axis.text.x = element_text(size = 11))
```

)-----"

topo_qmd <- r"-----(
```{r}
#| output: asis
emit(paste0(
  '<div class="sg-top"><div><h1>VIGILÂNCIA SENTINELA DE SG</h1><p>Acumulado ',
  esc(periodo_atual), ' · 15ª Regional de Saúde de Maringá · ',
  length(un), ' unidades sentinelas</p></div>',
  '<div class="sg-badge">Dados preliminares</div></div>'))
```

)-----"

pagina_resumo <- r"-----(
::: {.panel-tabset}

## Resumo

```{r}
#| output: asis
nm <- vapply(un, function(u) {
  d <- ind_tri[ind_tri$unidade == u, ]
  paste(sum(d$classe %in% na_meta), "de", nrow(d))
}, character(1))
c1 <- card("Desempenho | Indicadores na meta", "verde",
  paste0('<div class="cols">',
         paste0('<div><p class="lbl b">', esc(un), '</p><p class="big verde">', nm,
                '</p><p class="lbl">indicadores de processo e qualidade</p></div>', collapse = ""),
         '</div>'),
  "1.4 1 320px")

fora <- ind_tri[!ind_tri$classe %in% na_meta, ]
if (nrow(fora) == 0) {
  c2 <- card("Ponto de atenção", "verde",
             '<p class="lbl">Nenhum indicador fora da meta no período.</p>', "1 1 300px")
} else {
  corpo2 <- paste0(vapply(sort(unique(fora$indicador)), function(i) {
    d <- ind_tri[ind_tri$indicador == i, ]
    vals <- setNames(paste0(fmt(i, d$valor), " ", vapply(d$classe, chip, character(1), USE.NAMES = FALSE)),
                     as.character(d$unidade))
    vals <- vals[intersect(un, names(vals))]
    paste0('<div class="tile"><p class="lbl b">Ind. ', i, ' · ', esc(nomes[[as.character(i)]]),
           '</p>', grade_un(vals, "vermelho"), '</div>')
  }, character(1)), collapse = "")
  c2 <- card("Ponto de atenção", "vermelho", corpo2, "1 1 300px")
}
emit(paste0('<div class="sg-row">', c1, c2, '</div>'))
```

```{r}
#| output: asis
amostras <- setNames(num(pega(3, "numerador")), un)
media    <- setNames(fmt(3, pega(3)), un)
secoleta <- setNames(fmt(2, pega(2)), un)
corpo <- paste0('<div class="tiles">',
  tile("Amostras coletadas no período", amostras, "roxo"),
  tile("Média de amostras por SE (preconizado no PR: 5 por semana)", media, "roxo"),
  tile("SE com coleta de amostras", secoleta, "roxo"),
  '</div><p class="src">Fonte: Sivep-Gripe. Dados agregados gerados em ', gerado, '.</p>')
emit(card("Coleta de amostras", "roxo", corpo))
```

```{r}
#| output: asis
cab <- paste0('<th>Indicador</th>', paste0('<th>', esc(un), '</th>', collapse = ""))
corpo <- ""
for (g in c("Processo", "Qualidade")) {
  corpo <- paste0(corpo, '<tr class="g"><td colspan="', length(un) + 1, '">', g, '</td></tr>')
  for (i in ordem_ind[grupos[as.character(ordem_ind)] == g]) {
    cel <- vapply(un, function(u) {
      d <- ind_tri[ind_tri$unidade == u & ind_tri$indicador == i, ]
      if (!nrow(d)) return('<td>sem dado</td>')
      paste0('<td><b>', fmt(i, d$valor[1]), '</b> ', chip(d$classe[1]), '</td>')
    }, character(1))
    corpo <- paste0(corpo, '<tr><td>', i, '. ', esc(nomes[[as.character(i)]]), '</td>',
                    paste0(cel, collapse = ""), '</tr>')
  }
}
tabela <- paste0('<table class="sg-tb"><thead><tr>', cab, '</tr></thead><tbody>', corpo, '</tbody></table>')
leg <- paste0('<div class="sg-legenda">',
  chip("Meta atingida"), chip("Meta atingida com ressalva"), chip("Baixo desempenho"),
  chip("Baixíssimo desempenho"), chip("Silencioso"), '</div>',
  '<p class="src">Meta atingida: 81 a 100%. Baixo desempenho: 21 a 80%. Baixíssimo: 1 a 20%. Silencioso: 0%. ',
  'Ind. 7: de 81 a 94% a meta é atingida com ressalva. Ind. 3: abaixo (1 a 3), dentro (4 a 20), acima (21 ou mais). ',
  'Faixas conforme Caderno de Análise (MS) e NT 9 (SESA-PR).</p>')
emit(card("Processo e qualidade | Indicadores por unidade", "azul", paste0(tabela, leg), "1 1 100%"))
```

```{r}
#| output: asis
p10 <- r_prop |> group_by(unidade) |> summarise(p = sum(atend_sg) / sum(atend_gerais), .groups = "drop")
v10 <- setNames(pct(p10$p), as.character(p10$unidade))[un]
p11 <- r_pos |> mutate(p = positivos / testados) |>
  group_by(unidade) |> slice_max(p, n = 1, with_ties = FALSE) |> ungroup()
v11 <- setNames(paste0(p11$virus, " ", pct(p11$p)), as.character(p11$unidade))[un]
corpo <- paste0('<div class="tiles">',
  tile("Ind. 10 · Atendimentos por SG sobre consultas gerais (acumulado)", v10, "verde"),
  tile("Ind. 11 · Vírus com maior positividade entre os testados", v11, "verde"),
  '</div><p class="lbl">Ind. 12 e 13 (circulação viral por semana e por faixa etária): aba Circulação viral.</p>')
emit(card("Resultado | Circulação viral e demanda por SG", "verde", corpo, "1 1 100%"))
```

)-----"

pagina_unidade <- r"-----(
## {{UNIDADE}}

```{r}
#| output: asis
u <- "{{UNIDADE}}"
d <- ind_tri[ind_tri$unidade == u, ]
corpo <- paste0('<div class="tiles">',
  '<div class="tile"><p class="lbl b">Amostras coletadas no período</p><p class="big verde">',
  num(sum(fichas_se$fichas[fichas_se$unidade == u])), '</p></div>',
  '<div class="tile"><p class="lbl b">Indicadores na meta</p><p class="big verde">',
  sum(d$classe %in% na_meta), ' de ', nrow(d), '</p></div>',
  '<div class="tile"><p class="lbl b">Média de amostras por SE</p><p class="big verde">',
  fmt(3, d$valor[d$indicador == 3][1]), '</p><p class="lbl">Preconizado no PR: 5 por semana (Caderno do MS: 4 a 20)</p></div>',
  '</div>')
emit(card(paste0(u, " | Resumo"), "verde", corpo, "1 1 100%"))
```

::::: {.sg-card}
::: {.sg-hd .roxo}
Amostras coletadas por semana epidemiológica
:::
::: {.sg-body}
```{r}
#| fig-width: 14
#| fig-height: 3.6
#| out-width: "100%"
d_am <- fichas_se |> filter(unidade == u) |>
  mutate(se = fator_se(se))
ggplot(d_am, aes(se, fichas, group = 1)) +
  geom_hline(yintercept = 5, linetype = "dashed", colour = "#8A2E22") +
  annotate("text", x = levels(d_am$se)[1], y = 5, hjust = 0, vjust = -0.7, size = 4.2, colour = "#8A2E22",
           label = "Preconizado no Paraná: 5 amostras por semana") +
  geom_line(linewidth = 1, color = "#5B4A8A") +
  geom_point(size = 2.4, color = "#5B4A8A") +
  expand_limits(y = c(0, 6)) +
  labs(x = "Semana epidemiológica", y = "Amostras coletadas") + tema_g
```
:::
:::::

::::: {.sg-card}
::: {.sg-hd .azul}
Indicador por semana epidemiológica
:::
::: {.sg-body}
```{r}
#| fig-width: 14
#| fig-height: 4.6
#| out-width: "100%"
d <- ind_se |> filter(unidade == u) |>
  mutate(classe = classificar(indicador, valor),
         se = fator_se(se),
         ind = factor(paste0("Ind. ", indicador),
                      levels = rev(paste0("Ind. ", sort(unique(indicador))))))
ggplot(d, aes(se, ind, fill = classe)) +
  geom_tile(color = "white", linewidth = 0.5) +
  (if (n_distinct(d$se) <= 60)
     geom_text(aes(label = fmt0(indicador, valor), color = classe), size = 3)) +
  scale_fill_manual(values = cores, name = NULL) +
  scale_color_manual(values = cor_texto, guide = "none") +
  labs(x = "Semana epidemiológica", y = NULL) + tema_g
```
:::
:::::

```{r}
#| output: asis
d <- ind_tri[ind_tri$unidade == u, ]
d <- d[order(d$indicador), ]
linhas <- paste0('<tr><td>', d$indicador, '. ', esc(d$nome), '</td><td><b>', fmt(d$indicador, d$valor),
                 '</b></td><td>', num(d$numerador), '</td><td>', num(d$denominador), '</td><td>',
                 vapply(d$classe, chip, character(1), USE.NAMES = FALSE), '</td></tr>', collapse = "")
tab <- paste0('<table class="sg-tb"><thead><tr><th>Indicador</th><th>Valor</th><th>Numerador</th>',
              '<th>Denominador</th><th>Faixa</th></tr></thead><tbody>', linhas, '</tbody></table>')
emit(card(paste0(u, " | Detalhe do período"), "azul", tab, "1 1 100%"))
```

)-----"

pagina_resultado <- r"-----(
## Resultado

::::: {.sg-card}
::: {.sg-hd .verde}
Ind. 10 · Casos de SG sobre consultas gerais, por SE
:::
::: {.sg-body}
```{r}
#| fig-width: 14
#| fig-height: 3.8
#| out-width: "100%"
r_prop |>
  mutate(prop = atend_sg / atend_gerais, se = fator_se(se)) |>
  ggplot(aes(se, prop, group = unidade, color = unidade)) +
  geom_line(linewidth = 1) + geom_point(size = 2) +
  scale_y_continuous(labels = label_percent(accuracy = 0.1, decimal.mark = ",")) +
  scale_color_manual(values = pal_unid, name = NULL) +
  labs(x = "Semana epidemiológica", y = "Atendimentos SG / gerais") + tema_g
```
:::
:::::

::::: {.sg-card}
::: {.sg-hd .verde}
Ind. 11 · Positividade por vírus no período
:::
::: {.sg-body}
```{r}
#| fig-width: 14
#| fig-height: 3.8
#| out-width: "100%"
r_pos |>
  mutate(pos = positivos / testados) |>
  ggplot(aes(virus, pos, fill = unidade)) +
  geom_col(position = position_dodge(width = 0.7), width = 0.6) +
  scale_y_continuous(labels = label_percent(decimal.mark = ",")) +
  scale_fill_manual(values = pal_unid, name = NULL) +
  labs(x = NULL, y = "Positividade") + tema_g
```
:::
:::::

)-----"

pagina_circulacao <- r"-----(
## Circulação viral

```{r}
#| output: asis
ult <- tail(se_todas, 4)
rot <- function(x) sprintf("%02d", x %% 100)
lab_ult <- paste0("SE ", rot(ult[1]), " a ", rot(ult[length(ult)]))
blocos <- vapply(un, function(u) {
  d <- vse_c |> filter(unidade == u, se %in% ult) |>
    group_by(virus) |> summarise(n = sum(n), .groups = "drop") |> arrange(desc(n))
  tot <- sum(d$n)
  if (tot == 0)
    return(paste0('<div class="tile"><p class="lbl b">', esc(u),
                  '</p><p class="lbl">Nenhum vírus identificado nas ', lab_ult, '.</p></div>'))
  d <- head(d[d$n > 0, ], 4)
  vals <- setNames(
    paste0(pct(d$n / tot), ' <span style="font-size:13px;font-weight:400">(', d$n, ')</span>'),
    as.character(d$virus))
  tile(paste0(u, " · ", tot, " vírus identificados nas ", lab_ult), vals, "verde")
}, character(1))
emit(card("Circulação viral | Últimas 4 semanas epidemiológicas", "verde",
          paste0('<div class="tiles">', paste0(blocos, collapse = ""), '</div>',
                 '<p class="src">Percentual sobre os vírus identificados nas últimas 4 SE; entre parênteses, o número de vírus.</p>'),
          "1 1 100%"))
```

::::: {.sg-card}
::: {.sg-hd .azul}
Evolução dos 4 vírus mais frequentes por semana epidemiológica
:::
::: {.sg-body}
```{r}
#| fig-width: 14
#| fig-height: 6
#| out-width: "100%"
top4 <- vse_c |> group_by(virus) |> summarise(t = sum(n), .groups = "drop") |>
  slice_max(t, n = 4, with_ties = FALSE) |> pull(virus)
vse_c |> filter(virus %in% top4) |> mutate(se = fator_se(se)) |>
  ggplot(aes(se, n, colour = virus, group = virus)) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 1.8) +
  facet_wrap(~unidade, ncol = 1) +
  scale_colour_manual(values = cores_virus(top4), name = NULL) +
  esc_x +
  expand_limits(y = 0) +
  labs(x = "Semana epidemiológica", y = "Vírus identificados") + tema_g
```
:::
:::::

::::: {.sg-card}
::: {.sg-hd .azul}
Composição por semana epidemiológica (% dos vírus identificados)
:::
::: {.sg-body}
```{r}
#| fig-width: 14
#| fig-height: 6
#| out-width: "100%"
vse_c |> mutate(se = fator_se(se)) |>
  ggplot(aes(se, n, fill = virus)) +
  geom_col(position = "fill", width = 0.8) + facet_wrap(~unidade, ncol = 1) +
  scale_y_continuous(labels = label_percent()) +
  scale_fill_manual(values = cores_virus(vse_c$virus), name = NULL) +
  labs(x = "Semana epidemiológica", y = "% dos vírus identificados") + tema_g
```
:::
:::::

::::: {.sg-card}
::: {.sg-hd .verde}
Comportamento de cada vírus ao longo das semanas (escala própria em cada painel)
:::
::: {.sg-body}
```{r}
#| fig-width: 14
#| fig-height: 8
#| out-width: "100%"
vse_c |> mutate(se = fator_se(se)) |>
  ggplot(aes(se, n, group = unidade, colour = unidade)) +
  geom_line(linewidth = 1) +
  facet_wrap(~virus, ncol = 2, scales = "free_y") +
  scale_colour_manual(values = pal_unid, name = NULL) +
  scale_x_discrete(breaks = function(x) x[seq(1, length(x), by = 4)]) +
  labs(x = "Semana epidemiológica", y = "Vírus identificados") + tema_g
```
:::
:::::

::::: {.sg-card}
::: {.sg-hd .azul}
Mapa de calor: vírus por semana epidemiológica
:::
::: {.sg-body}
```{r}
#| fig-width: 14
#| fig-height: 6
#| out-width: "100%"
vse_c |>
  mutate(se = fator_se(se), virus = factor(virus, levels = rev(sort(unique(virus))))) |>
  ggplot(aes(se, virus, fill = n)) +
  geom_tile(colour = "white", linewidth = 0.4) +
  geom_text(aes(label = ifelse(n > 0, n, ""), colour = n > 0.6 * max(n)), size = 3) +
  facet_wrap(~unidade, ncol = 1) +
  scale_fill_gradient(low = "#E8EFF6", high = "#1B3A5C", name = "Vírus") +
  scale_colour_manual(values = c(`FALSE` = "#1A2B33", `TRUE` = "#FFFFFF"), guide = "none") +
  labs(x = "Semana epidemiológica", y = NULL) + tema_g
```
:::
:::::

::::: {.sg-row}

:::: {.sg-card style="flex:1 1 460px"}
::: {.sg-hd .azul}
Faixa etária · número de vírus identificados
:::
::: {.sg-body}
```{r}
#| fig-width: 7
#| fig-height: 5
r_vfx |>
  ggplot(aes(faixa_etaria, n, fill = virus)) +
  geom_col(width = 0.7) + facet_wrap(~unidade, ncol = 1) +
  scale_fill_manual(values = cores_virus(r_vfx$virus), name = NULL) +
  labs(x = "Faixa etária", y = "Vírus identificados") + tema +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))
```
:::
::::

:::: {.sg-card style="flex:1 1 460px"}
::: {.sg-hd .azul}
Faixa etária · composição (% dos vírus identificados)
:::
::: {.sg-body}
```{r}
#| fig-width: 7
#| fig-height: 5
r_vfx |>
  ggplot(aes(faixa_etaria, n, fill = virus)) +
  geom_col(position = "fill", width = 0.7) + facet_wrap(~unidade, ncol = 1) +
  scale_y_continuous(labels = label_percent()) +
  scale_fill_manual(values = cores_virus(r_vfx$virus), name = NULL) +
  labs(x = "Faixa etária", y = "% dos vírus identificados") + tema +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))
```
:::
::::

:::::

)-----"

pagina_caracterizacao <- r"-----(
## Caracterização epidemiológica

```{r}
#| output: asis
arq_cat <- file.path(pasta, "caracterizacao_categorica.csv")
arq_bin <- file.path(pasta, "caracterizacao_binaria.csv")
arq_sub <- file.path(pasta, "caracterizacao_subtipos.csv")
tem_car <- all(file.exists(arq_cat, arq_bin, arq_sub))
if (tem_car) {
  car_cat <- ler("caracterizacao_categorica.csv") |> ordenar()
  car_bin <- ler("caracterizacao_binaria.csv") |> ordenar()
  car_sub <- ler("caracterizacao_subtipos.csv") |> ordenar()
  emit(paste0('<p class="src">População: casos de SG com amostra coletada nas unidades sentinelas, ',
              'acumulado do ano. Não são todos os casos de SG atendidos. ',
              'Contagens de 1 a 4 casos aparecem como "&lt;5".</p>'))
} else {
  emit(card("Dados ainda não gerados", "vermelho",
            paste0('<p>Rode <code>Rscript preparar_caracterizacao.R</code> na pasta do projeto ',
                   'para criar os arquivos <code>caracterizacao_*.csv</code> em ',
                   '<code>dados_agregados/</code> e gere o painel de novo.</p>'), "1 1 100%"))
}
```

```{r}
#| output: asis
#| eval: !expr tem_car
perfil <- vapply(un, function(u) {
  s <- car_cat |> filter(unidade == u, virus == "Todos")
  tot <- s$n_total[1]
  g <- function(v, c) {
    x <- s$n[s$variavel == v & s$categoria == c]
    if (length(x) == 0 || is.na(x)) "<5" else pct(x / tot)
  }
  vac <- car_bin |> filter(unidade == u, virus == "Todos", variavel == "Vacina contra influenza")
  vv <- if (nrow(vac) == 0 || is.na(vac$n_sim) || vac$n_validos == 0) "<5" else pct(vac$n_sim / vac$n_validos)
  tile(paste0(u, " · ", num(tot), " casos com amostra"),
       c("Feminino" = g("Sexo", "Feminino"),
         "60 anos ou mais" = g("Faixa etária", "60 anos ou mais"),
         "Vacinados contra influenza" = vv), "verde")
}, character(1))
emit(card("Perfil dos casos com amostra", "verde",
          paste0('<div class="tiles">', paste0(perfil, collapse = ""), '</div>',
                 '<p class="src">Vacina: percentual entre os casos com informação (sim ou não).</p>'),
          "1 1 100%"))
```

```{r}
#| eval: !expr tem_car
# Funções dos gráficos desta aba
ordem_cat <- list(
  `Sexo` = c("Feminino", "Masculino", "Ignorado"),
  `Faixa etária` = c(niveis_faixa, "Ignorado"),
  `Raça/cor` = c("Branca", "Preta", "Amarela", "Parda", "Indígena", "Ignorado"),
  `Zona de residência` = c("Urbana", "Rural", "Periurbana", "Ignorado"),
  `Residência` = c("Mesmo município da unidade", "Outro município", "Ignorado"),
  `Oportunidade da coleta` = c("0 a 2 dias", "3 a 7 dias", "8 a 10 dias",
                               "Mais de 10 dias", "Sem data válida"))
barras_cat <- function(var, cor = "#1B3A5C") {
  d <- car_cat |> filter(variavel == var, virus == "Todos") |>
    mutate(categoria = factor(categoria, levels = rev(ordem_cat[[var]])),
           p = ifelse(n_total > 0, replace_na(n, 0) / n_total, 0),
           rot = ifelse(is.na(n), "<5", paste0(format(round(100 * p), trim = TRUE), "% (", n, ")")))
  ggplot(d, aes(p, categoria)) +
    geom_col(fill = cor, width = 0.7) +
    geom_text(aes(label = rot), hjust = -0.1, size = 3.6, colour = "#1A2B33") +
    facet_wrap(~unidade, ncol = 2) +
    scale_x_continuous(labels = label_percent(), expand = expansion(mult = c(0, 0.35))) +
    labs(x = "% dos casos com amostra", y = NULL) + tema
}
barras_bin <- function(grupo, cor = "#1D5C52") {
  d <- car_bin |> filter(grupo == !!grupo, virus == "Todos", !is.na(n_sim), n_validos > 0) |>
    mutate(p = n_sim / n_validos)
  ggplot(d, aes(p, reorder(variavel, p))) +
    geom_col(fill = cor, width = 0.7) +
    geom_text(aes(label = paste0(format(round(100 * p, 1), decimal.mark = ",", trim = TRUE),
                                 "% (", n_sim, "/", n_validos, ")")),
              hjust = -0.1, size = 3.4, colour = "#1A2B33") +
    facet_wrap(~unidade, ncol = 2) +
    scale_x_continuous(labels = label_percent(), expand = expansion(mult = c(0, 0.45))) +
    labs(x = "% entre os casos com informação (sim ou não)", y = NULL) + tema
}
```

::::: {.sg-row}

:::: {.sg-card style="flex:1 1 460px"}
::: {.sg-hd .azul}
Sexo
:::
::: {.sg-body}
```{r}
#| eval: !expr tem_car
#| fig-width: 7
#| fig-height: 3.2
barras_cat("Sexo")
```
:::
::::

:::: {.sg-card style="flex:1 1 460px"}
::: {.sg-hd .azul}
Faixa etária
:::
::: {.sg-body}
```{r}
#| eval: !expr tem_car
#| fig-width: 7
#| fig-height: 4.6
barras_cat("Faixa etária")
```
:::
::::

:::::

::::: {.sg-card}
::: {.sg-hd .roxo}
Fatores de risco e condições (casos com informação)
:::
::: {.sg-body}
```{r}
#| eval: !expr tem_car
#| fig-width: 14
#| fig-height: 6.5
#| out-width: "100%"
barras_bin("Fatores de risco", "#5B4A8A")
```
:::
:::::

::::: {.sg-card}
::: {.sg-hd .roxo}
Fatores de risco por vírus (% entre os casos com informação; células com menos de 5 casos em branco)
:::
::: {.sg-body}
```{r}
#| eval: !expr tem_car
#| fig-width: 14
#| fig-height: 6
#| out-width: "100%"
d <- car_bin |> filter(grupo == "Fatores de risco", virus != "Todos",
                       !is.na(n_sim), n_validos >= 5) |>
  mutate(p = n_sim / n_validos)
if (nrow(d) > 0) {
  ggplot(d, aes(virus, variavel, fill = p)) +
    geom_tile(colour = "white", linewidth = 0.4) +
    geom_text(aes(label = paste0(round(100 * p), "%"), colour = p > 0.5 * max(p)), size = 3) +
    facet_wrap(~unidade, ncol = 1) +
    scale_fill_gradient(low = "#EEEAF5", high = "#5B4A8A", labels = label_percent(), name = "%") +
    scale_colour_manual(values = c(`FALSE` = "#1A2B33", `TRUE` = "#FFFFFF"), guide = "none") +
    labs(x = NULL, y = NULL) + tema_g +
    theme(axis.text.x = element_text(angle = 30, hjust = 1))
} else {
  cat("Sem células com 5 casos ou mais para este gráfico.")
}
```
:::
:::::

::::: {.sg-row}

:::: {.sg-card style="flex:1 1 460px"}
::: {.sg-hd .verde}
Sintomas
:::
::: {.sg-body}
```{r}
#| eval: !expr tem_car
#| fig-width: 7
#| fig-height: 4.2
barras_bin("Sintomas")
```
:::
::::

:::: {.sg-card style="flex:1 1 460px"}
::: {.sg-hd .verde}
Vacina, antiviral e contato com animais
:::
::: {.sg-body}
```{r}
#| eval: !expr tem_car
#| fig-width: 7
#| fig-height: 4.2
barras_bin("Vacina, antiviral e exposição")
```
:::
::::

:::::

::::: {.sg-row}

:::: {.sg-card style="flex:1 1 460px"}
::: {.sg-hd .azul}
Raça/cor
:::
::: {.sg-body}
```{r}
#| eval: !expr tem_car
#| fig-width: 7
#| fig-height: 4.2
barras_cat("Raça/cor")
```
:::
::::

:::: {.sg-card style="flex:1 1 460px"}
::: {.sg-hd .azul}
Residência e zona
:::
::: {.sg-body}
```{r}
#| eval: !expr tem_car
#| fig-width: 7
#| fig-height: 2.6
barras_cat("Residência")
```
```{r}
#| eval: !expr tem_car
#| fig-width: 7
#| fig-height: 3.2
barras_cat("Zona de residência")
```
:::
::::

:::::

::::: {.sg-card}
::: {.sg-hd .azul}
Oportunidade da coleta: dias do início dos sintomas até a coleta (NT 9: preferencialmente do 3º ao 7º dia)
:::
::: {.sg-body}
```{r}
#| eval: !expr tem_car
#| fig-width: 14
#| fig-height: 3.2
#| out-width: "100%"
barras_cat("Oportunidade da coleta", "#B45309")
```
:::
:::::

::::: {.sg-card}
::: {.sg-hd .verde}
Influenza por tipo e subtipo, por semana epidemiológica de início dos sintomas
:::
::: {.sg-body}
```{r}
#| eval: !expr tem_car
#| fig-width: 14
#| fig-height: 6
#| out-width: "100%"
pal_sub <- c("A(H1N1)pdm09" = "#1D5C52", "A(H3N2)" = "#4F9A8B",
             "A não subtipado" = "#9AA7AD", "A não subtipável" = "#C8D0D4",
             "A inconclusivo" = "#B5BFC4", "A outro subtipo" = "#8A9BA3",
             "A sem informação do subtipo" = "#DDE3E6",
             "B Victoria" = "#5B4A8A", "B Yamagata" = "#B45309",
             "B linhagem não realizada" = "#B9B0D3", "B inconclusivo" = "#CFC7E2",
             "B outra linhagem" = "#8A6FB5", "B sem informação da linhagem" = "#E4DFF0")
if (nrow(car_sub) > 0) {
  car_sub |>
    group_by(unidade, se, subtipo) |> summarise(n = sum(n), .groups = "drop") |>
    complete(unidade, se = se_todas, subtipo, fill = list(n = 0)) |>
    mutate(se = fator_se(se)) |>
    ggplot(aes(se, n, fill = subtipo)) +
    geom_col(width = 0.8) + facet_wrap(~unidade, ncol = 1) +
    scale_fill_manual(values = pal_sub, name = NULL) +
    labs(x = "Semana epidemiológica", y = "Casos de influenza") + tema_g
} else {
  cat("Nenhum caso de influenza com amostra no período.")
}
```
:::
:::::

)-----"

pagina_metodologia <- r"-----(
## Metodologia

::::: {.sg-card}
::: {.sg-hd .azul}
Sobre o painel
:::
::: {.sg-body .azul}
Este painel acompanha o desempenho da Vigilância Sentinela de Síndrome Gripal (SG) nas unidades sentinelas da 15ª Regional de Saúde de Maringá. Ele mede a qualidade do processo de vigilância. Não descreve a situação epidemiológica de SRAG.

**Fonte dos dados:** ficha individual de SG e agregado semanal do Sivep-Gripe. Só dados agregados são publicados.

**Referências:** Nota Técnica nº 9, de 27/11/2025, SESA-PR (atualizada em 15/09/2026), e Caderno de Análise: Indicadores de Desempenho e Resultado das Unidades Sentinelas da Vigilância da Síndrome Gripal no Brasil, Ministério da Saúde.

**Meta:** todos os indicadores de processo e qualidade acima de 80%. A NT 9 prevê o cálculo trimestral. Este painel mostra o acumulado do ano até a última semana epidemiológica com dados (o período aparece no topo da página).

**Contagens por semana:** os gráficos e cartões de "amostras coletadas" contam amostras de SG, não o total de fichas notificadas.

**Faixas (indicadores percentuais):** 0% silencioso; 1 a 20% baixíssimo desempenho; 21 a 80% baixo desempenho; 81 a 100% meta atingida. No indicador 7, de 81 a 94% a meta é atingida com ressalva. No indicador 3, a NT 9 preconiza 5 amostras por semana no Paraná, e o Caderno de Análise do MS classifica de 4 a 20 amostras por SE como faixa recomendada. O painel usa a faixa do Caderno.

**Indicadores:** 1 SE com envio de agregado; 2 SE com coleta; 3 média de amostras por SE; 4 homogeneidade do envio; 5 definição de caso; 6 completude de raça/cor, escolaridade e antiviral; 7 amostras processadas por RT-PCR; 8 RT-PCR em até 10 dias; 9 casos encerrados em até 60 dias; 14 completude de contato com animais (indicador estadual). Os indicadores 10 e 11 estão na aba Resultado, e os 12 e 13 na aba Circulação viral.

**Caracterização epidemiológica:** descreve os casos de SG com amostra coletada (sexo, faixa etária, raça/cor, residência, fatores de risco, sintomas, vacina, antiviral, oportunidade da coleta e subtipos de influenza). Os dados vêm de `preparar_caracterizacao.R`, que grava só agregados e oculta contagens de 1 a 4 casos. Os rótulos dos códigos seguem o Dicionário de Dados SG de 25/05/2023.
:::
:::::

:::

```{r}
#| output: asis
emit(paste0('<p class="src">Fonte: Ficha SG individual e agregado semanal (Sivep-Gripe). ',
            'Dados agregados gerados em ', gerado, '. Dados preliminares, sujeitos a atualização.</p>'))
```
)-----"

# ---------------------------------------------------------------------------
# Montagem
# ---------------------------------------------------------------------------
montar_qmd <- function(unidades) {
  paginas_unidade <- vapply(unidades, function(u)
    gsub("{{UNIDADE}}", u, pagina_unidade, fixed = TRUE), character(1))
  ordem <- paste0('"', unidades, '"', collapse = ", ")
  setup <- gsub("{{ORDEM_UNIDADES}}", ordem, cabecalho_e_setup, fixed = TRUE)
  paste0(setup, "\n::: {.sg-wrap}\n", topo_qmd, pagina_resumo,
         paste(paginas_unidade, collapse = "\n"),
         pagina_resultado, pagina_circulacao, pagina_caracterizacao,
         pagina_metodologia, "\n:::\n")
}

# Dados demo apenas se NÃO existir o arquivo principal (nunca sobrescreve reais)
if (!file.exists(file.path(PASTA_DADOS, "indicadores_trimestre.csv"))) {
  message("Sem dados agregados em '", PASTA_DADOS, "'. Criando dados DEMO (ilustrativos).")
  gerar_dados_demo(PASTA_DADOS, UNIDADES)
}

writeLines(montar_qmd(UNIDADES), ARQUIVO_QMD, useBytes = TRUE)
writeLines(css_sentinela, ARQUIVO_CSS, useBytes = TRUE)
message("Arquivos criados: ", ARQUIVO_QMD, " e ", ARQUIVO_CSS)

# Privacidade: garante que dados individuais não vão para o Git
if (file.exists(".gitignore")) gi <- readLines(".gitignore") else gi <- character()
protegidos <- c("*.dbf", "*.DBF", "dados_brutos/", "dados_individuais/")
novos <- setdiff(protegidos, gi)
if (length(novos)) {
  writeLines(c(gi, novos), ".gitignore")
  message("Adicionado ao .gitignore: ", paste(novos, collapse = ", "))
}

if (RENDERIZAR) quarto::quarto_render(ARQUIVO_QMD)
