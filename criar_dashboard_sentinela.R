# criar_dashboard_sentinela.R
# Gera o arquivo sentinela.qmd (Quarto dashboard) do painel de desempenho da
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
# Texto do .qmd
# ---------------------------------------------------------------------------
cabecalho_e_setup <- r"-----(---
title: "Vigilância sentinela de síndrome gripal"
subtitle: "Indicadores de desempenho e resultado · 15ª Regional de Saúde de Maringá"
lang: pt
format:
  dashboard:
    scrolling: true
    nav-buttons: []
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
library(gt)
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

periodo_atual <- max(ind_tri$periodo)
ind_tri <- filter(ind_tri, periodo == periodo_atual)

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

cores <- c(
  "Meta atingida"              = "#0ca30c",
  "Meta atingida com ressalva" = "#7fcf7f",
  "Dentro do recomendado"      = "#0ca30c",
  "Baixo desempenho"           = "#fab219",
  "Baixíssimo desempenho"      = "#d03b3b",
  "Abaixo do recomendado"      = "#ec835a",
  "Acima do recomendado"       = "#6250d6",
  "Silencioso"                 = "#898781",
  "Sem dado"                   = "#e1e0d9"
)
cor_texto <- c(
  "Meta atingida" = "white", "Meta atingida com ressalva" = "#173404",
  "Dentro do recomendado" = "white", "Baixo desempenho" = "#412402",
  "Baixíssimo desempenho" = "white", "Abaixo do recomendado" = "#4A1B0C",
  "Acima do recomendado" = "white", "Silencioso" = "white", "Sem dado" = "#2c2c2a"
)

fmt <- function(ind, v) ifelse(is.na(v), "sem dado",
  ifelse(ind == 3, format(round(v, 1), decimal.mark = ","),
         paste0(round(v), "%")))

ind_tri <- ind_tri |>
  mutate(classe = classificar(indicador, valor),
         nome   = nomes[as.character(indicador)],
         grupo  = grupos[as.character(indicador)])

tema <- theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(), legend.position = "bottom")
```

)-----"

pagina_resumo <- r"-----(
# Resumo

## Row {height=22%}

```{r}
#| content: valuebox
#| title: "Período avaliado"
list(icon = "calendar3", color = "light", value = periodo_atual)
```

```{r}
#| content: valuebox
#| title: "Indicadores na meta"
d <- ind_tri |> group_by(unidade) |>
  summarise(ok = sum(classe %in% na_meta), n = n(), .groups = "drop")
list(icon = "check2-circle", color = "primary",
     value = paste(paste0(d$unidade, ": ", d$ok, " de ", d$n), collapse = " · "))
```

## Row

```{r}
#| title: "Semáforo dos indicadores de processo e qualidade"
unid <- sort(unique(ind_tri$unidade))
larga <- ind_tri |>
  mutate(txt = paste0(fmt(indicador, valor), " · ", classe)) |>
  select(grupo, indicador, nome, unidade, txt) |>
  pivot_wider(names_from = unidade, values_from = txt) |>
  arrange(match(grupo, c("Processo", "Qualidade")), indicador) |>
  mutate(nome = paste0(indicador, ". ", nome)) |>
  select(grupo, nome, all_of(unid))

tab <- larga |>
  gt(groupname_col = "grupo", rowname_col = "nome") |>
  tab_options(table.font.size = px(13), data_row.padding = px(6))

for (u in unid) {
  cl <- ind_tri |> filter(unidade == u) |>
    arrange(match(grupo, c("Processo", "Qualidade")), indicador) |> pull(classe)
  for (i in seq_along(cl)) {
    tab <- tab |> tab_style(
      style = list(cell_fill(color = cores[[cl[i]]]),
                   cell_text(color = cor_texto[[cl[i]]])),
      locations = cells_body(columns = all_of(u), rows = i))
  }
}
tab
```

```{r}
#| title: "Legenda"
leg <- tibble(Faixa = c("Meta atingida (81 a 100%)",
                        "Meta atingida com ressalva (ind. 7: 81 a 94%)",
                        "Baixo desempenho (21 a 80%)",
                        "Baixíssimo desempenho (1 a 20%)",
                        "Silencioso (0%)",
                        "Ind. 3: abaixo (1 a 3) · dentro (4 a 20) · acima (21 ou mais)"))
gt(leg) |> tab_options(table.font.size = px(12))
```
)-----"

pagina_unidade <- r"-----(
# {{UNIDADE}}

## Row {height=22%}

```{r}
#| content: valuebox
#| title: "Fichas SG no período"
u <- "{{UNIDADE}}"
list(icon = "clipboard2-pulse", color = "primary",
     value = sum(fichas_se$fichas[fichas_se$unidade == u]))
```

```{r}
#| content: valuebox
#| title: "Indicadores na meta"
d <- filter(ind_tri, unidade == u)
list(icon = "check2-circle", color = "success",
     value = paste(sum(d$classe %in% na_meta), "de", nrow(d)))
```

```{r}
#| content: valuebox
#| title: "Média de amostras por SE"
v <- ind_tri$valor[ind_tri$unidade == u & ind_tri$indicador == 3]
list(icon = "eyedropper", color = "light",
     value = fmt(3, v), caption = "Recomendado: 4 a 20")
```

## Row

```{r}
#| title: "Fichas SG por semana epidemiológica"
fichas_se |> filter(unidade == u) |>
  mutate(se = factor(se)) |>
  ggplot(aes(se, fichas, group = 1)) +
  geom_line(linewidth = 0.9, color = "#2a78d6") +
  geom_point(size = 2.5, color = "#2a78d6") +
  labs(x = "Semana epidemiológica", y = "Fichas SG") + tema
```

```{r}
#| title: "Indicador por semana epidemiológica"
ind_se |> filter(unidade == u) |>
  mutate(classe = classificar(indicador, valor),
         se = factor(se),
         ind = factor(paste0("Ind. ", indicador),
                      levels = rev(unique(paste0("Ind. ", sort(unique(indicador))))))) |>
  ggplot(aes(se, ind, fill = classe)) +
  geom_tile(color = "white", linewidth = 0.6) +
  geom_text(aes(label = fmt(indicador, valor), color = classe), size = 3.2) +
  scale_fill_manual(values = cores, name = NULL) +
  scale_color_manual(values = cor_texto, guide = "none") +
  labs(x = "Semana epidemiológica", y = NULL) + tema
```

## Row

```{r}
#| title: "Detalhe: numerador e denominador do período"
ind_tri |> filter(unidade == u) |>
  arrange(indicador) |>
  transmute(Indicador = paste0(indicador, ". ", nome),
            Valor = fmt(indicador, valor),
            Numerador = numerador, Denominador = denominador,
            Faixa = classe) |>
  gt() |> sub_missing(missing_text = "–") |>
  tab_options(table.font.size = px(12))
```
)-----"

pagina_resultado <- r"-----(
# Resultado

Indicadores de resultado (10 a 13). Não têm meta no Caderno de Análise; servem para leitura da circulação viral e da demanda por SG.

## Row

```{r}
#| title: "Ind. 10: casos de SG sobre consultas gerais, por SE"
r_prop |>
  mutate(prop = atend_sg / atend_gerais, se = factor(se)) |>
  ggplot(aes(se, prop, group = unidade, color = unidade)) +
  geom_line(linewidth = 0.9) + geom_point(size = 2.2) +
  scale_y_continuous(labels = label_percent(accuracy = 0.1, decimal.mark = ",")) +
  scale_color_manual(values = c("#2a78d6", "#eb6834"), name = NULL) +
  labs(x = "Semana epidemiológica", y = "Atendimentos SG / gerais") + tema
```

```{r}
#| title: "Ind. 11: positividade por vírus no período"
r_pos |>
  mutate(pos = positivos / testados) |>
  ggplot(aes(virus, pos, fill = unidade)) +
  geom_col(position = position_dodge(width = 0.7), width = 0.6) +
  scale_y_continuous(labels = label_percent(decimal.mark = ",")) +
  scale_fill_manual(values = c("#2a78d6", "#eb6834"), name = NULL) +
  labs(x = NULL, y = "Positividade") + tema
```

## Row

```{r}
#| title: "Ind. 12: circulação viral por SE de início dos sintomas"
r_vse |> mutate(se = factor(se)) |>
  ggplot(aes(se, n, fill = virus)) +
  geom_col(width = 0.7) + facet_wrap(~unidade, ncol = 1) +
  labs(x = "Semana epidemiológica", y = "Casos positivos", fill = NULL) + tema
```

```{r}
#| title: "Ind. 13: circulação viral por faixa etária"
r_vfx |>
  mutate(faixa_etaria = factor(faixa_etaria, levels = unique(faixa_etaria))) |>
  ggplot(aes(faixa_etaria, n, fill = virus)) +
  geom_col(width = 0.7) + facet_wrap(~unidade, ncol = 1) +
  labs(x = "Faixa etária", y = "Casos positivos", fill = NULL) + tema
```
)-----"

pagina_metodologia <- r"-----(
# Metodologia

## Row

```{r}
#| content: valuebox
#| title: "Última atualização dos dados agregados"
list(icon = "arrow-repeat", color = "light",
     value = format(file.mtime(file.path(pasta, "indicadores_trimestre.csv")), "%d/%m/%Y"))
```

## Row

::: {.card title="Sobre o painel"}
Este painel acompanha o desempenho da Vigilância Sentinela de Síndrome Gripal (SG) nas unidades sentinelas da 15ª Regional de Saúde de Maringá. Ele mede a qualidade do processo de vigilância. Não descreve a situação epidemiológica de SRAG.

**Fonte dos dados:** ficha individual de SG e agregado semanal do Sivep-Gripe. Só dados agregados são publicados.

**Referências:** Nota Técnica nº 9, de 27/11/2025, SESA-PR (atualizada em 15/09/2026), e Caderno de Análise: Indicadores de Desempenho e Resultado das Unidades Sentinelas da Vigilância da Síndrome Gripal no Brasil, Ministério da Saúde.

**Meta:** todos os indicadores de processo e qualidade acima de 80%. Cálculo trimestral.

**Faixas (indicadores percentuais):** 0% silencioso; 1 a 20% baixíssimo desempenho; 21 a 80% baixo desempenho; 81 a 100% meta atingida. No indicador 7, de 81 a 94% a meta é atingida com ressalva. No indicador 3, a média de 4 a 20 amostras por SE é a faixa recomendada.

**Indicadores:** 1 SE com envio de agregado; 2 SE com coleta; 3 média de amostras por SE; 4 homogeneidade do envio; 5 definição de caso; 6 completude de raça/cor, escolaridade e antiviral; 7 amostras processadas por RT-PCR; 8 RT-PCR em até 10 dias; 9 casos encerrados em até 60 dias; 14 completude de contato com animais (indicador estadual). Os indicadores 10 a 13 estão na página Resultado.
:::
)-----"

# ---------------------------------------------------------------------------
# Montagem
# ---------------------------------------------------------------------------
montar_qmd <- function(unidades) {
  paginas_unidade <- vapply(unidades, function(u)
    gsub("{{UNIDADE}}", u, pagina_unidade, fixed = TRUE), character(1))
  paste0(cabecalho_e_setup, pagina_resumo,
         paste(paginas_unidade, collapse = "\n"),
         pagina_resultado, pagina_metodologia)
}

# Dados demo apenas se NÃO existir o arquivo principal (nunca sobrescreve reais)
if (!file.exists(file.path(PASTA_DADOS, "indicadores_trimestre.csv"))) {
  message("Sem dados agregados em '", PASTA_DADOS, "'. Criando dados DEMO (ilustrativos).")
  gerar_dados_demo(PASTA_DADOS, UNIDADES)
}

writeLines(montar_qmd(UNIDADES), ARQUIVO_QMD, useBytes = TRUE)
message("Arquivo criado: ", ARQUIVO_QMD)

# Privacidade: garante que dados individuais não vão para o Git
if (file.exists(".gitignore")) gi <- readLines(".gitignore") else gi <- character()
protegidos <- c("*.dbf", "*.DBF", "dados_brutos/", "dados_individuais/")
novos <- setdiff(protegidos, gi)
if (length(novos)) {
  writeLines(c(gi, novos), ".gitignore")
  message("Adicionado ao .gitignore: ", paste(novos, collapse = ", "))
}

if (RENDERIZAR) quarto::quarto_render(ARQUIVO_QMD)
