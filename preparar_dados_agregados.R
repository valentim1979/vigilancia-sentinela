# preparar_dados_agregados.R
# Transforma os CSVs de dados/ (gerados por script_indicadores_sg.R)
# para o formato esperado por criar_dashboard_sentinela.R em dados_agregados/.
#
# Formato SE entrada: "SSAAAA" (ex.: "012026")
# Formato SE saída:   AAAASS  (ex.: 202601)

library(dplyr)
library(readr)
library(tidyr)

PASTA_IN  <- "dados"
PASTA_OUT <- "dados_agregados"
dir.create(PASTA_OUT, showWarnings = FALSE)

nomes_unidades <- c(
  "6986609" = "UPA Zona Sul",
  "7023049" = "UPA Sarandi"
)

se_to_int <- function(se) {
  se <- as.character(se)
  as.integer(paste0(substr(se, 3, 6), substr(se, 1, 2)))
}

ler_pv <- function(f) read_csv2(file.path(PASTA_IN, f), show_col_types = FALSE)
ler_vg <- function(f) read_csv(file.path(PASTA_IN, f), show_col_types = FALSE)

# Período
atu <- ler_pv("atualizacao.csv")
periodo <- paste0(atu$ano, " (SE 01-", sprintf("%02d", atu$se_fim), ")")

# ---------------------------------------------------------------------------
# indicadores_trimestre.csv
# ---------------------------------------------------------------------------
ind_configs <- list(
  list(f="indicador_01.csv", n=1,  val="indicador_1_pct",   num="se_com_agregado", den="se_periodo"),
  list(f="indicador_02.csv", n=2,  val="indicador_2_pct",   num="se_com_coleta",   den="se_periodo"),
  list(f="indicador_03.csv", n=3,  val="indicador_3_media", num="total_amostras",   den="se_periodo"),
  list(f="indicador_04.csv", n=4,  val="indicador_4_pct",   num=NULL,              den="se_periodo"),
  list(f="indicador_05.csv", n=5,  val="indicador_5_pct",   num="atende_definicao",den="total_registros"),
  list(f="indicador_06.csv", n=6,  val="indicador_6_media", num=NULL,              den="total_registros"),
  list(f="indicador_07.csv", n=7,  val="indicador_7_pct",   num="processadas_pcr", den="amostras_enviadas"),
  list(f="indicador_08.csv", n=8,  val="indicador_8_pct",   num="ate_10_dias",     den="total_processadas"),
  list(f="indicador_09.csv", n=9,  val="indicador_9_pct",   num="encerrados_60d",  den="total_registros"),
  list(f="indicador_14.csv", n=14, val="indicador_14_pct",  num="preenchidos",     den="total_registros")
)

tri_lista <- lapply(ind_configs, function(cfg) {
  d <- ler_pv(cfg$f)
  d$unidade    <- nomes_unidades[as.character(d$COD_UNID)]
  d$periodo    <- periodo
  d$indicador  <- cfg$n
  d$valor      <- as.numeric(gsub(",", ".", d[[cfg$val]]))
  d$numerador  <- if (!is.null(cfg$num)) as.numeric(gsub(",", ".", d[[cfg$num]])) else NA_real_
  d$denominador<- if (!is.null(cfg$den)) as.numeric(gsub(",", ".", d[[cfg$den]])) else NA_real_
  d[, c("unidade", "periodo", "indicador", "valor", "numerador", "denominador")]
})

indicadores_trimestre <- bind_rows(tri_lista)
write_csv(indicadores_trimestre, file.path(PASTA_OUT, "indicadores_trimestre.csv"))
message("indicadores_trimestre.csv gravado (", nrow(indicadores_trimestre), " linhas)")

# ---------------------------------------------------------------------------
# indicadores_se.csv — série semanal por unidade e indicador
# ---------------------------------------------------------------------------
se_configs <- list(
  list(f="serie_ind05.csv", n=5,  se_col="SE_COLETA", val_col="indicador_5_pct"),
  list(f="serie_ind06.csv", n=6,  se_col="SE_COLETA", val_col="indicador_6_media"),
  list(f="serie_ind07.csv", n=7,  se_col="SE_COLETA", val_col="indicador_7_pct"),
  list(f="serie_ind08.csv", n=8,  se_col="SE_COLETA", val_col="indicador_8_pct"),
  list(f="serie_ind09.csv", n=9,  se_col="SE_PREENC", val_col="indicador_9_pct"),
  list(f="serie_ind14.csv", n=14, se_col="SE_COLETA", val_col="indicador_14_pct")
)

# Ind. 2 e 3 derivados de serie_amostras
amostras_se <- ler_vg("serie_amostras.csv") |>
  mutate(
    unidade = nomes_unidades[as.character(COD_UNID)],
    se      = se_to_int(SE_COLETA)
  )

ind2_se <- amostras_se |>
  transmute(unidade, se, indicador = 2L,
            valor = ifelse(amostras_semana > 0, 100, 0))

ind3_se <- amostras_se |>
  transmute(unidade, se, indicador = 3L, valor = amostras_semana)

se_lista <- c(list(ind2_se, ind3_se), lapply(se_configs, function(cfg) {
  d <- ler_vg(cfg$f)
  d |>
    mutate(
      unidade   = nomes_unidades[as.character(COD_UNID)],
      se        = se_to_int(.data[[cfg$se_col]]),
      indicador = cfg$n,
      valor     = as.numeric(.data[[cfg$val_col]])
    ) |>
    select(unidade, se, indicador, valor)
}))

indicadores_se <- bind_rows(se_lista) |> arrange(indicador, unidade, se)
write_csv(indicadores_se, file.path(PASTA_OUT, "indicadores_se.csv"))
message("indicadores_se.csv gravado (", nrow(indicadores_se), " linhas)")

# ---------------------------------------------------------------------------
# fichas_se.csv — amostras por SE (proxy de fichas SG nas sentinelas)
# ---------------------------------------------------------------------------
fichas_se <- amostras_se |>
  transmute(unidade, se, fichas = amostras_semana)
write_csv(fichas_se, file.path(PASTA_OUT, "fichas_se.csv"))
message("fichas_se.csv gravado (", nrow(fichas_se), " linhas)")

# ---------------------------------------------------------------------------
# resultado_proporcao_sg.csv — Ind. 10
# ---------------------------------------------------------------------------
ind10_serie <- ler_vg("serie_ind10.csv") |>
  filter(!is.na(SG_TOTAL), !is.na(TC_TOTAL)) |>
  mutate(
    unidade    = nomes_unidades[as.character(COD_UNID)],
    se         = se_to_int(SE_ATEND),
    atend_sg   = SG_TOTAL,
    atend_gerais = TC_TOTAL
  ) |>
  select(unidade, se, atend_sg, atend_gerais)
write_csv(ind10_serie, file.path(PASTA_OUT, "resultado_proporcao_sg.csv"))
message("resultado_proporcao_sg.csv gravado (", nrow(ind10_serie), " linhas)")

# ---------------------------------------------------------------------------
# resultado_positividade.csv — Ind. 11 (por vírus)
# ---------------------------------------------------------------------------
ind11 <- ler_pv("indicador_11.csv") |>
  mutate(unidade = nomes_unidades[as.character(COD_UNID)])

virus_se <- ler_vg("virus_semanal_unidade.csv") |>
  mutate(unidade = nomes_unidades[as.character(COD_UNID)])

positivos_virus <- virus_se |>
  group_by(unidade, virus) |>
  summarise(positivos = sum(n_casos, na.rm = TRUE), .groups = "drop")

testados_unid <- ind11 |>
  select(unidade, testados = total_testados)

resultado_positividade <- positivos_virus |>
  left_join(testados_unid, by = "unidade")
write_csv(resultado_positividade, file.path(PASTA_OUT, "resultado_positividade.csv"))
message("resultado_positividade.csv gravado (", nrow(resultado_positividade), " linhas)")

# ---------------------------------------------------------------------------
# resultado_virus_se.csv — Ind. 12
# ---------------------------------------------------------------------------
resultado_virus_se <- virus_se |>
  mutate(se = se_to_int(SE_PRISINT)) |>
  select(unidade, se, virus, n = n_casos)
write_csv(resultado_virus_se, file.path(PASTA_OUT, "resultado_virus_se.csv"))
message("resultado_virus_se.csv gravado (", nrow(resultado_virus_se), " linhas)")

# ---------------------------------------------------------------------------
# resultado_virus_faixa.csv — Ind. 13
# ---------------------------------------------------------------------------
virus_faixa <- ler_vg("virus_faixa_unidade.csv") |>
  mutate(unidade = nomes_unidades[as.character(COD_UNID)]) |>
  select(unidade, faixa_etaria, virus, n = n_casos)
write_csv(virus_faixa, file.path(PASTA_OUT, "resultado_virus_faixa.csv"))
message("resultado_virus_faixa.csv gravado (", nrow(virus_faixa), " linhas)")

message("\nDados agregados prontos em '", PASTA_OUT, "/'. Próximo passo: source('criar_dashboard_sentinela.R')")
