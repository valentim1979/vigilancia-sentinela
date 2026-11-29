# ..........................................................................................
#   preparar_caracterizacao.R
#   Agregados para a aba "Caracterização epidemiológica" do painel da Vigilância Sentinela de SG
#   15ª Regional de Saúde de Maringá
# ..........................................................................................
# Lê a mesma base anonimizada que script_indicadores_sg.R (sg_ficha_anon_<ano>.rds em
# ~/SG_dados, ou a pasta definida em SG_DADOS no ~/.Renviron) e grava em dados_agregados/:
#
#   caracterizacao_categorica.csv    unidade, variavel, categoria, virus, n, n_total
#   caracterizacao_binaria.csv       unidade, grupo, variavel, virus, n_sim, n_validos
#   caracterizacao_subtipos.csv      unidade, se, subtipo, n
#
# POPULAÇÃO: casos de SG COM AMOSTRA COLETADA nas unidades sentinelas da 15ª RS no período
# (o mesmo conjunto "sg" de script_indicadores_sg.R). Não são todos os casos de SG atendidos.
# "virus" = "Todos" (todos os casos com amostra) ou o vírus identificado. Um caso com
# codetecção entra em mais de um vírus (mesma regra da seção 8 do script_indicadores_sg.R).
#
# PRIVACIDADE: o repositório é público. Este script NUNCA grava linha por caso. Contagens
# de 1 a 4 casos (N_MIN - 1) viram NA; em tabelas categóricas, se só uma célula do grupo
# for ocultada, a menor célula restante também é ocultada (para não dar para recalcular a
# primeira por subtração do total).
# [Inferência] O limite de 5 é uma sugestão, não vem da NT 9 nem do Caderno.
#
# CÓDIGOS: conferidos com o Dicionário de Dados SG de 25/05/2023 (SEXO 1/2/9; RACA 1-5/9;
# ZONA 1-3/9; GESTANTE 1-4 sim, 5 não, 6 não se aplica; ANTIVIRAL 1 = não, 2-4 = sim;
# PAC_AVESU 1 e 3 = sim; FLUA_SUBT 1 H1N1pdm09, 6 H3N2, 4 não subtipado, 7 não subtipável;
# PCR_FLUBLI 1 Victoria, 2 Yamagata, 3 não realizado). O script ainda imprime os valores
# de cada coluna para conferir com o seu export (ex.: PAC_AVESU = 0 não existe no dicionário
# e fica fora do cálculo).
#
# Rodar com o diretório de trabalho na RAIZ do repositório:
#   Rscript preparar_caracterizacao.R
# ..........................................................................................

library(dplyr)
library(tidyr)
library(lubridate)
library(MMWRweek)
library(readr)

N_MIN     <- 5
PASTA_OUT <- "dados_agregados"
dir.create(PASTA_OUT, showWarnings = FALSE)

# ---- Carregamento (mesma lógica do script_indicadores_sg.R) ----
readRenviron("~/.Renviron")
dir_sg_dados   <- path.expand(Sys.getenv("SG_DADOS", "~/SG_dados"))
arquivos_ficha <- sort(Sys.glob(file.path(dir_sg_dados, "sg_ficha_anon_*.rds")))
if (length(arquivos_ficha) == 0) {
  stop("Nenhuma base em ", dir_sg_dados, " - rode antes anonimizar_sg.R.")
}
arquivo_sg      <- tail(arquivos_ficha, 1)
ano_base        <- as.integer(sub(".*_([0-9]{4})\\.rds$", "\\1", arquivo_sg))
sg_raw          <- readRDS(arquivo_sg)
data_exportacao <- attr(sg_raw, "exportado_em")
message("Ficha SG: ", basename(arquivo_sg))

parse_data_dbf <- function(x) {
  if (inherits(x, "Date")) return(x)
  as.Date(as.character(x), tryFormats = c("%d/%m/%Y", "%Y-%m-%d", "%Y/%m/%d"))
}

unidades_15rs  <- c("6986609", "7023049")
nomes_unidades <- c("6986609" = "UPA Zona Sul", "7023049" = "UPA Sarandi")

periodo_inicio <- MMWRweek::MMWRweek2Date(ano_base, 1, 1)
periodo_fim    <- (data_exportacao - 1) - (as.integer(format(data_exportacao - 1, "%u")) - 6) %% 7

sg <- sg_raw %>%
  mutate(
    DT_COLETA  = parse_data_dbf(DT_COLETA),
    DT_PRISINT = parse_data_dbf(DT_PRISINT)
  ) %>%
  filter(
    COD_UNID %in% unidades_15rs,
    DT_COLETA >= periodo_inicio & DT_COLETA <= periodo_fim
  )
message("Casos com amostra no período: ", nrow(sg))

ch <- function(x) trimws(as.character(x))
se_to_int <- function(se) {
  se <- as.character(se)
  as.integer(paste0(substr(se, 3, 6), substr(se, 1, 2)))
}

campo_seguro <- function(df, nomes) {
  for (nome in nomes) if (nome %in% names(df)) return(df[[nome]])
  warning("Nenhuma das colunas [", paste(nomes, collapse = ", "), "] foi encontrada.",
          call. = FALSE)
  rep(NA_character_, nrow(df))
}

classificar_faixa_etaria <- function(idade, tipo_idade) {
  case_when(
    tipo_idade %in% c("1", "2")                        ~ "Menor de 1 ano",
    tipo_idade == "3" & as.numeric(idade) < 5           ~ "1 a 4 anos",
    tipo_idade == "3" & as.numeric(idade) %in% 5:19     ~ "5 a 19 anos",
    tipo_idade == "3" & as.numeric(idade) %in% 20:39    ~ "20 a 39 anos",
    tipo_idade == "3" & as.numeric(idade) %in% 40:59    ~ "40 a 59 anos",
    tipo_idade == "3" & as.numeric(idade) >= 60         ~ "60 anos ou mais",
    TRUE                                                 ~ NA_character_
  )
}

# ---- Vírus por caso (mesma regra da seção 8 do script_indicadores_sg.R) ----
pos_ifi_flu <- campo_seguro(sg, c("POSIFI_FLU", "POS_IFI_FLU"))
if_para4    <- campo_seguro(sg, c("IF_PARA4", "IFI_PARA4"))
flag_virus <- function(pcr_var, ifi_var = NULL) {
  if (is.null(ifi_var)) return(!is.na(pcr_var) & pcr_var == "1")
  (!is.na(pcr_var) & pcr_var == "1") | (is.na(pcr_var) & !is.na(ifi_var) & ifi_var == "1")
}

for (col in c("FLUA_SUBT", "PCR_FLUBLI")) {
  if (!col %in% names(sg)) { warning("Coluna ", col, " ausente; subtipos ficam sem informação.", call. = FALSE); sg[[col]] <- NA_character_ }
}

sg <- sg %>%
  mutate(
    `Influenza A` = (!is.na(PCR_FLU) & PCR_FLU == "1") |
                     (is.na(PCR_FLU) & !is.na(IFI_FLU) & IFI_FLU == "1"),
    `Influenza B` = (!is.na(PCR_FLU) & PCR_FLU == "2") |
                     (is.na(PCR_FLU) & !is.na(IFI_FLU) & IFI_FLU == "2"),
    `Influenza (não subtipado)` =
      (!is.na(POS_PCRFLU) & POS_PCRFLU == "1" & is.na(PCR_FLU)) |
      (is.na(POS_PCRFLU) & !is.na(pos_ifi_flu) & pos_ifi_flu == "1" & is.na(IFI_FLU)),
    `SARS-CoV-2`               = flag_virus(PCR_SARS2),
    `VSR`                      = flag_virus(PCR_VRS,   IFI_VRS),
    `Parainfluenza 1`          = flag_virus(PCR_PARA1, IFI_PARA1),
    `Parainfluenza 2`          = flag_virus(PCR_PARA2, IFI_PARA2),
    `Parainfluenza 3`          = flag_virus(PCR_PARA3, IFI_PARA3),
    `Parainfluenza 4`          = flag_virus(PCR_PARA4, if_para4),
    `Adenovírus`               = flag_virus(PCR_ADENO, IFI_ADENO),
    `Metapneumovírus`          = flag_virus(PCR_METAP),
    `Bocavírus`                = flag_virus(PCR_BOCA),
    `Rinovírus`                = flag_virus(PCR_RINO),
    `Outro vírus respiratório` = flag_virus(PCR_OUTRO, IFI_OUTRO)
  )
virus_cols <- c("Influenza A", "Influenza B", "Influenza (não subtipado)", "SARS-CoV-2",
                "VSR", "Parainfluenza 1", "Parainfluenza 2", "Parainfluenza 3",
                "Parainfluenza 4", "Adenovírus", "Metapneumovírus", "Bocavírus",
                "Rinovírus", "Outro vírus respiratório")

# ---- Variáveis categóricas (rótulos) ----
sg <- sg %>%
  mutate(
    unidade   = nomes_unidades[as.character(COD_UNID)],
    sexo_cat  = case_when(ch(SEXO) == "1" ~ "Masculino", ch(SEXO) == "2" ~ "Feminino",
                          TRUE ~ "Ignorado"),
    faixa_cat = coalesce(classificar_faixa_etaria(IDADE, TP_IDADE), "Ignorado"),
    raca_cat  = case_when(ch(RACA) == "1" ~ "Branca", ch(RACA) == "2" ~ "Preta",  # dicionário: "2-Negra"
                          ch(RACA) == "3" ~ "Amarela", ch(RACA) == "4" ~ "Parda",
                          ch(RACA) == "5" ~ "Indígena", TRUE ~ "Ignorado"),
    zona_cat  = case_when(ch(ZONA) == "1" ~ "Urbana", ch(ZONA) == "2" ~ "Rural",
                          ch(ZONA) == "3" ~ "Periurbana", TRUE ~ "Ignorado"),
    opo_cat   = case_when(
      is.na(DT_COLETA - DT_PRISINT) | as.numeric(DT_COLETA - DT_PRISINT) < 0 ~ "Sem data válida",
      as.numeric(DT_COLETA - DT_PRISINT) <= 2  ~ "0 a 2 dias",
      as.numeric(DT_COLETA - DT_PRISINT) <= 7  ~ "3 a 7 dias",
      as.numeric(DT_COLETA - DT_PRISINT) <= 10 ~ "8 a 10 dias",
      TRUE                                      ~ "Mais de 10 dias"),
    resid_cat = case_when(
      is.na(COD_MUNRES) | ch(COD_MUNRES) == "" ~ "Ignorado",
      substr(ch(COD_MUNRES), 1, 6) == substr(ch(COD_MUNIC), 1, 6) ~ "Mesmo município da unidade",
      TRUE ~ "Outro município")
  )

# Repete cada caso para "Todos" e para cada vírus em que foi positivo
por_virus <- function(df) {
  bind_rows(c(
    list(mutate(df, virus = "Todos")),
    lapply(virus_cols, function(v) mutate(df[df[[v]] %in% TRUE, ], virus = v))
  ))
}
sg_v <- por_virus(sg)

# ---- 1. Variáveis categóricas ----
vars_cat <- c(`Sexo` = "sexo_cat", `Faixa etária` = "faixa_cat", `Raça/cor` = "raca_cat",
              `Zona de residência` = "zona_cat", `Residência` = "resid_cat",
              `Oportunidade da coleta` = "opo_cat")

cat_long <- bind_rows(lapply(names(vars_cat), function(nm) {
  sg_v %>%
    count(unidade, virus, categoria = .data[[vars_cat[[nm]]]], name = "n") %>%
    mutate(variavel = nm)
}))

suprimir_cat <- function(d, n_min = N_MIN) {
  d %>%
    group_by(unidade, variavel, virus) %>%
    group_modify(~ {
      x   <- .x
      tot <- sum(x$n)
      m   <- x$n > 0 & x$n < n_min
      if (sum(m) == 1) {
        cand <- which(!m & x$n > 0)
        if (length(cand)) m[cand[which.min(x$n[cand])]] <- TRUE
      }
      x$n_total <- tot
      x$n       <- ifelse(m, NA_integer_, x$n)
      x
    }) %>%
    ungroup() %>%
    select(unidade, variavel, categoria, virus, n, n_total)
}
cat_out <- suprimir_cat(cat_long)

# ---- 2. Variáveis binárias: lista(grupo, rótulo, coluna, códigos "sim", códigos "não") ----
bin_vars <- list(
  list("Fatores de risco", "Gestante",              "GESTANTE",   c("1", "2", "3", "4"), "5"),
  list("Fatores de risco", "Puérpera",              "PUERPERA",   "1", "2"),
  list("Fatores de risco", "Síndrome de Down",      "SIND_DOWN",  "1", "2"),
  list("Fatores de risco", "Diabetes",              "DIABETES",   "1", "2"),
  list("Fatores de risco", "Imunodepressão",        "IMUNODEPRE", "1", "2"),
  list("Fatores de risco", "Doença cardiovascular", "CARDIOVASC", "1", "2"),
  list("Fatores de risco", "Doença hepática",       "HEPATICA",   "1", "2"),
  list("Fatores de risco", "Doença neurológica",    "NEUROLOGIC", "1", "2"),
  list("Fatores de risco", "Doença renal",          "RENAL",      "1", "2"),
  list("Fatores de risco", "Pneumopatia",           "PNEUMOPAT",  "1", "2"),
  list("Fatores de risco", "Obesidade",             "OBESIDADE",  "1", "2"),
  list("Fatores de risco", "Doença hematológica",   "HEMATOLOGI", "1", "2"),
  list("Fatores de risco", "Asma",                  "ASMA",       "1", "2"),
  list("Fatores de risco", "Tabagismo",             "TABAG",      "1", "2"),
  list("Sintomas", "Febre",            "FEBRE",      "1", "2"),
  list("Sintomas", "Tosse",            "TOSSE",      "1", "2"),
  list("Sintomas", "Dor de garganta",  "DOR_GARGAN", "1", "2"),
  list("Sintomas", "Outros sintomas",  "OUT_SINT",   "1", "2"),
  list("Vacina, antiviral e exposição", "Vacina contra influenza", "VACINA",     "1", "2"),
  # ANTIVIRAL: 1 = Não; 2 = Oseltamivir; 3 = Zanamivir; 4 = Outro; 9 = Ignorado
  list("Vacina, antiviral e exposição", "Uso de antiviral",        "ANTIVIRAL",  c("2", "3", "4"), "1"),
  # PAC_AVESU: 1 = aves/suínos; 2 = nenhum; 3 = outros animais; 9 = Ignorado
  list("Vacina, antiviral e exposição", "Contato com aves, suínos ou outros animais", "PAC_AVESU", c("1", "3"), "2")
)

# Confere os códigos presentes no seu export (todos os casos, sem agrupar)
for (v in bin_vars) {
  col <- v[[3]]
  if (col %in% names(sg)) {
    t <- table(ch(sg[[col]]), useNA = "ifany")
    message(sprintf("%-11s valores: %s", col, paste(names(t), t, sep = "=", collapse = ", ")))
  } else {
    message(sprintf("%-11s COLUNA AUSENTE", col))
  }
}
for (col in c("RACA", "ZONA", "SEXO", "FLUA_SUBT", "PCR_FLUBLI")) {
  t <- table(ch(sg[[col]]), useNA = "ifany")
  message(sprintf("%-11s valores: %s", col, paste(names(t), t, sep = "=", collapse = ", ")))
}

bin_long <- bind_rows(lapply(bin_vars, function(v) {
  col <- v[[3]]
  if (!col %in% names(sg_v)) return(NULL)
  x   <- ch(sg_v[[col]])
  sim <- x %in% v[[4]]
  nao <- x %in% v[[5]]
  sg_v %>%
    mutate(.sim = sim, .val = sim | nao) %>%
    group_by(unidade, virus) %>%
    summarise(n_sim = sum(.sim), n_validos = sum(.val), .groups = "drop") %>%
    mutate(grupo = v[[1]], variavel = v[[2]])
}))

bin_out <- bin_long %>%
  mutate(
    n_nao = n_validos - n_sim,
    mascara = (n_sim > 0 & n_sim < N_MIN) | (n_nao > 0 & n_nao < N_MIN),
    n_sim = ifelse(mascara, NA_integer_, n_sim)
  ) %>%
  select(unidade, grupo, variavel, virus, n_sim, n_validos)

# ---- 3. Subtipos de influenza por SE de início dos sintomas ----
subt_out <- bind_rows(
  sg %>% filter(`Influenza A`) %>%
    transmute(unidade, se = se_to_int(SE_PRISINT), subtipo = case_when(
      ch(FLUA_SUBT) == "1" ~ "A(H1N1)pdm09",
      ch(FLUA_SUBT) == "6" ~ "A(H3N2)",
      ch(FLUA_SUBT) == "4" ~ "A não subtipado",
      ch(FLUA_SUBT) == "7" ~ "A não subtipável",
      ch(FLUA_SUBT) == "8" ~ "A inconclusivo",
      ch(FLUA_SUBT) == "5" ~ "A outro subtipo",
      TRUE                 ~ "A sem informação do subtipo")),
  sg %>% filter(`Influenza B`) %>%
    transmute(unidade, se = se_to_int(SE_PRISINT), subtipo = case_when(
      ch(PCR_FLUBLI) == "1" ~ "B Victoria",
      ch(PCR_FLUBLI) == "2" ~ "B Yamagata",
      ch(PCR_FLUBLI) == "3" ~ "B linhagem não realizada",
      ch(PCR_FLUBLI) == "4" ~ "B inconclusivo",
      ch(PCR_FLUBLI) == "5" ~ "B outra linhagem",
      TRUE                  ~ "B sem informação da linhagem"))
) %>%
  filter(!is.na(se)) %>%
  count(unidade, se, subtipo, name = "n")

# ---- Gravação (só agregados) ----
write_csv(cat_out,  file.path(PASTA_OUT, "caracterizacao_categorica.csv"))
write_csv(bin_out,  file.path(PASTA_OUT, "caracterizacao_binaria.csv"))
write_csv(subt_out, file.path(PASTA_OUT, "caracterizacao_subtipos.csv"))
message("Agregados de caracterização gravados em '", PASTA_OUT, "/'. Próximo passo: ",
        "Rscript criar_dashboard_sentinela.R")
