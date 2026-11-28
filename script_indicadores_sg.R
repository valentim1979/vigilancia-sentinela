# ..........................................................................................
#                                       SOBRE ESSE SCRIPT
# ..........................................................................................
# Script: Indicadores da Vigilância Sentinela de Síndrome Gripal (SG)
# Escopo: 15ª Regional de Saúde - Maringá/PR
# Base legal:
#   - NOTA TÉCNICA Nº 9, de 27/11/2025 - Atualizada em 15/09/2026 (SESA-PR):
#     define os 14 indicadores e ATUALIZOU a definição de caso de SG.
#   - Caderno de Análise - Indicadores de Desempenho e Resultado das
#     Unidades Sentinelas da Vigilância da Síndrome Gripal no Brasil
#     (CGCOVID/DEDT/SVSA/MS, versão preliminar 2024): traz o "MÉTODO DE
#     CÁLCULO" oficial de cada indicador - é a fonte usada abaixo.
# Fonte dos dados: Ficha de Registro Individual - Casos de SG que
#     realizaram coleta de amostra (SIVEP-Gripe), export .dbf.
#
# [Não verificado] IMPORTANTE - conflito de datas entre as duas fontes:
# O Caderno de Análise é de 2024 (a própria capa diz "versão preliminar...
# 2024") e usa, no Indicador 5, a definição de caso ANTIGA de SG:
# "febre, mesmo que referida, acompanhada de tosse ou dor de garganta,
# com início dos sintomas nos últimos 7 dias" (a mesma definição que
# aparece no rodapé do Instrutivo de 25/05/2023). A NT9 (atualizada em
# 15/09/2026) MUDOU essa definição para: infecção respiratória com início
# nos últimos 10 dias + pelo menos 2 de 4 grupos de sintomas, sendo pelo
# menos 1 respiratório. Portanto, o Indicador 5 abaixo foi implementado
# com a definição NOVA (da NT9, vigente hoje), não com a fórmula literal
# e desatualizada do Caderno - ver comentário na função indicador_5().
#
# Os Indicadores 1 e 10 vêm da FICHA DE AGREGADO SEMANAL (atendimentos por
# SG e consultas gerais por unidade e semana), exportada em DBF à parte; o
# SIVEP-Gripe também os calcula (menu RELATÓRIOS > INDICADORES), o que
# serve para conferir. Sem essa base, os dois ficam de fora.
#
# Fórmulas conferidas contra o Caderno de Análise e a NT9 (atualizada em
# 15/09/2026) em 25/10/2026.
#
# ..........................................................................................
#                               CONVENÇÕES USADAS NESTE SCRIPT
# ..........................................................................................
# - Variáveis ORIGINAIS do banco (nomes do Dicionário de Dados) em MAIÚSCULAS.
# - Variáveis CRIADAS na análise em minúsculas.
# - Cada indicador tem cabeçalho dizendo a página do Caderno de onde a
#   fórmula foi tirada, e as suposições feitas quando a fórmula do Caderno
#   deixava algo em aberto.

# [Inferência] Este script assume que vai ser executado com o diretório
# de trabalho (working directory) na RAIZ do repositório do site
# (ex.: setwd() para a pasta do repo, ou abrir o projeto/.Rproj de lá),
# porque ele salva em "./dados" e "./img" - pastas na raiz do site
# Quarto, para as páginas .qmd lerem diretamente. Se rodar de outro
# lugar, ajuste esses dois caminhos ou rode getwd() para conferir antes.
#
# IMPORTANTE - PRIVACIDADE: a Ficha SG tem campos de identificação
# (CPF, CNS, nome, nome da mãe, endereço, telefone). Este script NUNCA
# escreve o data frame "sg" bruto (ou qualquer subconjunto linha-a-caso
# dele) em arquivo - só agrega por unidade/semana/faixa etária antes de
# salvar. Isso é proposital: o repositório do site é PÚBLICO no GitHub
# Pages. Se algum dia for adicionar uma nova exportação, cheque à mão
# que ela não carrega CPF/nome/endereço antes de fazer commit.

# ..........................................................................................
#                                        ---- PACOTES ----
# ..........................................................................................
# install.packages(c("foreign", "dplyr", "tidyr", "lubridate", "stringr",
#                     "MMWRweek", "readr"))

library(foreign)     # leitura de DBF
library(dplyr)
library(tidyr)
library(lubridate)
library(stringr)
library(MMWRweek)    # cálculo de semana epidemiológica
library(readr)
library(ggplot2)     # gráficos por semana epidemiológica (seção 7)

# ..........................................................................................
#                          ---- 1. CARREGAMENTO E PREPARO DOS DADOS ----
# ..........................................................................................

# As bases vêm de ~/SG_dados (fora do ~/Work, que vai para o OneDrive):
# anonimizar_sg.R lê o DBF bruto baixado em ~/SG_entrada, mantém só as
# colunas de colunas_permitidas.txt e as unidades da 15ª RS, grava
# sg_ficha_anon_<ano>.rds / sg_agregado_<ano>.rds e apaga o bruto. A pasta
# pode ser trocada pela variável SG_DADOS (~/.Renviron). Usa o ano mais
# recente disponível.
readRenviron("~/.Renviron")
dir_sg_dados <- path.expand(Sys.getenv("SG_DADOS", "~/SG_dados"))
arquivos_ficha <- sort(Sys.glob(file.path(dir_sg_dados, "sg_ficha_anon_*.rds")))
if (length(arquivos_ficha) == 0) {
  stop("Nenhuma base em ", dir_sg_dados, " - jogue o DBF da Ficha SG em ",
       "~/SG_entrada (ou rode Rscript anonimizar_sg.R).")
}
arquivo_sg <- tail(arquivos_ficha, 1)
ano_base   <- as.integer(sub(".*_([0-9]{4})\\.rds$", "\\1", arquivo_sg))
sg_raw     <- readRDS(arquivo_sg)
data_exportacao <- attr(sg_raw, "exportado_em")
message("Ficha SG: ", basename(arquivo_sg), " (exportada em ", format(data_exportacao, "%d/%m/%Y"), ")")

# Ficha de Agregado Semanal (Indicadores 1 e 10) - opcional: sem ela os
# dois indicadores ficam de fora, como antes.
arquivo_agregado <- file.path(dir_sg_dados, paste0("sg_agregado_", ano_base, ".rds"))
agregado_raw <- if (file.exists(arquivo_agregado)) readRDS(arquivo_agregado)

# [Corrigido] O dicionário de dados da Ficha SG descreve os campos de data
# como "Date DD/MM/AAAA" (formato brasileiro), não o formato ISO
# "AAAA-MM-DD" que `as.Date()` assume por padrão. Se o campo já vier como
# Date (o `foreign::read.dbf` às vezes já converte campos de data do DBF),
# deixamos como está; se vier como texto, tentamos primeiro o formato
# brasileiro e depois o ISO, sem travar em erro se um dos formatos não
# bater (retorna NA para essas entradas, com aviso).
parse_data_dbf <- function(x) {
  if (inherits(x, "Date")) return(x)
  as.Date(as.character(x), tryFormats = c("%d/%m/%Y", "%Y-%m-%d", "%Y/%m/%d"))
}

# Filtra para as unidades sentinelas da 15ª RS (Maringá e Sarandi, conforme
# Tabela 1 da NT9: UPA Zona Sul - CNES 6986609; Unidade de Pronto
# Atendimento Sarandi - CNES 7023049).
# [Inferência] Ajustar a lista se houver outras unidades sentinelas na região.
unidades_15rs <- c("6986609", "7023049")

# Período de referência: da SE 1 do ano da base até o último sábado antes
# da exportação (última semana epidemiológica completa).
# [Corrigido] O início era 01/01, que em 2026 ainda é a SE 53 de 2025 - essa
# semana entrava no denominador "Nº de SE no período" (38 em vez de 37 até
# a SE 37) e baixava os Indicadores 2 e 4.
periodo_inicio <- MMWRweek::MMWRweek2Date(ano_base, 1, 1)
periodo_fim    <- (data_exportacao - 1) - (as.integer(format(data_exportacao - 1, "%u")) - 6) %% 7
message("Período analisado: ", format(periodo_inicio, "%d/%m/%Y"), " a ", format(periodo_fim, "%d/%m/%Y"))

sg <- sg_raw %>%
  mutate(
    DT_PREENC  = parse_data_dbf(DT_PREENC),
    DT_COLETA  = parse_data_dbf(DT_COLETA),
    DT_PRISINT = parse_data_dbf(DT_PRISINT),
    DT_ENCERRA = parse_data_dbf(DT_ENCERRA),
    PCR_DATA   = parse_data_dbf(PCR_DATA),
    IFI_DATA   = parse_data_dbf(IFI_DATA)
  ) %>%
  filter(
    COD_UNID %in% unidades_15rs,
    DT_COLETA >= periodo_inicio & DT_COLETA <= periodo_fim
  )

# Gera a lista de semanas epidemiológicas esperadas no período (formato
# "AAAASS", ex. "202601"), usada como denominador em vários indicadores
# ("Número de SE no período analisado" / "Número de SE ativas no período").
# [Inferência] Confirmar se esse formato bate com o formato real do campo
# SE_COLETA/SE_PRISINT do seu export.
# [Corrigido] O campo real SE_COLETA/SE_PRISINT do seu export vem no
# formato "SSAAAA" (semana com 2 dígitos + ano com 4 dígitos, ex.
# "012026" = semana 1 de 2026) - a ordem INVERSA do que eu tinha
# implementado antes ("AAAASS"). Isso causava um bug real: o cálculo do
# Indicador 4 e o gráfico de amostras semanais fazem um cruzamento
# (join) desta lista gerada com o campo real SE_COLETA da base; como os
# formatos não batiam, o cruzamento não encontrava nada e tudo saía
# zerado - foi exatamente o que apareceu no gráfico "amostras_semanais.png"
# que você mandou (todas as barras em 0, mesmo havendo dados reais).
# [Não verificado] Inferi o formato "SSAAAA" comparando os eixos X dos
# seus próprios gráficos (Indicadores 5 a 14 saíram certos: "012026" a
# "372026"), não contra a documentação oficial do SIVEP-Gripe - se algum
# gráfico ainda sair estranho depois desta correção, pode ser um detalhe
# a mais no formato (ex. zero à esquerda faltando) que eu não peguei.
gerar_semanas_epi <- function(data_ini, data_fim) {
  datas   <- seq.Date(as.Date(data_ini), as.Date(data_fim), by = "day")
  semanas <- MMWRweek::MMWRweek(datas)
  unique(paste0(sprintf("%02d", semanas$MMWRweek), semanas$MMWRyear))
}
semanas_periodo <- gerar_semanas_epi(periodo_inicio, periodo_fim)

# Ordena rótulos de semana "SSAAAA" CRONOLOGICAMENTE (não alfabeticamente)
# nos gráficos. Isso importa se o período algum dia cruzar a virada do
# ano: em ordem de texto, "012026" viria antes de "532025", o que é
# cronologicamente errado (532025 é semana 53 de 2025, ou seja, ANTERIOR
# a 012026). Não afeta o período atual (só 2026), mas deixa o gráfico à
# prova de período futuro que cruze dezembro/janeiro.
ordenar_se <- function(vetor_se) {
  ano <- as.numeric(substr(vetor_se, 3, 6))
  sem <- as.numeric(substr(vetor_se, 1, 2))
  niveis <- vetor_se[order(ano, sem)]
  factor(vetor_se, levels = unique(niveis))
}

# "Preenchido" = não é NA, não é string vazia e não é "9-Ignorado".
preenchido <- function(x, ignorado = "9") {
  x_chr <- trimws(as.character(x))
  !(is.na(x) | x_chr == "" | x_chr == ignorado)
}

# Classificação de desempenho genérica (0% / 1-20% / 21-80% / 81-100%),
# usada no Caderno para a maioria dos indicadores em %.
classificar_desempenho <- function(pct) {
  case_when(
    is.na(pct)  ~ NA_character_,
    pct == 0    ~ "Silencioso",
    pct <= 20   ~ "Baixíssimo Desempenho",
    pct <= 80   ~ "Baixo Desempenho",
    TRUE        ~ "Meta Atingida"
  )
}

# ..........................................................................................
#         ---- 2. INDICADORES DE PROCESSO ----
# ..........................................................................................

# Indicador 1 - % de SE com envio de dados agregados
# [Fórmula oficial - Caderno p.15] Nº de SE com registro de dados agregados
# (SG e atendimento geral) / Nº de SE no período analisado, x 100. É o
# mesmo que o SIVEP-Gripe dá pronto em RELATÓRIOS > INDICADORES > "% DE
# SEMANAS COM INFORMAÇÃO DE AGREGADO SEMANAL DE ATENDIMENTOS POR SG".
# Calculado da Ficha de Agregado Semanal: a semana conta quando o registro
# da unidade tem os dois totais (SG_TOTAL e TC_TOTAL) preenchidos.
# Classificação: as faixas gerais do Caderno (p.16) e da NT9 (item 4.3).
indicador_1 <- function(agregado, semanas) {
  agregado %>%
    filter(SE_ATEND %in% semanas, !is.na(SG_TOTAL), !is.na(TC_TOTAL)) %>%
    distinct(COD_UNID, SE_ATEND) %>%
    count(COD_UNID, name = "se_com_agregado") %>%
    mutate(
      se_periodo      = length(semanas),
      indicador_1_pct = round(100 * se_com_agregado / se_periodo, 1),
      classificacao   = classificar_desempenho(indicador_1_pct)
    )
}

# Indicador 2 - % de SE com coleta de amostras de SG em US
# [Fórmula oficial - Caderno p.20] Número de SE com envio de amostras /
# Número de SE ativas no período, x 100.
indicador_2 <- function(df, semanas) {
  df %>%
    filter(!is.na(DT_COLETA)) %>%
    distinct(COD_UNID, SE_COLETA) %>%
    count(COD_UNID, name = "se_com_coleta") %>%
    mutate(
      se_periodo      = length(semanas),
      indicador_2_pct = round(100 * se_com_coleta / se_periodo, 1),
      classificacao   = classificar_desempenho(indicador_2_pct)
    )
}

# Indicador 3 - Média de amostras de casos de SG em US por SE
# [Fórmula oficial - Caderno p.26] Total de amostras enviadas / Número de
# SE ativas no período analisado (NÃO é percentual).
# Classificação oficial do Caderno (adaptada da NT nº 13/2023-CGVDI, que é
# NACIONAL): Silencioso=0 | Abaixo do recomendado=1-3 | Dentro do
# recomendado=4-20 | Acima do recomendado=21+.
# [Não verificado] Essa faixa nacional (4-20) é MAIS FROUXA que a meta da
# NT9/PR, que preconiza exatamente 5 amostras semanais por US (Tabela 2
# da NT9). Mantive a classificação oficial do Caderno abaixo, mas cuidado
# ao usar "Dentro do recomendado" como sinônimo de "cumprindo a meta do
# Paraná" - não são a mesma régua.
classificar_indicador3 <- function(media) {
  case_when(
    is.na(media)      ~ NA_character_,
    media == 0        ~ "Silencioso",
    media <= 3         ~ "Abaixo do recomendado",
    media <= 20        ~ "Dentro do recomendado",
    TRUE               ~ "Acima do recomendado"
  )
}
indicador_3 <- function(df, semanas) {
  df %>%
    filter(!is.na(DT_COLETA)) %>%
    count(COD_UNID, name = "total_amostras") %>%
    mutate(
      se_periodo        = length(semanas),
      indicador_3_media  = round(total_amostras / se_periodo, 2),
      classificacao      = classificar_indicador3(indicador_3_media)
    )
}

# Indicador 4 - Homogeneidade em % de envio de amostras de SG em US
# [Fórmula oficial - Caderno p.31] Média simples entre:
#   (a) Indicador 2 (% de SE com envio de amostras)
#   (b) % de SE com envio ENTRE 4 e 20 amostras naquela semana
# Indicador 4 = (a + b) / 2
indicador_4 <- function(df, semanas) {
  contagem <- df %>%
    filter(!is.na(DT_COLETA)) %>%
    count(COD_UNID, SE_COLETA, name = "amostras_semana")

  base_completa <- tidyr::expand_grid(
    COD_UNID  = unique(df$COD_UNID),
    SE_COLETA = semanas
  ) %>%
    left_join(contagem, by = c("COD_UNID", "SE_COLETA")) %>%
    mutate(amostras_semana = tidyr::replace_na(amostras_semana, 0))

  pct_4a20 <- base_completa %>%
    group_by(COD_UNID) %>%
    summarise(
      se_periodo         = n(),
      se_dentro_4a20      = sum(amostras_semana >= 4 & amostras_semana <= 20),
      pct_se_4a20         = round(100 * se_dentro_4a20 / se_periodo, 1),
      .groups = "drop"
    )

  ind2 <- indicador_2(df, semanas) %>% select(COD_UNID, indicador_2_pct)

  pct_4a20 %>%
    left_join(ind2, by = "COD_UNID") %>%
    mutate(
      indicador_4_pct = round((indicador_2_pct + pct_se_4a20) / 2, 1),
      classificacao   = classificar_desempenho(indicador_4_pct)
    )
}

# ..........................................................................................
#         ---- 3. INDICADORES DE QUALIDADE ----
# ..........................................................................................

# Indicador 5 - % de registros que atendem à definição de caso de SG em US
# [ADAPTADO - ver aviso no topo do script] O Caderno (p.37) calcula este
# indicador com a definição ANTIGA de caso (febre + tosse/dor de garganta,
# <=7 dias). Como a NT9 mudou a definição, implementei com a definição
# NOVA e vigente da NT9: infecção respiratória com início <= 10 dias E
# pelo menos 2 dos 4 campos de sintoma da ficha (Febre/Tosse/Dor de
# Garganta/Outros) E pelo menos 1 respiratório confirmado (Tosse ou Dor de
# Garganta - a ficha não tem campo próprio para coriza/congestão nasal).
# A "diferença de datas" (DT_COLETA - DT_PRISINT), citada no Caderno como
# base do critério temporal, foi mantida, só que com o limite de 10 dias
# em vez de 7.
indicador_5 <- function(df) {
  df %>%
    mutate(
      dias_desde_inicio = as.numeric(DT_COLETA - DT_PRISINT),
      n_sintomas         = rowSums(cbind(FEBRE == "1", TOSSE == "1",
                                          DOR_GARGAN == "1", OUT_SINT == "1"),
                                    na.rm = TRUE),
      tem_respiratorio   = (TOSSE == "1" | DOR_GARGAN == "1"),
      atende_definicao   = n_sintomas >= 2 & tem_respiratorio &
                            !is.na(dias_desde_inicio) & dias_desde_inicio <= 10
    ) %>%
    group_by(COD_UNID) %>%
    summarise(
      total_registros   = n(),
      atende_definicao  = sum(atende_definicao, na.rm = TRUE),
      indicador_5_pct   = round(100 * atende_definicao / total_registros, 1),
      classificacao     = classificar_desempenho(indicador_5_pct),
      .groups = "drop"
    )
}

# Indicador 6 - Média do % de registros com RAÇA/COR, ESCOLARIDADE e USO
# DE ANTIVIRAL preenchidos
# [Fórmula oficial - Caderno p.42] Percentual de preenchimento de cada uma
# das 3 variáveis, depois a média simples dos 3 percentuais.
# "Preenchido" = valor diferente de vazio/NA e diferente de "9-Ignorado"
# (mesmo critério usado no Indicador 14, oficial na NT9/Anexo 1).
indicador_6 <- function(df) {
  df %>%
    group_by(COD_UNID) %>%
    summarise(
      total_registros  = n(),
      pct_raca         = round(100 * sum(preenchido(RACA))      / total_registros, 1),
      pct_escolaridade = round(100 * sum(preenchido(ESCOLARID)) / total_registros, 1),
      pct_antiviral    = round(100 * sum(preenchido(ANTIVIRAL)) / total_registros, 1),
      indicador_6_media = round((pct_raca + pct_escolaridade + pct_antiviral) / 3, 1),
      classificacao     = classificar_desempenho(indicador_6_media),
      .groups = "drop"
    )
}

# Indicador 7 - % de amostras de SG enviadas que foram processadas por RT-PCR
# [Fórmula oficial - Caderno p.48] "Processada" = PCR_RESUL em
# {1-Detectável, 2-Não Detectável, 3-Inconclusivo, 5-Aguardando resultado}.
# NÃO processada = {4-Não realizado, 9-Ignorado, vazio}.
# [Não verificado] O Caderno inclui "5-Aguardando resultado" como
# "processada", o que é um pouco contraintuitivo (ainda não tem resultado),
# mas é a definição literal do documento - mantive assim.
# O Caderno também alerta: valores < 95% já indicam desperdício de amostra,
# mesmo estando acima da meta genérica de 80% - incluí essa checagem à parte.
indicador_7 <- function(df) {
  df %>%
    filter(!is.na(DT_COLETA)) %>%
    group_by(COD_UNID) %>%
    summarise(
      amostras_enviadas = n(),
      processadas_pcr   = sum(PCR_RESUL %in% c("1", "2", "3", "5"), na.rm = TRUE),
      indicador_7_pct   = round(100 * processadas_pcr / amostras_enviadas, 1),
      classificacao     = classificar_desempenho(indicador_7_pct),
      alerta_desperdicio_amostra = indicador_7_pct < 95,
      .groups = "drop"
    )
}

# Indicador 8 - % de amostras com resultado de RT-PCR em período <= 10 dias
# [Fórmula oficial - Caderno p.51] (DT resultado - DT coleta) <= 10 dias,
# sobre o total de amostras processadas (aqui: com resultado definitivo
# 1/2/3, já que só essas têm PCR_DATA preenchida).
indicador_8 <- function(df) {
  df %>%
    filter(PCR_RESUL %in% c("1", "2", "3"), !is.na(DT_COLETA), !is.na(PCR_DATA)) %>%
    mutate(dias_resultado = as.numeric(PCR_DATA - DT_COLETA)) %>%
    group_by(COD_UNID) %>%
    summarise(
      total_processadas = n(),
      ate_10_dias        = sum(dias_resultado <= 10, na.rm = TRUE),
      indicador_8_pct    = round(100 * ate_10_dias / total_processadas, 1),
      classificacao      = classificar_desempenho(indicador_8_pct),
      .groups = "drop"
    )
}

# Indicador 9 - % de casos encerrados até 60 dias
# [Fórmula oficial - Caderno p.57] (DT_ENCERRA - "data de notificação") <=
# 60 dias, sobre o total de casos registrados no período.
# [Inferência] "Data de notificação" não é literalmente nenhum nome de
# campo do dicionário; usei DT_PREENC (data de preenchimento da ficha),
# por ser a que mais se aproxima do conceito de "notificação do caso".
indicador_9 <- function(df) {
  df %>%
    filter(!is.na(DT_PREENC)) %>%
    mutate(
      dias_encerramento = as.numeric(DT_ENCERRA - DT_PREENC),
      encerrado_60d      = !is.na(DT_ENCERRA) & dias_encerramento <= 60
    ) %>%
    group_by(COD_UNID) %>%
    summarise(
      total_registros  = n(),
      encerrados_60d   = sum(encerrado_60d, na.rm = TRUE),
      indicador_9_pct  = round(100 * encerrados_60d / total_registros, 1),
      classificacao    = classificar_desempenho(indicador_9_pct),
      .groups = "drop"
    )
}

# ..........................................................................................
#         ---- 4. INDICADORES DE RESULTADO ----
# ..........................................................................................

# Indicador 10 - Proporção de casos de SG sobre consultas gerais no período
# [Conceito - Caderno p.64] Proporção de atendimentos por SG sobre o total
# de consultas da unidade; o Caderno não traz fórmula nem classificação
# (é indicador de resultado, "termômetro" da sazonalidade). Calculado da
# Ficha de Agregado Semanal: SG_TOTAL / TC_TOTAL no período, x 100, e por
# SE no gráfico semanal. Sem meta, sem classificação de desempenho.
indicador_10 <- function(agregado, semanas) {
  agregado %>%
    filter(SE_ATEND %in% semanas) %>%
    group_by(COD_UNID) %>%
    summarise(
      atendimentos_sg  = sum(SG_TOTAL, na.rm = TRUE),
      consultas_gerais = sum(TC_TOTAL, na.rm = TRUE),
      indicador_10_pct = round(100 * atendimentos_sg / consultas_gerais, 1),
      .groups = "drop"
    )
}

# Indicador 11 - Proporção de positividade de vírus testados no período
# [Inferência] O Caderno não traz fórmula explícita (só conceito), então
# mantive minha reconstrução: "testado" = resultado de PCR ou IF diferente
# de "não realizado"/"ignorado"/vazio; "positivo" = PCR ou IF = Positivo/
# Detectável.
indicador_11 <- function(df) {
  df %>%
    filter(PCR_RESUL %in% c("1", "2", "3") | IFI_RESUL %in% c("1", "2", "3")) %>%
    mutate(positivo = (PCR_RESUL == "1") | (IFI_RESUL == "1")) %>%
    group_by(COD_UNID) %>%
    summarise(
      total_testados    = n(),
      positivos         = sum(positivo, na.rm = TRUE),
      indicador_11_pct  = round(100 * positivos / total_testados, 1),
      classificacao     = classificar_desempenho(indicador_11_pct),
      .groups = "drop"
    )
}

# Indicadores 12 e 13 - Distribuição da circulação viral por SE dos
# sintomas e por faixa etária
# [Inferência] Sem fórmula explícita no Caderno. Uso o campo CLASSI_FIN
# (classificação final do caso, já processada/encerrada pela própria
# unidade) como classificação viral principal, para não duplicar a lógica
# de prioridade IF x PCR que o SIVEP-Gripe já aplica no encerramento do
# caso (ver Instrutivo, campo 59). Isso significa que os Indicadores
# 12/13 só refletem casos já ENCERRADOS (CLASSI_FIN preenchido).
# As faixas etárias abaixo são escolha própria - ajustar se já existir um
# padrão nos outros painéis da 15ª RS.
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

# Ordem por IDADE (não alfabética) das faixas etárias acima - usada em
# todos os gráficos por faixa etária do script (Indicador 13 e a versão
# de vírus específicos da Seção 8b).
niveis_faixa_etaria <- c("Menor de 1 ano", "1 a 4 anos", "5 a 19 anos",
                          "20 a 39 anos", "40 a 59 anos", "60 anos ou mais")

indicadores_12_13 <- function(df) {
  base <- df %>%
    filter(!is.na(CLASSI_FIN)) %>%
    mutate(
      categoria_viral = case_when(
        CLASSI_FIN == "1" & FIN_FLU == "1" ~ "Influenza A",
        CLASSI_FIN == "1" & FIN_FLU == "2" ~ "Influenza B",
        CLASSI_FIN == "1"                  ~ "Influenza (tipo não especificado)",
        CLASSI_FIN == "2"                  ~ "Outro vírus respiratório",
        CLASSI_FIN == "3"                  ~ "Outro agente etiológico",
        CLASSI_FIN == "5"                  ~ "COVID-19",
        CLASSI_FIN == "4"                  ~ "SG não especificado",
        TRUE                                ~ NA_character_
      ),
      faixa_etaria = classificar_faixa_etaria(IDADE, TP_IDADE)
    )

  list(
    indicador_12_por_SE    = base %>% count(COD_UNID, SE_PRISINT, categoria_viral, name = "n_casos"),
    indicador_13_por_faixa = base %>% count(COD_UNID, faixa_etaria, categoria_viral, name = "n_casos")
  )
}

# ..........................................................................................
#         ---- 5. INDICADOR ESTADUAL (NT9, Anexo 1 - Indicador 14) ----
# ..........................................................................................

# Indicador 14 - % de registros com "contato direto com aves, suínos ou
# outro animal" preenchido (campo 31 / PAC_AVESU).
# [Fórmula oficial - Anexo 1 da NT9] Preenchido = valor em {1, 2, 3},
# excluindo 9-Ignorado e vazio.
indicador_14 <- function(df) {
  df %>%
    group_by(COD_UNID) %>%
    summarise(
      total_registros = n(),
      preenchidos     = sum(PAC_AVESU %in% c("1", "2", "3"), na.rm = TRUE),
      indicador_14_pct = round(100 * preenchidos / total_registros, 1),
      classificacao    = classificar_desempenho(indicador_14_pct),
      .groups = "drop"
    )
}

# ..........................................................................................
#         ---- 6. EXECUÇÃO E EXPORTAÇÃO ----
# ..........................................................................................

resultados <- list(
  indicador_1  = if (!is.null(agregado_raw)) indicador_1(agregado_raw, semanas_periodo),
  indicador_2  = indicador_2(sg, semanas_periodo),
  indicador_3  = indicador_3(sg, semanas_periodo),
  indicador_4  = indicador_4(sg, semanas_periodo),
  indicador_5  = indicador_5(sg),
  indicador_6  = indicador_6(sg),
  indicador_7  = indicador_7(sg),
  indicador_8  = indicador_8(sg),
  indicador_9  = indicador_9(sg),
  indicador_10 = if (!is.null(agregado_raw)) indicador_10(agregado_raw, semanas_periodo),
  indicador_11 = indicador_11(sg),
  indicadores_12_13 = indicadores_12_13(sg),
  indicador_14 = indicador_14(sg)
)

dir.create("./dados", recursive = TRUE, showWarnings = FALSE)

if (!is.null(resultados$indicador_1)) {
  readr::write_csv2(resultados$indicador_1,  "./dados/indicador_01.csv")
  readr::write_csv2(resultados$indicador_10, "./dados/indicador_10.csv")
}
readr::write_csv2(resultados$indicador_2,  "./dados/indicador_02.csv")
readr::write_csv2(resultados$indicador_3,  "./dados/indicador_03.csv")
readr::write_csv2(resultados$indicador_4,  "./dados/indicador_04.csv")
readr::write_csv2(resultados$indicador_5,  "./dados/indicador_05.csv")
readr::write_csv2(resultados$indicador_6,  "./dados/indicador_06.csv")
readr::write_csv2(resultados$indicador_7,  "./dados/indicador_07.csv")
readr::write_csv2(resultados$indicador_8,  "./dados/indicador_08.csv")
readr::write_csv2(resultados$indicador_9,  "./dados/indicador_09.csv")
readr::write_csv2(resultados$indicador_11, "./dados/indicador_11.csv")
readr::write_csv2(resultados$indicadores_12_13$indicador_12_por_SE,    "./dados/indicador_12.csv")
readr::write_csv2(resultados$indicadores_12_13$indicador_13_por_faixa, "./dados/indicador_13.csv")
readr::write_csv2(resultados$indicador_14, "./dados/indicador_14.csv")

# Datas mostradas no topo das páginas (_atualizacao.qmd)
readr::write_csv2(data.frame(
  painel_atualizado_em = Sys.Date(),
  ficha_exportada_em   = data_exportacao,
  agregado_exportado_em = if (!is.null(agregado_raw)) attr(agregado_raw, "exportado_em") else as.Date(NA),
  periodo_inicio       = periodo_inicio,
  periodo_fim          = periodo_fim,
  se_fim               = MMWRweek::MMWRweek(periodo_fim)$MMWRweek,
  ano                  = ano_base
), "./dados/atualizacao.csv")

message("Indicadores calculados e exportados em ./dados/")
if (is.null(agregado_raw)) message("ATENÇÃO: Indicadores 1 e 10 NÃO foram calculados - falta ", basename(arquivo_agregado),
                                   " (jogue o DBF da Ficha de Agregado Semanal em ~/SG_entrada).")
message("ATENÇÃO: Indicador 5 usa a definição de caso NOVA da NT9 (10 dias), diferente da fórmula literal (desatualizada) do Caderno de Análise (7 dias) - ver comentário no código.")

# ..........................................................................................
#         ---- 7. VERSÕES SEMANAIS DOS INDICADORES + GRÁFICOS ----
# ..........................................................................................
#
# [Inferência] A NT9 e o Caderno de Análise calculam os indicadores para o
# PERÍODO TODO (ex.: um semestre), não semana a semana. As versões
# semanais abaixo são uma extensão minha: aplico a mesma fórmula de cada
# indicador, mas separando por semana epidemiológica, para dar uma linha
# do tempo. Onde a fórmula original usa "%", o percentual semanal aqui
# pode ficar instável se o nº de registros por semana for pequeno (ex.:
# 1 amostra na semana = indicador semanal só pode dar 0% ou 100%) -
# olhar com cautela, principalmente semana a semana numa unidade só.
#
# Escolha de semana de agrupamento por indicador:
#   - Indicadores 2/3/4 (base: amostras coletadas) e 5/6/7/8/14: SE_COLETA
#     (semana em que a amostra foi coletada).
#   - Indicador 9 (encerramento): semana de DT_PREENC, derivada aqui via
#     MMWRweek, pois a ficha não tem um campo SE_PREENC pronto.
#   - Indicadores 11/12 (perfil viral): SE_PRISINT (semana de início dos
#     sintomas), padrão epidemiológico mais comum para curva de vírus.
#
#   - Indicador 10 (agregado semanal): SE_ATEND (semana de atendimento).
#   - Indicador 1: sem gráfico semanal - em cada semana a unidade enviou
#     ou não o agregado (o próprio indicador já é a contagem disso).

# Deriva SE (formato "AAAASS") a partir de uma coluna de datas.
# Usa parse_data_dbf() (definida na Seção 1) para aceitar tanto Date já
# convertido quanto texto ainda não convertido, sem travar em erro de
# formato.
data_para_se <- function(datas) {
  datas <- parse_data_dbf(datas)
  se <- MMWRweek::MMWRweek(datas)
  ifelse(is.na(datas), NA_character_,
         paste0(sprintf("%02d", se$MMWRweek), se$MMWRyear))
}

# [Todas as funções abaixo aplicam ordenar_se() antes do arrange(), para
# o eixo do gráfico seguir a ordem cronológica real, não a ordem
# alfabética do texto "SSAAAA" - ver comentário em ordenar_se() (Seção 1).]

# --- Base semanal de amostras (usada nos gráficos dos Indicadores 2/3/4) ---
serie_semanal_amostras <- function(df, semanas) {
  contagem <- df %>%
    filter(!is.na(DT_COLETA)) %>%
    count(COD_UNID, SE_COLETA, name = "amostras_semana")

  tidyr::expand_grid(COD_UNID = unique(df$COD_UNID), SE_COLETA = semanas) %>%
    left_join(contagem, by = c("COD_UNID", "SE_COLETA")) %>%
    mutate(amostras_semana = tidyr::replace_na(amostras_semana, 0),
           SE_COLETA = ordenar_se(SE_COLETA)) %>%
    arrange(SE_COLETA)
}

# --- Indicador 5 semanal ---
indicador_5_semanal <- function(df) {
  df %>%
    filter(!is.na(DT_COLETA)) %>%
    mutate(
      dias_desde_inicio = as.numeric(DT_COLETA - DT_PRISINT),
      n_sintomas = rowSums(cbind(FEBRE == "1", TOSSE == "1",
                                  DOR_GARGAN == "1", OUT_SINT == "1"), na.rm = TRUE),
      tem_respiratorio = (TOSSE == "1" | DOR_GARGAN == "1"),
      atende_definicao = n_sintomas >= 2 & tem_respiratorio &
                          !is.na(dias_desde_inicio) & dias_desde_inicio <= 10
    ) %>%
    group_by(COD_UNID, SE_COLETA) %>%
    summarise(
      total_registros  = n(),
      atende_definicao = sum(atende_definicao, na.rm = TRUE),
      indicador_5_pct  = round(100 * atende_definicao / total_registros, 1),
      .groups = "drop"
    ) %>%
    mutate(SE_COLETA = ordenar_se(SE_COLETA)) %>%
    arrange(SE_COLETA)
}

# --- Indicador 6 semanal ---
indicador_6_semanal <- function(df) {
  df %>%
    group_by(COD_UNID, SE_COLETA) %>%
    summarise(
      total_registros  = n(),
      pct_raca         = round(100 * sum(preenchido(RACA))      / total_registros, 1),
      pct_escolaridade = round(100 * sum(preenchido(ESCOLARID)) / total_registros, 1),
      pct_antiviral    = round(100 * sum(preenchido(ANTIVIRAL)) / total_registros, 1),
      indicador_6_media = round((pct_raca + pct_escolaridade + pct_antiviral) / 3, 1),
      .groups = "drop"
    ) %>%
    mutate(SE_COLETA = ordenar_se(SE_COLETA)) %>%
    arrange(SE_COLETA)
}

# --- Indicador 7 semanal ---
indicador_7_semanal <- function(df) {
  df %>%
    filter(!is.na(DT_COLETA)) %>%
    group_by(COD_UNID, SE_COLETA) %>%
    summarise(
      amostras_enviadas = n(),
      processadas_pcr   = sum(PCR_RESUL %in% c("1", "2", "3", "5"), na.rm = TRUE),
      indicador_7_pct   = round(100 * processadas_pcr / amostras_enviadas, 1),
      .groups = "drop"
    ) %>%
    mutate(SE_COLETA = ordenar_se(SE_COLETA)) %>%
    arrange(SE_COLETA)
}

# --- Indicador 8 semanal ---
indicador_8_semanal <- function(df) {
  df %>%
    filter(PCR_RESUL %in% c("1", "2", "3"), !is.na(DT_COLETA), !is.na(PCR_DATA)) %>%
    mutate(dias_resultado = as.numeric(PCR_DATA - DT_COLETA)) %>%
    group_by(COD_UNID, SE_COLETA) %>%
    summarise(
      total_processadas = n(),
      ate_10_dias        = sum(dias_resultado <= 10, na.rm = TRUE),
      indicador_8_pct    = round(100 * ate_10_dias / total_processadas, 1),
      .groups = "drop"
    ) %>%
    mutate(SE_COLETA = ordenar_se(SE_COLETA)) %>%
    arrange(SE_COLETA)
}

# --- Indicador 9 semanal (semana derivada de DT_PREENC) ---
# [Não verificado - AVISO IMPORTANTE] Olhando o gráfico que você mandou
# (indicador_09_semanal.png), as últimas semanas do período despencam de
# 100% para 0%. Isso muito provavelmente NÃO é um problema real de
# desempenho da unidade - é um artefato de CENSURA À DIREITA: um caso
# notificado a poucos dias do fim do período analisado (periodo_fim)
# ainda não teve os 60 dias completos para poder ser encerrado dentro do
# prazo, então conta como "não encerrado em 60 dias" mesmo que a unidade
# feche o caso normalmente depois. Ou seja, as ~8-9 últimas semanas do
# gráfico deste indicador tendem a cair artificialmente só porque ainda
# não deu tempo. Considerar cortar as últimas ~9 semanas antes do
# periodo_fim ao interpretar/publicar este gráfico especificamente, ou
# marcar essa janela como "dados ainda incompletos" no painel.
indicador_9_semanal <- function(df) {
  df %>%
    filter(!is.na(DT_PREENC)) %>%
    mutate(
      SE_PREENC          = data_para_se(DT_PREENC),
      dias_encerramento  = as.numeric(DT_ENCERRA - DT_PREENC),
      encerrado_60d      = !is.na(DT_ENCERRA) & dias_encerramento <= 60
    ) %>%
    group_by(COD_UNID, SE_PREENC) %>%
    summarise(
      total_registros  = n(),
      encerrados_60d   = sum(encerrado_60d, na.rm = TRUE),
      indicador_9_pct  = round(100 * encerrados_60d / total_registros, 1),
      .groups = "drop"
    ) %>%
    mutate(SE_PREENC = ordenar_se(SE_PREENC)) %>%
    arrange(SE_PREENC)
}

# --- Indicador 11 semanal (SE_PRISINT) ---
indicador_11_semanal <- function(df) {
  df %>%
    filter(PCR_RESUL %in% c("1", "2", "3") | IFI_RESUL %in% c("1", "2", "3")) %>%
    mutate(positivo = (PCR_RESUL == "1") | (IFI_RESUL == "1")) %>%
    group_by(COD_UNID, SE_PRISINT) %>%
    summarise(
      total_testados   = n(),
      positivos        = sum(positivo, na.rm = TRUE),
      indicador_11_pct = round(100 * positivos / total_testados, 1),
      .groups = "drop"
    ) %>%
    mutate(SE_PRISINT = ordenar_se(SE_PRISINT)) %>%
    arrange(SE_PRISINT)
}

# --- Indicador 14 semanal ---
indicador_14_semanal <- function(df) {
  df %>%
    group_by(COD_UNID, SE_COLETA) %>%
    summarise(
      total_registros  = n(),
      preenchidos      = sum(PAC_AVESU %in% c("1", "2", "3"), na.rm = TRUE),
      indicador_14_pct = round(100 * preenchidos / total_registros, 1),
      .groups = "drop"
    ) %>%
    mutate(SE_COLETA = ordenar_se(SE_COLETA)) %>%
    arrange(SE_COLETA)
}

# --- Calcula todas as séries semanais ---
series_semanais <- list(
  amostras     = serie_semanal_amostras(sg, semanas_periodo),
  indicador_5  = indicador_5_semanal(sg),
  indicador_6  = indicador_6_semanal(sg),
  indicador_7  = indicador_7_semanal(sg),
  indicador_8  = indicador_8_semanal(sg),
  indicador_9  = indicador_9_semanal(sg),
  indicador_11 = indicador_11_semanal(sg),
  indicador_14 = indicador_14_semanal(sg),
  indicador_10 = if (!is.null(agregado_raw)) agregado_raw %>%
                   filter(SE_ATEND %in% semanas_periodo) %>%
                   mutate(indicador_10_pct = round(100 * SG_TOTAL / TC_TOTAL, 1),
                          SE_ATEND = ordenar_se(SE_ATEND)) %>%
                   arrange(SE_ATEND),
  indicador_12 = resultados$indicadores_12_13$indicador_12_por_SE %>%
                   mutate(SE_PRISINT = ordenar_se(SE_PRISINT)) %>%
                   arrange(SE_PRISINT)
)

# --- Paleta e tema padrão, conforme convenções já usadas nos painéis da
#     15ª RS (barra em "#0057A3"; aqui uso a mesma cor como base para a
#     1ª unidade e um tom mais claro para a 2ª, já que agora são séries
#     por linha/tempo, não barras isoladas por município). Ajustar as
#     cores/paleta se você já tiver uma paleta oficial de outro painel.
cores_unidades <- c("#0057A3", "#7FB3E6")

tema_semanal <- theme_minimal(base_size = 12) +
  theme(
    axis.text.x = element_text(angle = 90, hjust = 1, vjust = 0.5, size = 7),
    plot.title = element_text(face = "bold")
  )

# --- Gráfico 1: amostras coletadas por semana (base dos Indicadores 2/3/4) ---
grafico_amostras_semanais <- ggplot(series_semanais$amostras,
                                     aes(x = SE_COLETA, y = amostras_semana, fill = COD_UNID)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  geom_hline(yintercept = 5, linetype = "dashed", color = "grey30") +
  geom_text(aes(label = amostras_semana), position = position_dodge(width = 0.8),
            vjust = -0.4, size = 2.5) +
  scale_fill_manual(values = cores_unidades, name = "Unidade Sentinela") +
  labs(
    title = "Amostras de SG coletadas por semana epidemiológica - 15ª RS",
    subtitle = "Linha tracejada = meta da NT9 (5 amostras/semana). Base dos Indicadores 2, 3 e 4.",
    x = "Semana epidemiológica (SE_COLETA)", y = "Nº de amostras"
  ) +
  tema_semanal

# --- Função genérica para gráfico de linha de um indicador em % por semana ---
grafico_pct_semanal <- function(dados, var_semana, var_pct, titulo, subtitulo = NULL, meta = 80) {
  ggplot(dados, aes(x = .data[[var_semana]], y = .data[[var_pct]],
                     group = COD_UNID, color = COD_UNID)) +
    geom_line(linewidth = 1) +
    geom_point(size = 2) +
    geom_hline(yintercept = meta, linetype = "dashed", color = "grey40") +
    scale_color_manual(values = cores_unidades, name = "Unidade Sentinela") +
    scale_y_continuous(limits = c(0, 100)) +
    labs(title = titulo, subtitle = subtitulo,
         x = "Semana epidemiológica", y = "%") +
    tema_semanal
}

grafico_indicador_5  <- grafico_pct_semanal(series_semanais$indicador_5, "SE_COLETA", "indicador_5_pct",
                          "Indicador 5 - % de registros que atendem à definição de caso de SG",
                          "Linha tracejada = meta OMS (80%). Definição nova (NT9).")

grafico_indicador_6  <- grafico_pct_semanal(series_semanais$indicador_6, "SE_COLETA", "indicador_6_media",
                          "Indicador 6 - Média do % de Raça/Cor, Escolaridade e Uso de Antiviral preenchidos")

grafico_indicador_7  <- grafico_pct_semanal(series_semanais$indicador_7, "SE_COLETA", "indicador_7_pct",
                          "Indicador 7 - % de amostras processadas por RT-PCR",
                          "Caderno recomenda olhar com atenção valores < 95%, não só < 80%.")

grafico_indicador_8  <- grafico_pct_semanal(series_semanais$indicador_8, "SE_COLETA", "indicador_8_pct",
                          "Indicador 8 - % de resultados de RT-PCR em até 10 dias da coleta")

grafico_indicador_9  <- grafico_pct_semanal(series_semanais$indicador_9, "SE_PREENC", "indicador_9_pct",
                          "Indicador 9 - % de casos encerrados em até 60 dias",
                          "Semana de referência = semana de preenchimento da ficha (DT_PREENC).")

grafico_indicador_11 <- grafico_pct_semanal(series_semanais$indicador_11, "SE_PRISINT", "indicador_11_pct",
                          "Indicador 11 - Proporção de positividade de vírus testados",
                          "Semana de referência = semana de início dos sintomas (SE_PRISINT).")

grafico_indicador_14 <- grafico_pct_semanal(series_semanais$indicador_14, "SE_COLETA", "indicador_14_pct",
                          "Indicador 14 - % de registros com contato com aves/suínos/outro animal preenchido")

# --- Indicador 10: % de atendimentos por SG entre as consultas gerais.
#     Sem meta (indicador de resultado), por isso não usa grafico_pct_semanal(),
#     que fixa o eixo em 0-100% e desenha a linha de 80%.
grafico_indicador_10 <- if (!is.null(series_semanais$indicador_10)) {
  ggplot(series_semanais$indicador_10,
         aes(x = SE_ATEND, y = indicador_10_pct, group = COD_UNID, color = COD_UNID)) +
    geom_line(linewidth = 1) +
    geom_point(size = 2) +
    scale_color_manual(values = cores_unidades, name = "Unidade Sentinela") +
    scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.1))) +
    labs(title = "Indicador 10 - % de atendimentos por SG entre as consultas gerais",
         subtitle = "Ficha de Agregado Semanal. Semana de referência = semana de atendimento (SE_ATEND).",
         x = "Semana epidemiológica", y = "%") +
    tema_semanal
}

# --- Indicador 12: circulação viral por semana de início dos sintomas
#     (gráfico de barras empilhadas por categoria viral, com % de cada
#     categoria dentro da coluna daquela semana) ---
# [Corrigido - dois bugs]
# 1) "series_semanais$indicador_12" tem uma linha POR UNIDADE SENTINELA
#    (2 unidades) - cada categoria virava 2 linhas dentro do mesmo
#    segmento colorido, cada uma com seu próprio rótulo de %,
#    sobrepostos. Resolvido somando as duas unidades antes de calcular
#    a %.
# 2) O `ifelse(sum(n_casos) > 0, ...)` usado antes tinha um bug: dentro
#    de um mutate() agrupado, `sum(n_casos)` é um valor único por grupo,
#    e o `ifelse()` do R base só devolve um resultado do tamanho da
#    CONDIÇÃO (não do tamanho do grupo) - ou seja, calculava certo só a
#    % da PRIMEIRA linha de cada semana e o dplyr espalhava esse mesmo
#    valor pra todas as outras categorias daquela semana. Confirmado com
#    os dados reais que você mandou para o Indicador 13 (mesmo padrão de
#    código). Corrigido calculando o total da semana como coluna
#    separada primeiro.
dados_indicador_12 <- series_semanais$indicador_12 %>%
  group_by(SE_PRISINT, categoria_viral) %>%
  summarise(n_casos = sum(n_casos), .groups = "drop") %>%
  group_by(SE_PRISINT) %>%
  mutate(
    total_semana = sum(n_casos),
    pct = ifelse(total_semana > 0, round(100 * n_casos / total_semana, 1), NA_real_)
  ) %>%
  ungroup()

# Checagem de sanidade: no máximo 1 linha por (semana, categoria) - o
# nº de categorias possíveis é 5 (COVID-19, Influenza A, Influenza B,
# Outro vírus respiratório, SG não especificado). Se aparecer mais que
# 5 linhas em alguma semana, ainda há duplicação de verdade no código
# (e não só um gráfico desatualizado no seu ambiente R).
max_linhas_indicador_12 <- dados_indicador_12 %>% count(SE_PRISINT) %>% pull(n) %>% max()
message("Indicador 12: ate ", max_linhas_indicador_12,
        " categorias por semana (deveria ser <= 5). Se for maior que 5, ",
        "ha duplicacao real no codigo - me avise com esse numero.")

grafico_indicador_12 <- ggplot(dados_indicador_12,
                                aes(x = SE_PRISINT, y = n_casos, fill = categoria_viral)) +
  geom_col() +
  geom_text(
    aes(label = ifelse(!is.na(pct) & pct >= 5, paste0(round(pct), "%"), "")),
    position = position_stack(vjust = 0.5), size = 2, color = "white"
  ) +
  labs(
    title = "Indicador 12 - Circulação viral por semana epidemiológica dos sintomas",
    x = "Semana epidemiológica (início dos sintomas)", y = "Nº de casos",
    fill = "Classificação final do caso"
  ) +
  tema_semanal +
  theme(legend.position = "bottom")

# --- Indicador 13: por faixa etária (não é série semanal - sem eixo de
#     tempo por definição do próprio indicador), com % de cada categoria
#     dentro da coluna daquela faixa etária, em ordem de IDADE (não
#     alfabética) ---
# [Corrigido - bug real de verdade] O `ifelse(sum(n_casos) > 0, ...)`
# usado antes tinha um bug clássico: `sum(n_casos)` vira um valor único
# por grupo (não um vetor do tamanho do grupo), e o `ifelse()` do R base
# só devolve um resultado do tamanho da CONDIÇÃO - ou seja, calculava a
# % certinha só da PRIMEIRA linha do grupo e o dplyr espalhava esse
# mesmo valor pra todas as outras linhas daquela semana/faixa etária.
# Foi confirmado com os dados reais que você mandou: grupo "Menor de 1
# ano" tinha 3 linhas com n_casos = 1, 4, 1 mas as 3 saíam com pct=16.7%
# (o valor certo só da linha de n_casos=1). A correção: calcular o total
# do grupo como uma COLUNA separada primeiro (isso o dplyr recicla
# corretamente para todas as linhas do grupo), e só depois dividir - o
# mesmo padrão que já estava certo nos gráficos da Seção 8.
dados_indicador_13 <- resultados$indicadores_12_13$indicador_13_por_faixa %>%
  mutate(faixa_etaria = factor(faixa_etaria, levels = niveis_faixa_etaria)) %>%
  group_by(faixa_etaria, categoria_viral) %>%
  summarise(n_casos = sum(n_casos), .groups = "drop") %>%
  group_by(faixa_etaria) %>%
  mutate(
    total_faixa = sum(n_casos),
    pct = ifelse(total_faixa > 0, round(100 * n_casos / total_faixa, 1), NA_real_)
  ) %>%
  ungroup()

# Mesma checagem de sanidade do Indicador 12: no máximo 5 linhas por
# faixa etária (uma por categoria). Se vier maior que 5, ainda há
# duplicação real no código.
max_linhas_indicador_13 <- dados_indicador_13 %>% count(faixa_etaria) %>% pull(n) %>% max()
message("Indicador 13: ate ", max_linhas_indicador_13,
        " categorias por faixa etaria (deveria ser <= 5). Se for maior que 5, ",
        "ha duplicacao real no codigo - me avise com esse numero.")

grafico_indicador_13 <- ggplot(dados_indicador_13,
                                aes(x = faixa_etaria, y = n_casos, fill = categoria_viral)) +
  geom_col(position = "stack") +
  geom_text(
    aes(label = ifelse(!is.na(pct) & pct >= 5, paste0(round(pct), "%"), "")),
    position = position_stack(vjust = 0.5), size = 2.5, color = "white"
  ) +
  labs(
    title = "Indicador 13 - Circulação viral por faixa etária",
    x = "Faixa etária", y = "Nº de casos", fill = "Classificação final do caso"
  ) +
  tema_semanal +
  theme(axis.text.x = element_text(angle = 0, size = 9), legend.position = "bottom")

# --- Salva todos os gráficos em PNG ---
dir.create("./img", recursive = TRUE, showWarnings = FALSE)

ggsave("./img/amostras_semanais.png",   grafico_amostras_semanais, width = 10, height = 5, dpi = 150)
ggsave("./img/indicador_05_semanal.png", grafico_indicador_5,      width = 10, height = 5, dpi = 150)
ggsave("./img/indicador_06_semanal.png", grafico_indicador_6,      width = 10, height = 5, dpi = 150)
ggsave("./img/indicador_07_semanal.png", grafico_indicador_7,      width = 10, height = 5, dpi = 150)
ggsave("./img/indicador_08_semanal.png", grafico_indicador_8,      width = 10, height = 5, dpi = 150)
ggsave("./img/indicador_09_semanal.png", grafico_indicador_9,      width = 10, height = 5, dpi = 150)
ggsave("./img/indicador_11_semanal.png", grafico_indicador_11,     width = 10, height = 5, dpi = 150)
ggsave("./img/indicador_12_semanal.png", grafico_indicador_12,     width = 10, height = 5, dpi = 150)
ggsave("./img/indicador_13_faixa.png",   grafico_indicador_13,     width = 10, height = 6, dpi = 150)
ggsave("./img/indicador_14_semanal.png", grafico_indicador_14,     width = 10, height = 5, dpi = 150)
if (!is.null(grafico_indicador_10)) {
  ggsave("./img/indicador_10_semanal.png", grafico_indicador_10, width = 10, height = 5, dpi = 150)
}

message("Gráficos salvos em ./img/ (9 gráficos semanais + 1 por faixa etária).")
message("Indicadores 1, 2, 3 e 4 sem gráfico semanal de %: são medidas de período (não semanais por definição) - o gráfico 'amostras_semanais.png' mostra a série bruta que alimenta 2/3/4.")

# ..........................................................................................
#   7b. EXPORTA SÉRIES SEMANAIS COMO CSV PARA O PAINEL INTERATIVO (OJS)
# ..........................................................................................
# Usa write_csv (separador vírgula, decimal ponto) em vez de write_csv2
# (separador ponto-e-vírgula) para facilitar a leitura no JavaScript.
# Converte colunas de fator (SE ordenado por ordenar_se) para caractere.
csv_serie_ojs <- function(df, caminho) {
  df |>
    dplyr::mutate(dplyr::across(where(is.factor), as.character)) |>
    readr::write_csv(caminho)
}

csv_serie_ojs(series_semanais$amostras,     "./dados/serie_amostras.csv")
csv_serie_ojs(series_semanais$indicador_5,  "./dados/serie_ind05.csv")
csv_serie_ojs(series_semanais$indicador_6,  "./dados/serie_ind06.csv")
csv_serie_ojs(series_semanais$indicador_7,  "./dados/serie_ind07.csv")
csv_serie_ojs(series_semanais$indicador_8,  "./dados/serie_ind08.csv")
csv_serie_ojs(series_semanais$indicador_9,  "./dados/serie_ind09.csv")
csv_serie_ojs(series_semanais$indicador_11, "./dados/serie_ind11.csv")
csv_serie_ojs(series_semanais$indicador_14, "./dados/serie_ind14.csv")
if (!is.null(series_semanais$indicador_10)) {
  csv_serie_ojs(series_semanais$indicador_10, "./dados/serie_ind10.csv")
}
message("Series semanais exportadas para dados/ (separador virgula, para OJS).")

# ..........................................................................................
#         ---- 8. CIRCULAÇÃO VIRAL - SOMENTE VÍRUS EFETIVAMENTE ENCONTRADOS ----
# ..........................................................................................
#
# [Inferência] Pedido seu: um gráfico de circulação viral SEM "SG não
# especificado" (que domina o Indicador 12 original e esconde a
# variação dos vírus de verdade). Fui além do que o Indicador 12 faz:
# em vez de usar só CLASSI_FIN (que agrupa tudo que não é Influenza/
# COVID-19 num balaio único "Outro vírus respiratório"), abro esse
# balaio nos vírus específicos já registrados na ficha (VSR,
# Parainfluenza 1-4, Adenovírus, Metapneumovírus, Bocavírus, Rinovírus),
# usando os campos PCR_* e IFI_* diretamente - a mesma técnica de
# "flag por vírus" que vi no Script_1_LimpezaClassificacao.R do
# Ministério (só que adaptada aos campos da Ficha SG, que são
# diferentes dos da ficha SRAG).
#
# Regras aplicadas:
#   - Prioriza RT-PCR sobre Imunofluorescência (IF) quando os dois
#     foram feitos, conforme orientação do Instrutivo (campo 59: "se
#     houver resultados divergentes entre IF e RT-PCR, priorizar o
#     RT-PCR"). SARS-CoV-2, Metapneumovírus, Bocavírus e Rinovírus só
#     têm campo de PCR na ficha (a IF não testa esses 4).
#   - Um caso pode entrar em MAIS de uma linha/vírus se for uma
#     codetecção (positivo para dois vírus ao mesmo tempo) - por isso a
#     soma das barras/linhas pode passar do nº de casos.
#   - EXCLUÍDOS por não serem "vírus encontrados": "SG não especificado"
#     (CLASSI_FIN=4, sem identificação) e "Outro agente etiológico"
#     (CLASSI_FIN=3 - não é necessariamente viral, ex. poderia ser
#     bactéria).
#
# [Não verificado] O dicionário de dados lista o campo de Parainfluenza 4
# da Imunofluorescência como "IF_PARA4" (sem o segundo "I", diferente
# do padrão "IFI_..." dos outros vírus na IF) - pode ser erro de
# digitação do próprio dicionário oficial. O código já tenta os dois
# nomes ("IF_PARA4" e "IFI_PARA4") via campo_seguro() - se nenhum
# existir, essa detecção específica fica sempre como "não encontrado"
# (sem travar o script), e um aviso aparece no console avisando disso.

# Acesso seguro a colunas do DBF: campos com nome longo no dicionário
# de dados (>10 caracteres, ex. "POS_IFI_FLU") podem ter sido truncados
# de forma diferente no arquivo .dbf de verdade - o formato DBF clássico
# limita nomes de campo a 10 caracteres, e a documentação oficial nem
# sempre reflete isso. Esta função evita que o script inteiro trave por
# causa disso: se a coluna não existir com o nome esperado, avisa uma
# vez e trata como "sem informação" (NA) em vez de dar erro.
campo_seguro <- function(df, nomes) {
  for (nome in nomes) {
    if (nome %in% names(df)) return(df[[nome]])
  }
  warning("Nenhuma das colunas [", paste(nomes, collapse = ", "), "] foi ",
          "encontrada no .dbf (pode ter sido truncada pelo formato DBF - ",
          "limite classico de 10 caracteres). Tratando como NA - confira ",
          "com names(sg_raw) qual e o nome real da coluna.", call. = FALSE)
  rep(NA_character_, nrow(df))
}

# --- Marca, por caso, quais vírus específicos deram positivo ---
virus_positivos_longo <- function(df) {
  flag_virus <- function(pcr_var, ifi_var = NULL) {
    if (is.null(ifi_var)) return(!is.na(pcr_var) & pcr_var == "1")
    (!is.na(pcr_var) & pcr_var == "1") |
      (is.na(pcr_var) & !is.na(ifi_var) & ifi_var == "1")
  }

  # [Corrigido] "POS_IFI_FLU" tem 11 caracteres - acima do limite
  # clássico de nome de campo do DBF (10). Deu erro "objeto não
  # encontrado" porque o nome real da coluna no seu .dbf provavelmente
  # está truncado de outra forma. Uso campo_seguro() para não travar o
  # script. No export do Sivep-Gripe o nome real é "POSIFI_FLU".
  pos_ifi_flu <- campo_seguro(df, c("POSIFI_FLU", "POS_IFI_FLU"))
  if_para4    <- campo_seguro(df, c("IF_PARA4", "IFI_PARA4"))

  df %>%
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
      `Outro vírus respiratório` = flag_virus(PCR_OUTRO, IFI_OUTRO),
      faixa_etaria               = classificar_faixa_etaria(IDADE, TP_IDADE)
    ) %>%
    select(
      COD_UNID, SE_PRISINT, faixa_etaria,
      `Influenza A`, `Influenza B`, `Influenza (não subtipado)`, `SARS-CoV-2`,
      `VSR`, `Parainfluenza 1`, `Parainfluenza 2`, `Parainfluenza 3`, `Parainfluenza 4`,
      `Adenovírus`, `Metapneumovírus`, `Bocavírus`, `Rinovírus`,
      `Outro vírus respiratório`
    ) %>%
    tidyr::pivot_longer(
      cols = -c(COD_UNID, SE_PRISINT, faixa_etaria),
      names_to = "virus", values_to = "positivo"
    ) %>%
    filter(positivo) %>%
    count(COD_UNID, SE_PRISINT, faixa_etaria, virus, name = "n_casos")
}

virus_base       <- virus_positivos_longo(sg)
virus_encontrados <- unique(virus_base$virus)

# ..........................................................................................
#   8a. POR SEMANA - colunas empilhadas com o % de cada vírus na semana
#       (equivalente ao Indicador 12, só com vírus específicos)
# ..........................................................................................

virus_bruto_semana <- virus_base %>%
  filter(!is.na(SE_PRISINT)) %>%
  group_by(SE_PRISINT, virus) %>%
  summarise(n_casos = sum(n_casos), .groups = "drop")

# Preenche com 0 as combinações semana x vírus sem detecção, para o
# cálculo de % de cada semana ficar correto mesmo quando um vírus não
# apareceu naquela semana.
semanas_sintomas <- sort(unique(sg$SE_PRISINT[!is.na(sg$SE_PRISINT)]))

virus_semanal_15rs <- tidyr::expand_grid(SE_PRISINT = semanas_sintomas, virus = virus_encontrados) %>%
  left_join(virus_bruto_semana, by = c("SE_PRISINT", "virus")) %>%
  mutate(
    n_casos    = tidyr::replace_na(n_casos, 0),
    SE_PRISINT = ordenar_se(SE_PRISINT)
  ) %>%
  arrange(SE_PRISINT)

readr::write_csv2(virus_semanal_15rs, "./dados/circulacao_viral_especifica.csv")

# % de cada vírus DENTRO de cada semana (a coluna soma 100%). Semanas
# sem nenhuma detecção ficam sem barra (0/0 não tem proporção definida).
virus_semanal_pct <- virus_semanal_15rs %>%
  group_by(SE_PRISINT) %>%
  mutate(
    total_semana = sum(n_casos),
    pct = ifelse(total_semana > 0, round(100 * n_casos / total_semana, 1), NA_real_)
  ) %>%
  ungroup()

grafico_virus_especificos <- ggplot(virus_semanal_pct, aes(x = SE_PRISINT, y = pct, fill = virus)) +
  geom_col(position = "stack", width = 0.85) +
  geom_text(
    aes(label = ifelse(!is.na(pct) & pct >= 5, paste0(round(pct), "%"), "")),
    position = position_stack(vjust = 0.5), size = 2.2, color = "white"
  ) +
  labs(
    title = "Circulação viral por semana epidemiológica - % de cada vírus identificado",
    subtitle = "15ª RS (2 unidades sentinelas somadas). Cada coluna soma 100%. Exclui SG não especificado e outro agente etiológico não-viral.",
    x = "Semana epidemiológica (início dos sintomas)",
    y = "% das detecções na semana",
    fill = "Vírus"
  ) +
  tema_semanal +
  theme(legend.position = "right")

ggsave("./img/circulacao_viral_especifica.png", grafico_virus_especificos,
       width = 12, height = 6, dpi = 150)

message("Gráfico de vírus específicos por semana (% empilhado) salvo em ./img/circulacao_viral_especifica.png")
message("Vírus efetivamente encontrados no período: ", paste(virus_encontrados, collapse = ", "))

# ..........................................................................................
#   8b. POR FAIXA ETÁRIA - colunas empilhadas com o % de cada vírus
#       (equivalente ao Indicador 13, só com vírus específicos, sem
#       "SG não especificado")
# ..........................................................................................
#
# Usa a mesma ordem por idade (niveis_faixa_etaria) definida mais acima,
# já aplicada também no gráfico original do Indicador 13.
virus_faixa_15rs <- virus_base %>%
  filter(!is.na(faixa_etaria)) %>%
  group_by(faixa_etaria, virus) %>%
  summarise(n_casos = sum(n_casos), .groups = "drop") %>%
  mutate(faixa_etaria = factor(faixa_etaria, levels = niveis_faixa_etaria))

readr::write_csv2(virus_faixa_15rs, "./dados/circulacao_viral_especifica_faixa.csv")

virus_faixa_pct <- virus_faixa_15rs %>%
  group_by(faixa_etaria) %>%
  mutate(
    total_faixa = sum(n_casos),
    pct = ifelse(total_faixa > 0, round(100 * n_casos / total_faixa, 1), NA_real_)
  ) %>%
  ungroup()

grafico_virus_faixa_etaria <- ggplot(virus_faixa_pct, aes(x = faixa_etaria, y = pct, fill = virus)) +
  geom_col(position = "stack", width = 0.7) +
  geom_text(
    aes(label = ifelse(!is.na(pct) & pct >= 5, paste0(round(pct), "%"), "")),
    position = position_stack(vjust = 0.5), size = 2.5, color = "white"
  ) +
  labs(
    title = "Circulação viral por faixa etária - % de cada vírus identificado",
    subtitle = "15ª RS (2 unidades sentinelas somadas). Cada coluna soma 100%. Exclui SG não especificado e outro agente etiológico não-viral.",
    x = "Faixa etária", y = "% das detecções na faixa etária", fill = "Vírus"
  ) +
  tema_semanal +
  theme(axis.text.x = element_text(angle = 0, size = 9), legend.position = "right")

ggsave("./img/circulacao_viral_especifica_faixa.png", grafico_virus_faixa_etaria,
       width = 10, height = 6, dpi = 150)

message("Gráfico de vírus específicos por faixa etária (% empilhado) salvo em ./img/circulacao_viral_especifica_faixa.png")

# --- Dados por unidade sentinela para o painel interativo (OJS) ---
# virus_base tem COD_UNID, SE_PRISINT (character), faixa_etaria, virus, n_casos
virus_base |>
  dplyr::filter(!is.na(SE_PRISINT)) |>
  dplyr::group_by(COD_UNID, SE_PRISINT, virus) |>
  dplyr::summarise(n_casos = sum(n_casos), .groups = "drop") |>
  readr::write_csv("./dados/virus_semanal_unidade.csv")

virus_base |>
  dplyr::filter(!is.na(faixa_etaria)) |>
  dplyr::group_by(COD_UNID, faixa_etaria, virus) |>
  dplyr::summarise(n_casos = sum(n_casos), .groups = "drop") |>
  readr::write_csv("./dados/virus_faixa_unidade.csv")

message("Dados virais por unidade exportados para dados/ (virus_semanal_unidade.csv, virus_faixa_unidade.csv).")

# ..........................................................................................
#   9. GRÁFICOS DE VELOCÍMETRO (GAUGE) - ESTILO DO CADERNO DE ANÁLISE
#      Blocos "Indicadores de Processo" (2, 3, 4) e "Indicadores de
#      Qualidade" (5 a 9)
# ..........................................................................................
#
# [Inferência] O Caderno de Análise ilustra a classificação de cada
# indicador com um gráfico de velocímetro (faixas vermelho/amarelo/
# verde, agulha no meio). Reproduzi esse estilo aqui, mas com uma
# diferença importante: no Caderno, a agulha é só ILUSTRATIVA (a mesma
# posição genérica 0/10/50/95 se repete em todos os indicadores, para
# explicar o que cada faixa significa). Aqui, a agulha aponta para o
# VALOR REAL calculado de cada unidade sentinela - é um gauge
# operacional, não só um pictograma explicativo.
#
# [Não verificado] Não encontrei no Caderno uma versão do velocímetro
# calibrada especificamente para o Indicador 3 (que não é percentual -
# é uma média de amostras, sem teto natural). Construí uma versão
# própria: mapeio a média real para uma escala 0-100 usando um teto
# visual de 25 amostras/semana (um pouco acima do limite de "acima do
# recomendado" da NT 13/2023), e uso 3 faixas de cor consistentes com a
# classificação do próprio Caderno (vermelho = Silencioso/Abaixo do
# recomendado, verde = Dentro do recomendado, azul = Acima do
# recomendado - azul porque "acima" é excesso, não uma falha, então não
# faz sentido pintar de vermelho).

library(patchwork)  # install.packages("patchwork") - para combinar os gauges lado a lado

# Gera as coordenadas de uma "fatia" do velocímetro entre os ângulos
# correspondentes aos valores a e b (escala 0-100), como um anel entre
# raio r1 e r2. É a técnica trigonométrica padrão para gauge chart em
# ggplot2 (coord_fixed + polígonos, sem precisar de pacote extra).
gauge_poligono <- function(a, b, r1 = 0.5, r2 = 1.0, n = 100) {
  th_ini <- pi * (1 - a / 100)
  th_fim <- pi * (1 - b / 100)
  th <- seq(th_ini, th_fim, length.out = n)
  data.frame(
    x = c(r1 * cos(th), rev(r2 * cos(th))),
    y = c(r1 * sin(th), rev(r2 * sin(th)))
  )
}

# Um único velocímetro. `valor_pct` já deve estar na escala 0-100 (para
# indicadores que não são %, normalize antes de chamar esta função - ver
# grafico_gauge_indicador3() mais abaixo). `breaks_pct` e `cores`
# definem as faixas de fundo (mesmo comprimento: length(cores) ==
# length(breaks_pct) - 1).
grafico_gauge <- function(valor_pct, rotulo_unidade, rotulo_valor,
                           breaks_pct = c(0, 20, 80, 100),
                           cores = c("#c62828", "#f9a825", "#2e7d32")) {
  valor_pct <- max(0, min(100, valor_pct))

  n_faixas <- length(cores)
  faixas <- do.call(rbind, lapply(seq_len(n_faixas), function(i) {
    p <- gauge_poligono(breaks_pct[i], breaks_pct[i + 1])
    p$faixa <- i
    p
  }))

  agulha <- gauge_poligono(valor_pct - 1, valor_pct + 1, r1 = 0, r2 = 0.9)

  ggplot() +
    geom_polygon(data = faixas, aes(x, y, group = faixa, fill = factor(faixa))) +
    scale_fill_manual(values = setNames(cores, seq_len(n_faixas)), guide = "none") +
    geom_polygon(data = agulha, aes(x, y), fill = "grey20") +
    annotate("text", x = 0, y = -0.15, label = rotulo_valor, size = 6, fontface = "bold") +
    annotate("text", x = 0, y = -0.45, label = rotulo_unidade, size = 3.2) +
    coord_fixed(xlim = c(-1.05, 1.05), ylim = c(-0.5, 1.05)) +
    theme_void()
}

# Combina um gauge por unidade sentinela num único PNG por indicador.
# `coluna_valor` é a coluna que POSICIONA A AGULHA (sempre precisa
# estar na escala 0-100). `coluna_rotulo` é a coluna usada só para o
# TEXTO exibido (pode ser o valor real, em outra escala) - se omitida,
# usa a mesma coluna do valor.
grafico_gauge_indicador <- function(df, coluna_valor, titulo,
                                     breaks_pct = c(0, 20, 80, 100),
                                     cores = c("#c62828", "#f9a825", "#2e7d32"),
                                     sufixo = "%", casas_decimais = 1,
                                     coluna_rotulo = NULL) {
  if (is.null(coluna_rotulo)) coluna_rotulo <- coluna_valor

  df$nome_unidade <- ifelse(as.character(df$COD_UNID) %in% names(nomes_unidades_gauge),
                             nomes_unidades_gauge[as.character(df$COD_UNID)],
                             as.character(df$COD_UNID))

  gauges <- lapply(seq_len(nrow(df)), function(i) {
    valor_agulha   <- df[[coluna_valor]][i]
    valor_mostrado <- df[[coluna_rotulo]][i]
    grafico_gauge(
      valor_pct      = valor_agulha,
      rotulo_unidade = df$nome_unidade[i],
      rotulo_valor   = paste0(round(valor_mostrado, casas_decimais), sufixo),
      breaks_pct = breaks_pct, cores = cores
    )
  })

  patchwork::wrap_plots(gauges, nrow = 1) +
    patchwork::plot_annotation(title = titulo, theme = theme(plot.title = element_text(face = "bold", hjust = 0.5)))
}

# [Inferência] Mesmos nomes de unidade usados nas tabelas do site
# (indicadores.qmd) - repetido aqui porque o script R e o .qmd rodam
# em processos R separados, não compartilham variáveis automaticamente.
nomes_unidades_gauge <- c(
  "6986609" = "UPA Zona Sul (Maringá)",
  "7023049" = "UPA Sarandi (Sarandi)"
)

# --- Bloco INDICADORES DE PROCESSO (1, 2, 3, 4) ---

if (!is.null(resultados$indicador_1)) {
  gauge_indicador_01 <- grafico_gauge_indicador(
    resultados$indicador_1, "indicador_1_pct",
    "Indicador 1 - % de SE com envio do agregado semanal"
  )
  ggsave("./img/gauge_indicador_01.png", gauge_indicador_01, width = 7, height = 4.5, dpi = 150)
}

gauge_indicador_02 <- grafico_gauge_indicador(
  resultados$indicador_2, "indicador_2_pct",
  "Indicador 2 - % de SE com coleta de amostras"
)
ggsave("./img/gauge_indicador_02.png", gauge_indicador_02, width = 7, height = 4.5, dpi = 150)

# Indicador 3 não é %: normalizo a média (0 a "teto_visual") para a
# escala 0-100 que posiciona a agulha, mas o RÓTULO exibido usa o valor
# real (ex. "4.45"), via coluna_rotulo - sem isso, o texto mostraria a
# posição normalizada da agulha, não o valor de verdade.
teto_visual_indicador3 <- 25
gauge_indicador_03_df <- resultados$indicador_3
gauge_indicador_03_df$valor_normalizado <- pmin(100, 100 * gauge_indicador_03_df$indicador_3_media / teto_visual_indicador3)
gauge_indicador_03 <- grafico_gauge_indicador(
  gauge_indicador_03_df, "valor_normalizado",
  "Indicador 3 - Média de amostras por SE",
  breaks_pct = 100 * c(0, 3, 20, teto_visual_indicador3) / teto_visual_indicador3,
  cores = c("#c62828", "#2e7d32", "#1565c0"),
  sufixo = "", casas_decimais = 2,
  coluna_rotulo = "indicador_3_media"
)
ggsave("./img/gauge_indicador_03.png", gauge_indicador_03, width = 7, height = 4.5, dpi = 150)

gauge_indicador_04 <- grafico_gauge_indicador(
  resultados$indicador_4, "indicador_4_pct",
  "Indicador 4 - Homogeneidade de envio de amostras"
)
ggsave("./img/gauge_indicador_04.png", gauge_indicador_04, width = 7, height = 4.5, dpi = 150)

# --- Bloco INDICADORES DE QUALIDADE (5 a 9) ---

gauge_indicador_05 <- grafico_gauge_indicador(
  resultados$indicador_5, "indicador_5_pct",
  "Indicador 5 - % que atende à definição de caso"
)
ggsave("./img/gauge_indicador_05.png", gauge_indicador_05, width = 7, height = 4.5, dpi = 150)

gauge_indicador_06 <- grafico_gauge_indicador(
  resultados$indicador_6, "indicador_6_media",
  "Indicador 6 - Preenchimento de variáveis"
)
ggsave("./img/gauge_indicador_06.png", gauge_indicador_06, width = 7, height = 4.5, dpi = 150)

gauge_indicador_07 <- grafico_gauge_indicador(
  resultados$indicador_7, "indicador_7_pct",
  "Indicador 7 - % processadas por RT-PCR"
)
ggsave("./img/gauge_indicador_07.png", gauge_indicador_07, width = 7, height = 4.5, dpi = 150)

gauge_indicador_08 <- grafico_gauge_indicador(
  resultados$indicador_8, "indicador_8_pct",
  "Indicador 8 - % com resultado em até 10 dias"
)
ggsave("./img/gauge_indicador_08.png", gauge_indicador_08, width = 7, height = 4.5, dpi = 150)

gauge_indicador_09 <- grafico_gauge_indicador(
  resultados$indicador_9, "indicador_9_pct",
  "Indicador 9 - % encerrados em até 60 dias"
)
ggsave("./img/gauge_indicador_09.png", gauge_indicador_09, width = 7, height = 4.5, dpi = 150)

message("Gauges de Processo (1,2,3,4) e Qualidade (5-9) salvos em ./img/gauge_indicador_XX.png")
