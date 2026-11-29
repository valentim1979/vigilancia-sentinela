# Briefing: dashboard de desempenho da Vigilância Sentinela de SG (15ª RS)

Este arquivo é a instrução para o Claude Code construir ou reformular o painel de indicadores das unidades sentinelas. Leia tudo antes de agir.

## 1. Regras de trabalho (obrigatórias)

1. Não invente fórmula, variável, meta ou faixa de classificação. A fonte oficial são os dois PDFs abaixo. Se o PDF não estiver na pasta do projeto, peça ao usuário que o coloque lá.
   - Nota Técnica nº 9 de 27/11/2025, SESA-PR (versão atualizada em 15/09/2026)
   - Caderno de Análise: Indicadores de Desempenho e Resultado das Unidades Sentinelas da Vigilância da Síndrome Gripal no Brasil (Ministério da Saúde)
2. Antes de escrever código, explore a pasta (estrutura, scripts existentes, arquivos de dados, `_quarto.yml`, `.gitignore`). Reaproveite o que já existe. Não recrie o que funciona.
3. Se faltar informação (nome de variável do DBF, fonte do agregado semanal, período), pergunte ao usuário. Não preencha lacunas por suposição.
4. Rotule no código e na documentação o que for inferência: `[Inferência]`, `[Não verificado]`.
5. Linguagem simples e direta nos textos do painel. Sem tom de marketing.
6. Referência técnica permanente para R: EpiRHandbook em português (https://epirhandbook.com/pt/). Priorize as soluções dele. Se houver alternativa claramente melhor, avise explicitamente antes de adotar.
7. Se algum código consultar API, inclua no próprio trecho `readRenviron("~/.Renviron")` e `Sys.getenv(...)`, para rodar no RStudio sem etapa separada.

## 2. Contexto

- Usuário: Valentim, SCVGE da 15ª Regional de Saúde de Maringá (PR).
- Projeto: painel de indicadores de desempenho da Vigilância Sentinela de Síndrome Gripal (SG). Não mede casos de SRAG.
- Repositório separado do dashboard de SRAG (`srag-dashboard`). Não fundir os dois.
- Publicação: Quarto, GitHub Pages.
- Unidades sentinelas cobertas: UPA Zona Sul (Maringá) e UPA de Sarandi.
- Público: enfermeira da Vigilância Epidemiológica e enfermeira da Sentinela. Uso previsto: reunião periódica com as unidades para olhar os resultados.
- Fonte de dados: ficha de SG individual do Sivep-Gripe, exportada em DBF local.

## 3. Privacidade (regra dura)

- O DBF contém dado identificável (nome, CPF, CNS etc.). Nunca commitar. Confirme que `.gitignore` cobre `*.dbf`, a pasta de dados brutos e qualquer arquivo intermediário com registros individuais.
- No repositório público só entram dados agregados (por unidade e por semana epidemiológica ou trimestre). Não publicar contagens pequenas que permitam identificar pessoas. Se houver célula com poucos casos, avise o usuário e sugira como tratar.
- Não imprimir dado identificável em logs, mensagens de commit ou saídas de teste.

## 4. Indicadores (conforme os PDFs)

Meta geral: todos os indicadores acima de 80% (Diretrizes Globais da OMS para influenza). Cálculo trimestral, conforme a NT 9.

Processo
- Ind. 1: percentual de SE com envio de dados agregados
- Ind. 2: percentual de SE com coleta de amostras de SG
- Ind. 3: média de amostras de SG por SE
- Ind. 4: homogeneidade (%) do envio de amostras no período

Qualidade
- Ind. 5: percentual de registros que atendem à definição de caso de SG
- Ind. 6: média do percentual de registros com RAÇA/COR, ESCOLARIDADE e USO DE ANTIVIRAL preenchidos
- Ind. 7: percentual de amostras enviadas que foram processadas por RT-PCR
- Ind. 8: percentual de amostras com resultado de RT-PCR em até 10 dias
- Ind. 9: percentual de casos encerrados em até 60 dias
- Ind. 14 (estadual, só na NT 9, Anexo 1): percentual de registros com a variável "contato direto com aves, suínos ou outro animal" preenchida

Resultado (sem meta; mostrar em gráficos)
- Ind. 10: proporção de casos de SG sobre consultas gerais, por SE
- Ind. 11: proporção de positividade dos vírus testados no período
- Ind. 12: distribuição da circulação viral por SE de início dos sintomas
- Ind. 13: distribuição da circulação viral por faixa etária

### Faixas de classificação

- Indicadores em percentual (1, 2, 4, 5, 6, 8, 9, 14): 0% silencioso; 1 a 20% baixíssimo desempenho; 21 a 80% baixo desempenho; 81 a 100% meta atingida.
- Ind. 7: mesmas faixas, com ressalva: de 81 a 94% o Caderno considera meta atingida com ponto de atenção (não conformidade entre unidade e laboratório). Implemente como um quinto estado visual.
- Ind. 3 (valor absoluto, não percentual): 0 silencioso; 1 a 3 abaixo do recomendado; 4 a 20 dentro do recomendado; 21 ou mais acima do recomendado (também não é o desempenho esperado, porque gasta insumo além do pactuado).
- Classificação final da unidade: o Caderno propõe uma classificação conjunta dos indicadores de processo e qualidade. Meta atingida exige todos acima de 80%. Leia a seção correspondente do Caderno e implemente exatamente como está lá. `[Não verificado]` Não confirmei se o Ind. 14 entra nesse cálculo. Pergunte ao usuário ou registre a decisão no código.

### Fórmulas

Cada indicador tem conceituação, numerador, denominador e variáveis do Sivep-Gripe no Caderno (seções 4.1 a 4.2 e 5.1) e, para o Ind. 14, no Anexo 1 da NT 9. Implemente a partir desses textos. Para cada indicador, documente no código o numerador, o denominador e as variáveis usadas, citando a página do PDF.

## 5. Dados que podem faltar

- Ind. 1 e Ind. 10 dependem da ficha de agregado semanal do Sivep-Gripe (atendimentos por SG e atendimentos gerais, por SE, faixa etária e sexo). Verifique se esse arquivo existe na pasta. Se não existir, avise o usuário e entregue o painel sem esses dois indicadores, marcando-os como "dado não disponível".
- Ind. 8 depende de datas de coleta e de resultado do RT-PCR. Confira se os campos existem no DBF exportado.
- O DBF deve ser lido com atenção à codificação (acentos). Teste antes de seguir.

## 6. Estrutura do painel (Quarto dashboard)

Páginas:
1. Resumo
2. UPA Zona Sul
3. UPA Sarandi
4. Resultado
5. Metodologia

### Resumo
- Linha de cartões (value boxes): desempenho geral de cada unidade e período avaliado.
- Tabela semáforo: uma linha por indicador (1 a 9 e 14), agrupada em Processo e Qualidade, uma coluna por unidade. Cada célula com valor e cor da faixa.
- Legenda das faixas visível na página.
- Os Ind. 10 a 13 aparecem na aba Resultado, não no semáforo.

### Aba de cada unidade
- Cartões: fichas SG no período, coletas realizadas, indicadores na meta.
- Gráfico de linha: fichas SG por semana epidemiológica.
- Mapa de calor: indicador (linhas) por SE (colunas), colorido pela faixa. Aplicar só onde o indicador faz sentido por SE.
- Tabela de detalhe por indicador, com numerador e denominador.

### Resultado
- Ind. 10: série semanal da proporção de SG sobre consultas gerais.
- Ind. 11: positividade por vírus, no período.
- Ind. 12: circulação viral por SE de início dos sintomas (barras empilhadas).
- Ind. 13: circulação viral por faixa etária.

### Metodologia
- Lista dos indicadores, fórmulas, faixas, fonte dos dados, data da última atualização, limitações.
- Aviso de que o painel é de desempenho da vigilância, não de situação epidemiológica.

## 7. Requisitos de visual

- Acessível: nunca usar só cor para dizer o status. Cada célula do semáforo leva também texto ou símbolo (por exemplo "Meta atingida", "Baixo").
- Paleta consistente em modo claro e escuro. Verde meta atingida, amarelo baixo desempenho, vermelho baixíssimo, cinza silencioso. Faixas especiais (Ind. 3 e Ind. 7) com cores próprias e legenda.
- Uma unidade não pode mudar de cor por filtro. Cor segue a classificação, não a posição.
- Sem eixo duplo. Eixos e grades discretos.
- Textos em português do Brasil, frase com inicial maiúscula apenas na primeira palavra.

## 8. Pipeline sugerido

1. `R/` com funções de leitura e limpeza do DBF e funções de cálculo por indicador (uma função por indicador, testável).
2. Script que gera os agregados por unidade, SE e trimestre e grava em `dados_agregados/` (CSV ou RDS). Só essa pasta pode ir para o Git.
3. Arquivos `.qmd` do painel leem apenas os agregados.
4. Testes simples: para cada indicador, um caso pequeno com resultado conhecido (calcule à mão, mostre a conta).
5. README curto com: como rodar, onde colocar o DBF, como atualizar a cada trimestre.

## 9. Passos de execução

1. Explore a pasta e resuma ao usuário o que encontrou (scripts, dados, estrutura Quarto). Pergunte o que faltar da seção 5.
2. Leia os dois PDFs. Liste para o usuário as variáveis do Sivep-Gripe que cada indicador exige e quais delas existem no DBF.
3. Proponha o plano em etapas curtas e espere confirmação.
4. Implemente primeiro os indicadores 5, 6, 7 e 9, que dependem só da ficha individual. Depois 2, 3, 4 e 8. Por último 1 e 10, que dependem do agregado.
5. Monte o Resumo e uma aba de unidade. Mostre ao usuário antes de replicar para a outra.
6. Verifique: confira três indicadores por cálculo manual, confirme que nenhum dado identificável foi para o Git, renderize o site e abra as páginas.

## 10. Entrega

- Site Quarto renderizado localmente sem erro.
- Lista do que ficou pendente ou como `[Não verificado]`.
- Não fazer commit nem push sem o usuário pedir.
