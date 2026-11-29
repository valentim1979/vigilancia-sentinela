#!/bin/bash
# Publica o painel de indicadores SG no GitHub Pages.
# Rodar à mão: ./publicar.sh (usa as bases já anonimizadas em ~/SG_dados).

cd "$(dirname "${BASH_SOURCE[0]}")"
set -e

echo ">>> 1/4 - Calculando indicadores (script_indicadores_sg.R)..."
Rscript script_indicadores_sg.R

echo ">>> 2/4 - Preparando dados agregados (preparar_dados_agregados.R)..."
Rscript preparar_dados_agregados.R
echo ">>> 2b - Agregados de caracterização (preparar_caracterizacao.R)..."
Rscript preparar_caracterizacao.R

echo ">>> 3/4 - Gerando sentinela.qmd (criar_dashboard_sentinela.R)..."
Rscript criar_dashboard_sentinela.R

echo ">>> 4/4 - Renderizando e publicando..."
quarto render
git add .
git commit -m "Atualiza indicadores SG - $(date +'%Y-%m-%d %H:%M')" || echo "Nada novo para commitar."
git push origin main

echo ">>> Pronto. Painel em https://valentim1979.github.io/vigilancia-sentinela/sentinela.html"
