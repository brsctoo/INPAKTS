# Renderização dos mapas

Em `UFmapOrd()` e `RSmapOrd()`, a tabela de indicadores é associada ao cadastro municipal. A malha do Paraná é convertida para `sf` e recebe os valores por `codigo_ibg`. O gráfico usa a geometria dos polígonos diretamente, dispensando o cálculo de latitude e longitude dos centros municipais.

Ao clicar em gerar mapas, o painel registra os filtros e libera os cinco mapas em sequência. Um novo clique inicia outra sequência. O cache permite reutilizar resultados de seleções anteriores.

Implementação em [funções cartográficas](../R/mod_analise_geografica_fct_mapas.R) e [fila e cache](../R/utils_mapas.R).
