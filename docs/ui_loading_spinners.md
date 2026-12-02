# Indicadores de carregamento no Shiny

Os módulos envolvem a saída de cada gráfico com `shinycssloaders::withSpinner()`. A animação ocupa a área do gráfico enquanto o Shiny prepara o resultado.

| Painel | Comportamento implementado |
|---|---|
| Análise geográfica | Os cinco mapas têm indicadores individuais. A fila libera as saídas na ordem de exibição. |
| Análise descritiva | Os cinco módulos usam indicadores nos gráficos e compartilham a rotina de renderização em fila. |
| Intervenção | A área do gráfico geral é criada após o clique em gerar. Cada subgráfico aguarda o acionamento do botão da respectiva categoria. |

Exemplos no [módulo geográfico](../R/mod_analise_geografica.R), na [análise descritiva do SINASC](../R/mod_descritiva_sinasc.R) e na [intervenção do SINASC](../R/mod_intervencao_sinasc.R).
