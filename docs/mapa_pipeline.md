# Do dado bruto ao painel

| Fonte | Indicadores | Preparação |
|---|---|---|
| SINASC (CSV em ZIP) | Nascidos vivos | Leitura dos registros, vínculo com município e recodificação de variáveis de parto e pré-natal |
| SIM (CSV em ZIP) | Mortalidade materna e neonatal | Seleção dos registros de cada indicador e associação do município de óbito à micro e à macrorregião |
| Notificações de sífilis (DBF) | Sífilis em gestantes e congênita | Seleção dos municípios do Paraná e recodificação dos campos de notificação |

Os scripts de cada indicador geram uma base descritiva com variáveis clínicas e uma base de intervenção com data, localização e categorias de análise. Idade, sexo, raça/cor e tipo de mortalidade dependem do indicador.

A partir dessas bases, [dados_map.R](../data-raw/dados_map.R) produz cinco tabelas municipais e cinco por regional de saúde. Cada coluna de data contém a classificação da mudança de tendência para aquela intervenção.

O script [dados_ts_desc.R](../data-raw/dados_ts_desc.R) grava quatro tabelas para os painéis. O cubo de intervenção contém totais mensais e contagens por categoria. O descritivo contém o painel agregado e os níveis das variáveis.
