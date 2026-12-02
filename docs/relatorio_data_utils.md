# Rotinas compartilhadas do pré-processamento

Os scripts de preparação usam [utils_data_raw.R](../R/utils_data_raw.R) para aplicar as mesmas regras nos indicadores que compartilham uma fonte ou variável.

| Etapa | Implementação |
|---|---|
| Geografia | `carregar_munic()` prepara o cadastro municipal. `juntar_geo_sinasc()` associa micro e macrorregião aos registros do SIM. |
| Período | `marcar_periodo_intervencao()` usa 20/03/2020 como corte padrão. Datas posteriores recebem “Depois”. |
| Categorias | `recodifica_raca_dbf()` trata os códigos das notificações e `recodifica_raca_cor()` trata os rótulos textuais. `classifica_faixa_etaria()` aplica as faixas da classificação escolhida. |
| Valores ignorados | `padroniza_ignorado()` recodifica “Ignorado” para “N.I.” nas colunas indicadas. |
| SINASC | `carregar_sinasc_bruto()` reúne os registros. Duas funções recodificam as cesáreas anteriores e o mês de início do pré-natal. |
| Mapas | `data_prep_geo()` calcula as tendências por município ou regional. `juntar_regiao_saude()` associa o resultado regional aos municípios. |
