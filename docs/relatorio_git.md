# Diário de desenvolvimento do INPAKTS

Período de 08/09/2026 a 02/12/2026. Datas dos registros locais do Git, complementados pelos documentos do projeto. Para alterações em stash, a data indica quando foram salvas.

## Dia 08/09/2026

### Problema 1 — Componentes do painel Shiny

A interface precisava carregar os componentes do bs4Dash.

**Solução 1.** Foi criada a função local `useBs4Dash()` e corrigida sua chamada na tela inicial e nos módulos de intervenção.

### Problema 2 — Inicialização duplicada de módulos

O servidor inicializava módulos em duplicidade.

**Solução 2.** Foram removidas as chamadas repetidas e revisados os comentários de inicialização e cache. A duplicação atingia a análise geográfica e as intervenções de nascidos vivos, mortalidade neonatal e mortalidade materna.

### Problema 3 — Configuração do pacote e do projeto

A configuração do projeto precisava ser atualizada.

**Solução 3.** Foi declarado R ≥ 3.5 e registrado o identificador do projeto no RStudio.

---

## Dia 11/09/2026

### Problema 1 — Classificação estatística das tendências nos mapas

Os mapas usavam o p-valor de uma data padrão para classificar a mudança de tendência em outros meses.

**Solução 1.** Passou-se a extrair o p-valor do modelo ajustado para o mês selecionado, separando os dados por município antes do laço. As bases foram regeneradas. No caso documentado de Marechal Cândido Rondon, maio de 2018 passou de “Estável” para “Diminuiu”. O erro ocorria porque um segundo ajuste era chamado sem a data de intervenção e assumia março de 2017.

### Problema 2 — Junções e recodificações no pré-processamento

A preparação dos dados dependia de junções implícitas e condições aninhadas.

**Solução 2.** Foram explicitadas as chaves municipais, substituídas condições por `case_when()` e revisada a formatação dos scripts.

---

## Dia 14/09/2026

### Problema 1 — Rotinas compartilhadas entre as bases

Os scripts de SINASC, SIM e sífilis repetiam etapas de pré-processamento.

**Solução 1.** Foram centralizadas em `utils_data_raw.R` a leitura de dados, as junções geográficas e as regras de período, idade, raça/cor, pré-natal e valores ignorados. Também foram unificadas rotinas de preparação dos mapas. Por exemplo, a divisão entre os períodos anterior e posterior à intervenção passou a usar a mesma data de corte (20/03/2020). A recodificação de raça/cor manteve funções distintas para os códigos numéricos dos arquivos DBF e os rótulos textuais do SIM e do SINASC.

### Problema 2 — Correções após a migração dos scripts

A migração introduziu erros de sintaxe e recodificação.

**Solução 2.** Foram corrigidas chamadas nos scripts do SINASC, o tratamento de fatores e a recodificação de categorias de sífilis.

### Problema 3 — Tema visual dos mapas

Os mapas repetiam a configuração visual do ggplot2.

**Solução 3.** Foi extraído o tema compartilhado `map_theme()`.

---

## Dia 21/09/2026

### Problema 1 — Feedback durante a geração dos gráficos

A área dos gráficos ficava em branco durante o carregamento.

**Solução 1.** Foram adicionados indicadores de carregamento aos mapas e aos gráficos descritivos e de intervenção. O indicador foi colocado na área de cada saída com `withSpinner()`, tanto nos gráficos estáticos quanto nos interativos. Assim, era possível identificar qual visualização ainda estava sendo preparada.

### Problema 2 — Junção entre indicadores e geometria municipal

A atualização dos mapas recalculava coordenadas sem uso na renderização.

**Solução 2.** A geometria passou a ser manipulada com `sf`, os dados foram associados pelo código municipal e o cálculo de coordenadas foi removido. As funções de mapa municipal e regional passaram a converter a malha para `sf` e a associar os indicadores aos polígonos por `codigo_ibg`. Como `geom_sf()` desenha os polígonos diretamente, deixou de ser necessário extrair latitude e longitude de cada município a cada atualização.

---

## Dia 22/09/2026

### Problema 1 — Agregação mensal das séries

A montagem das séries repetia conversões de datas.

**Solução 1.** A função `return_ts()` passou a agrupar os registros pelo início do mês com `lubridate::floor_date()`.

---

## Dia 25/09/2026

### Problema 1 — Reutilização das séries geográficas

O pré-processamento recalculava a mesma série a cada mês de intervenção testado.

**Solução 1.** Cada série passou a ser calculada uma vez por grupo geográfico. Foram incluídos tempos de processamento por mês e para o conjunto dos mapas. A série de um município ou regional é a mesma para todas as datas de intervenção candidatas. O código passou a montá-la antes do laço e a reutilizá-la nos ajustes. O modelo continua sendo ajustado para cada data, pois o ponto de intervenção muda.

### Problema 2 — Classificação com resultados ausentes

Modelos com p-valor ou mudança de tendência ausentes precisavam de tratamento.

**Solução 2.** A classificação passou a devolver `NA` quando os valores disponíveis eram insuficientes.

---

## Dia 01/10/2026

### Problema 1 — Cubos de intervenção e análise descritiva

As análises de intervenção e descritiva recalculavam contagens a partir dos registros individuais.

**Solução 1.** Foram criadas tabelas de contagens pré-calculadas por indicador, local e categoria, com rotinas de consulta. O cubo de intervenção foi regenerado junto à inclusão do cubo descritivo. No cubo de intervenção, uma tabela guarda os totais mensais e outra detalha as categorias, como sexo, idade ou raça/cor, conforme o indicador. A consulta recompõe o calendário e preenche com zero os meses sem registros. Para a análise descritiva, foram gravadas as tabelas `dados_desc_painel` e `dados_desc_niveis`.

### Problema 2 — Teste de equivalência das séries

Era preciso verificar se as séries pré-calculadas reproduziam o cálculo anterior.

**Solução 2.** Foi criado um teste que compara séries gerais, séries por categoria e totais de casos. O histórico consultado registra o teste, sem resultado de execução. O teste usa os cinco indicadores e cobre o Paraná, a macrorregional Leste e os municípios de Curitiba, Cantagalo e Abatiá. Ele compara mês a mês os valores obtidos pelas duas rotinas e falha se detectar alguma diferença.

---

## Dia 04/10/2026

### Problema 1 — Fila e cache dos mapas e gráficos

Os cinco mapas e os gráficos descritivos disputavam processamento ao serem solicitados juntos.

**Solução 1.** A renderização passou a seguir uma fila em cada painel. Os mapas ganharam cache e os gráficos descritivos passaram a consultar os dados agregados. A seleção de local e data é registrada no clique em gerar. A fila libera a próxima saída após o Shiny enviar a atualização anterior. Um novo clique invalida a fila antiga, evitando que ela continue a liberar gráficos da seleção anterior. Os gráficos descritivos também receberam cache configurável por saída.

### Problema 2 — Acionamento dos gráficos por categoria

Os indicadores de carregamento apareciam antes da solicitação e havia um problema na ordem dos cliques dos subgráficos.

**Solução 2.** A exibição passou a depender do clique em gerar, e a sequência de acionamento dos subgráficos foi corrigida. Nos módulos de intervenção, cada saída passou a aguardar seu próprio botão. Por exemplo, os títulos dos gráficos de idade e raça/cor passaram a ser atualizados no clique da respectiva categoria.

---

## Dia 27/11/2026

### Problema 1 — Aritmética de datas mensais

Os cálculos de datas dependiam de chamadas implícitas para somar ou subtrair meses.

**Solução 1.** Os limites de séries, intervenções e previsões passaram a usar `lubridate::period(months = ...)` explicitamente.

### Problema 2 — Cache e exportação dos relatórios

O cache e a geração dos relatórios dependiam do diretório de execução.

**Solução 2.** Um stash de 27/11 registra o uso de cache temporário, a busca do modelo R Markdown no pacote e a criação de um arquivo temporário por relatório. A chamada ao modelo estatístico também passou a indicar o pacote. O cache passou de `./cache` para uma pasta dentro de `tempdir()`. Na exportação, cada solicitação passou a buscar `relatorio.Rmd` no pacote instalado, usar uma cópia temporária exclusiva e verificar se a cópia foi bem-sucedida.

### Problema 3 — Remoção dos scripts anteriores

Havia scripts da primeira implementação das séries temporais junto à implementação posterior dos cubos.

**Solução 3.** O mesmo stash registra a remoção do utilitário anterior, do script de geração e do teste associado. Essas alterações estavam pendentes de commit.
