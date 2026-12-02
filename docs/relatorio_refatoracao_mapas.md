# Correção da classificação de tendências nos mapas

A classificação combinava a mudança de tendência do mês selecionado com um p-valor extraído de outro ajuste. Essa segunda chamada usava a data padrão de março de 2017. Assim, um município podia aparecer como estável mesmo quando a mudança estimada para a intervenção escolhida era significativa.

Em [data_prep_geo()](../R/utils_data_raw.R), o modelo é ajustado para cada grupo geográfico e mês de intervenção. A classificação usa o coeficiente da mudança e seu p-valor, extraídos do mesmo ajuste. Com p-valor ≥ 0,05, o resultado é “Estável”. Abaixo desse limite, o sinal do coeficiente distingue “Aumentou” de “Diminuiu”. Um p-valor ausente deixa a classificação indefinida.

**Verificação registrada.** Para Marechal Cândido Rondon, no SINASC, a base anterior classificava maio de 2018 como “Estável”. O ajuste para aquele mês apresentou mudança de −0,8038429 e p-valor de 0,00000638. Na base regenerada, a classificação passou a “Diminuiu”.
