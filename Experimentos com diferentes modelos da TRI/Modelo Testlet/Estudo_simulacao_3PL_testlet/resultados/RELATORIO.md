# Resultados: quadrado latino do 3PL com efeitos testlet

Nove cenários, uma réplica por cenário e 30 itens por teste. Convergência: 9/9; erros-padrão disponíveis: 9/9; SE utilizáveis segundo os critérios registrados: 9/9.

O número de testlets (1, 3, 5) define as linhas; o tamanho (2, 4, 6) define as colunas; o número de respondentes (500, 1.000, 2.000) é o tratamento do quadrado. Itens independentes = 30 - número de testlets × tamanho. Os mesmos parâmetros dos 30 itens são usados em todos os cenários; muda a organização dos itens em testlets.

Execução aleatorizada com semente 20261217. Estimação original: Oakes, 31 pontos, TOL=1e-4 e até 1.500 ciclos. Não foram aplicadas correções da informação, pseudoinversas, regularização adicional ou tentativas de resgate dos casos problemáticos.

## Tempo e problemas de informação

Tempo acumulado: 15.12 minutos; mínimo 32.71 s e máximo 244.25 s por cenário. Tempo de ajuste inclui cálculo da informação e SE; tempo total inclui geração, ajuste e exportações do cenário.

Informação singular: nenhum.
Informação indefinida: nenhum.
Singularidade indeterminada: nenhum.
Variância testlet na fronteira (<=1,01e-4): nenhum.

Informação indefinida e informação singular são diagnósticos diferentes. Singularidade numérica usa razão entre autovalores mínimo e máximo em módulo <=1e-10. SE utilizáveis exigem convergência, informação positiva e não singular, covariância positiva definida, SE finitos e nenhuma variância testlet no limite registrado.

|Cenário|Testlets|Tamanho|Independentes|N|Ordem|Tempo (s)|Convergiu|Diagnóstico|SE disponíveis|
|---|---:|---:|---:|---:|---:|---:|---|---|---|
|C01|1|2|28|500|8|90.62|sim|invertivel_positiva|sim|
|C02|1|4|26|1000|6|39.94|sim|invertivel_positiva|sim|
|C03|1|6|24|2000|4|48.70|sim|invertivel_positiva|sim|
|C04|3|2|24|1000|1|191.45|sim|invertivel_positiva|sim|
|C05|3|4|18|2000|7|84.60|sim|invertivel_positiva|sim|
|C06|3|6|12|500|9|32.71|sim|invertivel_positiva|sim|
|C07|5|2|20|2000|5|244.25|sim|invertivel_positiva|sim|
|C08|5|4|10|500|3|106.78|sim|invertivel_positiva|sim|
|C09|5|6|0|1000|2|68.04|sim|invertivel_positiva|sim|

![Tempo por cenário](tempo_cenarios.png)

## Recuperação dos parâmetros

|Cenário|RMSE a|RMSE b|RMSE c|RMSE variâncias|
|---|---:|---:|---:|---:|
|C01|0.1545|0.3758|0.0558|0.4684|
|C02|0.1472|0.2666|0.0512|0.1202|
|C03|0.1429|0.3590|0.0629|0.1125|
|C04|0.1309|0.3455|0.0559|0.8002|
|C05|0.1396|0.3876|0.0700|0.2869|
|C06|0.1711|0.3803|0.0639|0.2654|
|C07|0.1671|0.4273|0.0790|0.3012|
|C08|0.1926|0.3027|0.0602|0.3345|
|C09|0.1607|0.3139|0.0639|0.2383|

![RMSE por cenário](recuperacao_RMSE.png)

Nos gráficos, um asterisco no cenário indica falta de convergência; suas métricas são apenas o registro do ponto retornado pelo algoritmo.

Tabelas completas: [metricas_recuperacao.csv](metricas_recuperacao.csv), [resumo_cenarios.csv](resumo_cenarios.csv) e [cenarios_problemas_informacao.csv](cenarios_problemas_informacao.csv). Cada pasta Cxx contém dados, modelo, sintaxe, informação, autovalores, parâmetros, SE, métricas e avisos.

## Limites da interpretação

As métricas são descritivas de uma réplica: não estimam viés Monte Carlo, cobertura ou taxas de falha. Não se separam interações entre os três fatores. A quantidade de itens independentes varia necessariamente com o número e o tamanho dos testlets; não é um fator independente. C09 tem todos os itens em testlets. Estimativas sem convergência são preservadas e sinalizadas, sem serem tratadas como recuperação válida. Os SE pertencem à estimação penalizada pelas prioris originais.

Validação automática: nove cenários, 30 itens por teste, equilíbrio do quadrado, organização dos testlets, mesmos parâmetros verdadeiros e 36 linhas de métricas. Falhas de execução: 0.
