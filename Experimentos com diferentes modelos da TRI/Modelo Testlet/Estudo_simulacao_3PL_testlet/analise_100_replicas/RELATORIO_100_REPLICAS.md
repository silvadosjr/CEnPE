# Resultados finais: 100 réplicas por cenário

Execução concluída: 900 de 900 réplicas finalizadas. Atualizado em 2026-12-19 11:33:01 -0300.

O desenho mantém nove cenários e 30 itens. A réplica 1 reaproveita os nove ajustes anteriores; as demais usam novos respondentes e respostas, com o mesmo banco de parâmetros verdadeiros. Ajustes finalizados, inclusive falhas e não convergência, não são repetidos.

|Cenário|Finalizadas/100|Convergiram|Informação singular|Indefinida|Indeterminada|SE utilizáveis|Tempo médio (s)|
|---|---:|---:|---:|---:|---:|---:|---:|
|C01|100|95|0|12|1|84|185.43|
|C02|100|100|0|1|0|99|121.53|
|C03|100|100|0|1|0|99|136.60|
|C04|100|100|0|4|0|96|463.20|
|C05|100|100|0|3|0|97|359.75|
|C06|100|100|0|7|0|93|144.60|
|C07|100|99|0|2|0|97|1056.19|
|C08|100|100|2|19|0|79|362.61|
|C09|100|100|0|6|0|94|294.22|

Os denominadores e os intervalos da taxa de convergência estão em [resumo_cenarios.csv](resumo_cenarios.csv). Singularidade indeterminada não é classificada como ausência de singularidade.

A recuperação Monte Carlo considera apenas estimativas de ajustes convergidos. Cada tabela informa a quantidade efetivamente disponível. Viés e RMSE reúnem erros entre réplicas e parâmetros da mesma família; os erros Monte Carlo usam a réplica como unidade, preservando a dependência entre itens de uma réplica. A cobertura é condicional à disponibilidade de IC e à elegibilidade dos SE, com seus denominadores explícitos.

IC 95%: Wald para a e b (b com método delta); c no logit e variâncias na escala log, transformados de volta. A taxa de cobertura das famílias usa médias por réplica. Os resultados continuam condicionais ao banco fixo de 30 itens. Não há correções de informação, regularização adicional ou tentativas de resgate.

Os tempos de parede das novas réplicas incluem concorrência entre processos e não são diretamente comparáveis aos do piloto sequencial; tempo de CPU e origem são registrados por réplica. Somar tempos por réplica não representa a duração de parede da execução paralela.

[Recuperação Monte Carlo](resumo_recuperacao.csv), [recuperação por parâmetro](recuperacao_por_parametro.csv), [todas as réplicas](resumo_replicas.csv), [problemas da informação](replicas_problemas_informacao.csv).
