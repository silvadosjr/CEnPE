# Análise final: quadrado latino com 100 réplicas por cenário

**Execução concluída: 900 ajustes, 100 réplicas em cada um dos nove cenários, com 30 itens por teste.** Análise atualizada em 2026-12-19 11:33:03 -0300. Este relatório substitui a análise parcial de 67 réplicas.

Os mesmos parâmetros verdadeiros dos 30 itens são usados em todos os cenários. A réplica 1 reaproveita os nove ajustes do piloto; as 99 seguintes geram novos respondentes, efeitos testlet e respostas. Os dados e modelos originais não foram alterados ou reestimados na análise. Não houve correção da informação, regularização adicional ou novas tentativas para resgatar casos problemáticos.

## Principais resultados

Convergiram 894/900 ajustes (99,3%); 838/900 (93,1%) forneceram SE utilizáveis pelos critérios registrados. Houve 2 casos de informação singular, 55 de informação indefinida e 1 diagnóstico indeterminado. Os principais padrões da análise parcial se mantiveram: mais respondentes melhoraram a recuperação de a, b e das variâncias; testlets maiores favoreceram principalmente as variâncias e o custo; a recuperação de c permaneceu limitada.

## Estabilidade e disponibilidade de erros-padrão

Erros de ajuste: 1; não convergências: 5. Houve 8 réplicas com variância no limite registrado. Informação singular e informação indefinida são classificadas separadamente; o indicador de fronteira pode se sobrepor aos problemas da informação.

|Cenário|K|m|N|Convergiram/100|SE utilizáveis/100|Singular|Indefinida|Indeterminada|Fronteira|
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|
|C01|1|2|500|95|84|0|12|1|0|
|C02|1|4|1000|100|99|0|1|0|0|
|C03|1|6|2000|100|99|0|1|0|0|
|C04|3|2|1000|100|96|0|4|0|0|
|C05|3|4|2000|100|97|0|3|0|0|
|C06|3|6|500|100|93|0|7|0|0|
|C07|5|2|2000|99|97|0|2|0|0|
|C08|5|4|500|100|79|2|19|0|8|
|C09|5|6|1000|100|94|0|6|0|0|

C01 apresentou não convergência nas réplicas 14, 48, 62, 85; C07, na réplica 89. Esses cinco ajustes atingiram 1.500 ciclos. C01/R57 falhou com `sigma matrix contains negative eigenvalues`: o erro da matriz sigma do ajuste não foi classificado como singularidade comprovada da informação.

C08 concentrou os problemas inferenciais: 2 casos de singularidade, 19 de informação indefinida e 8 de fronteira, com 79/100 réplicas elegíveis para usar SE, embora seus 100 ajustes tenham convergido. Convergência do algoritmo não garante disponibilidade de erros-padrão nem boa recuperação dos parâmetros.

## Recuperação por nível dos fatores

Cada nível de um fator aparece em três cenários. Os RMSE abaixo são a raiz da média dos MSE desses cenários, com peso igual por cenário; não são médias aritméticas de RMSE. A recuperação considera apenas ajustes convergidos, com denominadores explícitos nos CSV. Os tempos usam as 99 réplicas novas por cenário sob quatro processos concorrentes, excluindo o piloto sequencial.

|Fator|Nível|RMSE a|RMSE b|RMSE c|RMSE variâncias|Tempo médio (min)|
|---|---:|---:|---:|---:|---:|---:|
|Numero de testlets|1|0,153|0,341|0,057|0,500|2,48|
|Numero de testlets|3|0,163|0,350|0,058|0,419|5,41|
|Numero de testlets|5|0,162|0,359|0,057|0,400|9,59|
|Itens por testlet|2|0,156|0,352|0,058|0,581|9,54|
|Itens por testlet|4|0,159|0,346|0,057|0,392|4,72|
|Itens por testlet|6|0,163|0,353|0,057|0,308|3,22|
|Respondentes|500|0,183|0,406|0,056|0,577|3,87|
|Respondentes|1000|0,156|0,334|0,057|0,425|4,92|
|Respondentes|2000|0,136|0,302|0,060|0,269|8,69|

![Recuperação por tamanho amostral](recuperacao_por_amostra.png)

As barras mostram ±1,96 erros Monte Carlo, por aproximação delta e combinação de cenários com dados simulados independentes. Medem a precisão Monte Carlo para o banco fixo; não resolvem o confundimento de interações do quadrado latino.

**Número de respondentes.** A recuperação de a, b e das variâncias melhorou com o aumento de N:

- a: RMSE de 0,183, 0,156 e 0,136 para N=500, 1.000 e 2.000; redução de 25,8% entre os extremos.
- b: RMSE de 0,406, 0,334 e 0,302 para N=500, 1.000 e 2.000; redução de 25,6% entre os extremos.
- variâncias testlet: RMSE de 0,577, 0,425 e 0,269 para N=500, 1.000 e 2.000; redução de 53,4% entre os extremos.

Para c, o RMSE foi 0,056, 0,057 e 0,060, respectivamente. O aumento de N não trouxe redução do erro total de c. Seu viés médio por cenário ficou entre 0,025 e 0,027. Para b, o viés foi positivo em todos os cenários, entre 0,114 e 0,154; o aumento amostral não eliminou esse deslocamento.

**Tamanho dos testlets.** O RMSE das variâncias foi 0,581, 0,392 e 0,308 com 2, 4 e 6 itens por testlet: redução de 47,0% entre dois e seis itens. A relação do tamanho com a recuperação de a, b e c foi muito menor. Mais respostas por estímulo compartilhado oferecem mais informação sobre o efeito específico, interpretação coerente com o padrão, embora a proporção de itens em testlets também varie.

**Número de testlets.** A recuperação de a e b piorou moderadamente de um para cinco testlets, c variou pouco e as variâncias não apresentaram piora monotônica. Não se isola a quantidade de efeitos da proporção de itens dependentes: o número de itens independentes é sempre 30-K*m.

C03 (um testlet de seis itens e N=2.000) apresentou os menores RMSE de a, b e variâncias entre os nove cenários. Isso não define um desenho ótimo: apenas seis de seus itens estão sujeitos ao efeito testlet, enquanto C09 contém os 30 itens em testlets.

## Erros-padrão, cobertura e heterogeneidade entre itens

As coberturas médias dos IC nominais de 95% foram:

|Família|Menor cobertura entre cenários|Maior cobertura entre cenários|
|---|---:|---:|
|a|98,1%|98,6%|
|b|97,9%|99,3%|
|c|96,8%|99,5%|
|variâncias testlet|93,1%|97,3%|

Para os parâmetros dos itens, as coberturas médias ficaram acima dos 95% nominais. A comparação entre SE e dispersão empírica, calculada nas mesmas réplicas elegíveis, é compatível com intervalos médios conservadores. Isso não demonstra calibração uniforme por item: as médias podem ocultar subcobertura localizada.

|Cenário|Item|Parâmetro|Cobertura|IC disponíveis|Viés|RMSE|
|---|---|---|---:|---:|---:|---:|
|C03|Item_24|c|84,8%|99|0,072|0,083|
|C05|Item_8|a|85,6%|97|-0,121|0,237|
|C04|Item_28|a|86,5%|96|-0,090|0,208|
|C07|Item_24|c|86,6%|97|0,074|0,081|
|C07|Item_26|c|86,6%|97|0,048|0,057|
|C06|Item_28|a|87,1%|93|-0,118|0,262|
|C09|Item_8|a|87,2%|94|-0,135|0,284|
|C08|Item_8|a|87,3%|79|-0,196|0,287|

A tabela lista as menores coberturas pontuais observadas por parâmetro. Os números atualizam os da análise parcial; não representam testes múltiplos de comparação entre itens. Consulte os intervalos de Wilson em `recuperacao_por_parametro.csv` para avaliar sua precisão.

Toda cobertura é condicional à convergência e à disponibilidade de IC. IC indisponível não foi contado como coberto nem como falha de cobertura; a taxa de disponibilidade de SE é apresentada separadamente. A leitura de cobertura deve sempre acompanhar seus denominadores. Os IC usam Wald para a e b, transformação do logit para c e transformação log para as variâncias, com as prioris originais da estimação.

## Tempo de computação

![Tempo por fator](tempo_por_fator.png)

A execução registrou 45,08 horas de parede entre o início e o encerramento do controlador. A soma dos tempos individuais dos 900 ajustes foi 86,78 horas e não corresponde à duração da execução paralela.

Com 1, 3 e 5 testlets, os tempos médios novos foram 2,48, 5,41 e 9,59 minutos. Com 2, 4 e 6 itens por testlet, foram 9,54, 4,72 e 3,22 minutos. Com N=500, 1.000 e 2.000, foram 3,87, 4,92 e 8,69 minutos.

C07 foi o cenário mais caro: 17,74 minutos por nova réplica, contra 2,04 em C02 e 2,29 em C03. O tempo depende da quantidade de efeitos, do custo de cada ciclo, do número de ciclos, da informação e da carga da máquina. Os valores descrevem quatro processos concorrentes e não devem ser comparados diretamente ao piloto sequencial.

## Síntese e limites

A análise completa confirma que mais respondentes favorecem a recuperação de a, b e das variâncias, e que testlets de quatro ou seis itens favorecem a recuperação das variâncias e reduzem o custo em relação a blocos de dois itens. A recuperação de c e a heterogeneidade da cobertura por item permanecem pontos de atenção. Mais testlets aumentaram principalmente o custo; a disponibilidade de SE foi especialmente problemática em C08.

Os resultados são condicionais ao banco fixo de itens, à convergência e, para cobertura, à elegibilidade dos SE. O quadrado latino não permite separar todas as interações entre os três fatores, mesmo com 100 réplicas. As médias dos fatores não devem ser interpretadas como efeitos causais isolados nem como escolha comprovada de um desenho ótimo. Nenhuma correção numérica foi aplicada.

## Arquivos e reprodução

Este relatório, as tabelas, os gráficos e os metadados substituem a análise parcial. Execute `Rscript analisar_100_replicas.R` para reproduzir a análise final sem reestimar os modelos.

[Resumo dos cenários](resumo_cenarios.csv), [recuperação Monte Carlo](resumo_recuperacao.csv), [resumo por fator](resumo_por_fator.csv), [recuperação por parâmetro](recuperacao_por_parametro.csv), [SE versus dispersão nas mesmas réplicas](comparacao_SE_DP_mesmas_replicas.csv), [falhas de estimação](falhas_estimacao.csv).
