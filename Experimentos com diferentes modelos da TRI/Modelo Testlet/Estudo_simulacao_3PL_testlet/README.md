# Quadrado latino: 3PL com efeitos testlet

A ampliação para **100 réplicas por cenário** está documentada em
[README_100_REPLICAS.md](README_100_REPLICAS.md) e é executada por
`estudo_100_replicas.R`. Seus resultados ficam em `resultados_100_replicas/`.
Os arquivos e resultados descritos abaixo correspondem ao piloto de uma réplica.

A execução de 100 réplicas por cenário foi concluída. A
[análise final](analise_100_replicas/ANALISE_RESULTADOS.md) substitui a análise
parcial e pode ser reproduzida por `Rscript analisar_100_replicas.R`.

Este desenho substitui o fatorial anterior: nove cenários, uma réplica por
cenário e **30 itens em todos os testes**. Cada célula indica o número de
respondentes e, entre parênteses, o número de itens independentes.

| Número de testlets | 2 itens/testlet | 4 itens/testlet | 6 itens/testlet |
|---|---:|---:|---:|
| 1 | C01: 500 (28) | C02: 1.000 (26) | C03: 2.000 (24) |
| 3 | C04: 1.000 (24) | C05: 2.000 (18) | C06: 500 (12) |
| 5 | C07: 2.000 (20) | C08: 500 (10) | C09: 1.000 (0) |

Cada tamanho amostral aparece uma vez em cada linha e coluna. A ordem de
execução é sorteada com semente 20261217 e registrada em `cenarios.csv`.

## Geração

`P(Y_ij=1) = c_j + (1-c_j)*plogis(a_j*(theta_i + tau_ik - b_j))`.
Itens independentes omitem tau. Habilidade geral N(0,1), efeitos testlet
N(0,0.8), independentes entre si e da habilidade. Respostas binárias completas.

Um único banco de **30 itens**, semente 20261216: log(a) normal
(-0.2058759,0.4²), b normal (0,1), c uniforme (0.10,0.25).
Os mesmos verdadeiros são usados nos nove cenários, na mesma ordem. Os
primeiros K*m itens formam K blocos consecutivos de tamanho m; os demais são
independentes. C09 não possui itens independentes. Sementes dos cenários:
445001 a 445009, correspondendo a C01 a C09.

## Estimação e diagnóstico

Mantém a estimação anterior: `mirt::bfactor`, itens 3PL, cargas geral e
específica iguais por item testlet, variância geral fixa em 1, médias zero,
variâncias específicas livres e covariâncias zero. Quadratura de 31 pontos,
TOL=1e-4, até 1.500 ciclos e informação por Oakes.

Prioris originais: lognormal (-0.2058759,0.6) em a1, normal (0,10) em d e
normal (-1.3,0.7) no logit de c. A priori da carga é aplicada uma única vez,
sem duplicação na carga específica vinculada. Não há priori nas variâncias.

Não há correções da informação, alterações de derivadas, pseudoinversas,
regularização adicional, ajustes de fronteira nem tentativas de resgate. O
script apenas captura e salva a informação calculada pelo pacote, inclusive
quando descartada após falhar nos SE. A captura temporária usa a função
interna `mirt:::loadESTIMATEinfo`, é removida ao terminar o ajuste e não altera
valores ou arquivos do pacote. Versões futuras podem exigir adaptação da captura.

Registra convergência, iterações, autovalores mínimo/máximo, número de
autovalores negativos, singularidade, positividade e condição. Singularidade
numérica: mínimo/máximo dos autovalores em módulo <=1e-10. Informação
indefinida é registrada separadamente. Informação indisponível sem evidência
explícita de singularidade recebe `NA` nesse diagnóstico. O aviso genérico de
falha de inversão não comprova, sozinho, singularidade.

SE disponíveis exigem informação positiva e não singular, covariância positiva
definida e extração finita. `SE_utilizaveis` também exige convergência e ausência
de variância testlet <=1,01e-4. O SE de b=-d/a inclui a covariância a,d pelo
método delta; o de c é transformado do logit para probabilidade. Estimativas
e métricas são preservadas mesmo sem SE e sinalizadas quando não convergidas.

## Execução

Requer R e mirt. Execute os arquivos completos:

```sh
Rscript estudo.R
Rscript relatorio.R
```

`estudo.R --piloto` executa somente o primeiro cenário da ordem aleatorizada.
`estudo.R --novo` cria uma pasta datada. Caminhos relativos ao script. Também
aceita `source("caminho/estudo.R", encoding="UTF-8")`.

A execução padrão retoma a pasta existente sem repetir cenários com status
salvo, inclusive falhas: há uma tentativa por cenário. Mudanças de configuração
exigem `--novo` ou remoção explícita da pasta anterior. Não execute instâncias
simultâneas na mesma pasta. `relatorio.R` consolida a pasta padrão `resultados/`.

## Saídas

- `resultados/RELATORIO.md`: resumo, tabelas, gráficos e limitações.
- `cenarios.csv`, `configuracao.rds`, `sessionInfo.txt`: desenho e ambiente.
- `resumo_cenarios.csv`: tempos de parede e CPU, tempo de ajuste incluindo SE,
  convergência, problemas da informação, fronteira e disponibilidade de SE.
- `cenarios_problemas_informacao.csv`: casos sem SE utilizáveis, singulares ou
  com diagnóstico de singularidade indeterminado.
- `metricas_recuperacao.csv`: erro médio, MAE, RMSE, correlação e fração de SE
  disponíveis para a, b, c e variâncias dos testlets.
- `Cxx/`: dados e verdadeiros em `dados.rds`, mapa dos itens, sintaxe, modelo,
  informação, autovalores, vcov, recuperação, métricas, avisos e status.

Tempo total por cenário vai da geração às exportações, excluindo carregamento
inicial de pacotes e consolidação global. Execução sequencial, sem paralelismo
explícito entre cenários. Tempos dependem da máquina e de sua carga.

## Interpretação

Uma réplica permite comparar descritivamente recuperação e custo, sem estimar
viés Monte Carlo, cobertura ou taxa de singularidade. RMSE e erro médio são
calculados entre itens ou variâncias dentro do cenário. Correlação não é
definida para uma única variância nem entre verdadeiros constantes.

O quadrado não permite separar interações entre os três fatores. O número de
itens independentes é determinado por `30-K*m`; seu efeito não é independente
do número e do tamanho dos testlets. O total de itens permanece fixo.
