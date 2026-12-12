---
output:
  pdf_document: default
  html_document: default
---
# Modelo Testlet — guia de execução

Esta pasta contém dois exemplos independentes de ajuste do modelo Testlet 3PL. Escolha o script conforme o objetivo:

| Exemplo | Script | Objetivo | Pasta de resultados |
| --- | --- | --- | --- |
| Dados reais | `AVI Testlet.R` | Analisar respostas de Matemática da AVI Ceará 2023.2, escolhendo uma série do ensino médio. | `resultados/AVI_CE_2023_2/<serie>EM_<amostragem>` |
| Dados simulados | `Simulando Testlet.R` | Gerar respostas com parâmetros conhecidos e avaliar sua recuperação. | `resultados/Testlet` |

Os caminhos de entrada e saída são relativos à pasta dos scripts. Execute o arquivo inteiro; não é necessário usar `setwd()`. As pastas de resultados são criadas automaticamente. Reexecuções substituem arquivos de mesmo nome e não apagam saídas antigas.

## Exemplo com dados reais — AVI Ceará 2023.2

### Preparar os arquivos e configurar a análise

O script `AVI Testlet.R` analisa os 26 itens de Matemática de uma série por execução. Mantenha os três arquivos `microdados_2023.2 - Matemática - Regular … SÉRIE.csv` e os gabaritos `Gabarito1serie.csv`, `Gabarito2serie.csv` e `Gabarito3serie.csv` na subpasta `AVI_CE_2023_2`. Os cadernos e a planilha de blocos estão em `AVI_CE_2023_2/Provas`.

Instale a dependência uma vez, se necessário:

```r
install.packages("mirt")
```

Edite os controles no início de `AVI Testlet.R` antes de executá-lo:

| Controle | Como usar |
| --- | --- |
| `serie` | `1L`, `2L` ou `3L`, para a série do ensino médio. |
| `amostragem` | `"censo"` para todos os alunos elegíveis ou `"estratificada"` para uma amostra por município. |
| `n_amostra` | Total de alunos a sortear; usado apenas na opção estratificada. |
| `semente` | Semente para reproduzir o sorteio e os cálculos aleatórios. |
| `omissao` | `"erro"` para contar omissões como erro ou `"NA"` para tratá-las como respostas ausentes. |
| `somente_preparar` | `TRUE` para validar os dados e selecionar os alunos sem ajustar o modelo; `FALSE` para executar a análise completa. |
| `calcular_SE` | `TRUE` para solicitar erros-padrão e intervalos de confiança. |
| `ciclos` | Número máximo de ciclos de estimação. |

Por exemplo, para analisar uma amostra de 3.000 alunos da 1ª série:

```r
serie <- 1L
amostragem <- "estratificada"
n_amostra <- 3000L
semente <- 20232L
omissao <- "NA"
somente_preparar <- FALSE
calcular_SE <- TRUE
ciclos <- 3000L
```

Na amostragem estratificada, o sorteio é sem reposição e a alocação é proporcional à população elegível de cada `CD_MUNICIPIO`, com pelo menos um aluno por município. O total solicitado deve ficar entre o número de municípios e a população elegível. Para usar toda a população elegível da série, altere apenas `amostragem <- "censo"`.

### Executar

No console do R, use o caminho da pasta no seu computador:

```r
source("caminho/para/Modelo Testlet/AVI Testlet.R", encoding = "UTF-8")
```

Também é possível executar pelo terminal:

```sh
Rscript "caminho/para/Modelo Testlet/AVI Testlet.R"
```

### Seleção dos alunos e definição dos testlets

São usados apenas alunos com `FL_AVALIADO = 1`. Cópias integralmente idênticas são removidas; quando permanecem registros diferentes para o mesmo aluno, todos os registros desse aluno são excluídos e contabilizados. Alunos sem nenhuma alternativa A–E também são excluídos. O script compara **RPA** com os gabaritos externos; **RP** é o gabarito registrado nos microdados. Os gabaritos usam separadores diferentes, detectados automaticamente. Omissões (`-`, `*` e vazio) contam como erro por padrão; `omissao <- "NA"` permite tratá-las como ausentes. Códigos desconhecidos interrompem a análise.

Os blocos são definidos em `blocos_por_serie` pelo cabeçalho “Texto referente às questões” dos cadernos `143_CADERNO_*_2023_2_MAT.pdf`, que identifica um estímulo compartilhado. Bordas na planilha, proximidade dos itens e semelhança de tema não bastam para formar um testlet. Itens fora dos blocos abaixo dependem apenas da habilidade geral.

| Série | Blocos testlets confirmados | Páginas do caderno |
| --- | --- | --- |
| 1ª | 2–4; 8–9; 12–13; 14–15; 16–17 | 1; 2; 4; 4; 5 |
| 2ª | 2–4; 5–7; 12–13; 14–15 | 1; 2; 4; 4 |
| 3ª | 4–6; 9–10; 15–16; 17–18; 19–21; 25–26 | 1–2; 2; 4; 5; 5–6; 7 |

O modelo tem cargas geral e específica iguais em cada item do testlet, variância geral unitária e variâncias dos testlets estimadas, com efeitos independentes. Usa prioris lognormais nas cargas, normal no intercepto e normal no logit da assíntota inferior. As escalas são calibradas separadamente por série; não constituem uma escala vertical comum.

### Consultar os resultados

As saídas ficam em `resultados/AVI_CE_2023_2/<serie>EM_<amostragem>`. Por exemplo, a 1ª série com amostragem estratificada usa `1EM_estratificada`.

| Arquivo | Conteúdo |
| --- | --- |
| `fluxo_amostra.csv` | Quantidades de registros de entrada, exclusões e alunos analisados. |
| `plano_amostral.csv` | População elegível, total selecionado, probabilidade de seleção e peso por município. |
| `alunos_selecionados.csv` | Código do aluno, linha original, município e peso; não exporta nomes de alunos. |
| `respostas_binarias.csv` | Alunos selecionados, município, peso e respostas `RP_001` a `RP_026`, na mesma ordem usada no ajuste: 1 = acerto, 0 = erro e `NA` = resposta ausente quando `omissao = "NA"`. Gerado também no modo de preparação. |
| `mapa_itens.csv`, `descritivas_itens.csv` | Gabarito e testlet de cada item; respostas observadas e proporção de acerto. |
| `parametros_itens.csv`, `variancias_testlets.csv` | Estimativas dos parâmetros dos itens e das variâncias dos efeitos testlet. |
| `parametros_itens_IC.csv`, `variancias_testlets_IC.csv` | Estimativas, erros-padrão e ICs, conforme disponibilidade do ajuste. |
| `tracos_latentes.csv` | Escores observados, estimativas EAP e seus erros-padrão por aluno. |
| `Q3.csv` | Correlações residuais entre itens. |
| `ajuste_itens_S_X2.csv` | Ajuste por item e p-valores com correção BH; gerado apenas se não houver respostas ausentes. |
| `modelo_Testlet.rds`, `coeficientes_com_SE.rds` | Modelo ajustado e coeficientes na parametrização original, com SE quando solicitado. Abra com `readRDS()`. |
| `configuracao.rds`, `especificacao_modelo.txt`, `sessionInfo.txt` | Configuração usada, sintaxe do modelo e versões do R e dos pacotes. |
| `status_intervalos.txt` | Disponibilidade dos intervalos de confiança e eventuais motivos de indisponibilidade. |
| `tempo_execucao.csv` | Início, fim, duração e status da execução, inclusive em caso de interrupção por erro. |

A calibração é **não ponderada**; os pesos são registrados para análises descritivas, e os SE do modelo não incorporam o desenho amostral. EAP usa integração quasi Monte Carlo. Nos coeficientes da parametrização original, o SE do intercepto não é o SE de `b = -d/a`; os intervalos de dificuldade na tabela `parametros_itens_IC.csv` usam o método delta.

Com `somente_preparar <- TRUE`, são geradas apenas as saídas de preparação e o registro de tempo. Na análise completa, a mensagem `Analise concluida` indica o término de todas as etapas. Se ocorrer erro, a pasta pode conter saídas parciais ou arquivos de execuções anteriores: confira a mensagem do console e `tempo_execucao.csv` antes de interpretar os resultados. O modelo bruto é salvo antes da verificação de convergência.

### Gráficos da aplicação real

- `CCI.pdf`: 26 páginas, uma por item. Curvas condicionais para o efeito do respectivo testlet em −1 DP, zero e +1 DP estimados; os demais efeitos são fixados em zero. Itens isolados têm uma curva. Essas curvas não integram a distribuição dos efeitos testlet.
- `ParItensEIC.pdf`: três painéis com estimativas de `a`, `b` e `c` por item e ICs de 95%. O SE de `b = -d/a` usa o método delta, incluindo a covariância entre `a` e `d`. O IC de `c` é calculado no logit e transformado para probabilidade; os ICs de `a` e `b` são de Wald.
- `VarianciasTestletsEIC.pdf`: estimativa da variância de cada efeito testlet com IC aproximado de 95% na escala log, transformado de volta para variância.

As tabelas correspondentes são `parametros_itens_IC.csv` e `variancias_testlets_IC.csv`. Os intervalos são aproximações locais com as prioris do ajuste e não incorporam a amostragem complexa. Mantenha `calcular_SE <- TRUE` para obtê-los. A matriz de covariâncias precisa ser finita e positiva definida. Se os SEs estiverem indisponíveis, a matriz for inválida ou houver variância na fronteira, o script registra a causa em `status_intervalos.txt`, emite aviso e mostra apenas os pontos nos gráficos de parâmetros e variâncias, sem fabricar ICs. Modelos não convergidos não são usados para gerar esses gráficos.

## Exemplo com dados simulados — recuperação de parâmetros

### Objetivo e entrada

O script `Simulando Testlet.R` realiza uma simulação de um modelo logístico de três parâmetros (3PL) com um efeito adicional compartilhado por um grupo de itens, chamado **testlet**. Pense em quatro questões baseadas no mesmo texto: além da habilidade geral, uma facilidade ou dificuldade específica com aquele texto pode afetar as quatro respostas.

A entrada `Item_Parameters.ods`, primeira aba, contém **20 itens**:

| Coluna | Significado |
| --- | --- |
| `a` | Discriminação do item; deve ser positiva. |
| `b` | Dificuldade do item na escala da habilidade, quando o efeito testlet é zero. |
| `c` | Assíntota inferior da probabilidade de acerto, usualmente chamada de acerto casual. |
| `testlet` | 1 nos itens 4, 5, 6 e 7; 0 nos demais. |

As linhas da planilha identificam os itens, na ordem `Item_1` a `Item_20`. Linhas inteiramente vazias são descartadas. Esta versão trata **um único testlet**; a coluna não aceita códigos de múltiplos testlets.

### Modelo e etapas da simulação

1. Lê e valida a planilha, incluindo parâmetros numéricos e a estrutura do testlet.
2. Simula **3.000 pessoas**, usando a semente **4445**. A habilidade geral `theta` segue uma normal com média 0 e variância 1. O efeito `tau` segue uma normal com média 0 e variância **0,8**; as duas variáveis são independentes na população.
3. Simula respostas binárias, com a seguinte probabilidade de acerto:

   `P(Y = 1 | theta, tau) = c + (1-c) × plogis(a × (theta + testlet × tau - b))`

   `plogis(x) = 1/(1+exp(-x))`. Nos itens fora do testlet, `tau` não entra na probabilidade. O escore total vai de 0 a 20. Não há respostas ausentes neste experimento.
4. Ajusta o modelo com `mirt::bfactor()`. Os itens do testlet têm cargas iguais na habilidade geral e no efeito específico (`a1 = a2`); a variância do efeito específico é estimada. A variância da habilidade geral é fixada em 1, e a covariância entre os dois fatores é fixada em 0. Essa parametrização segue o exemplo de modelo testlet da [documentação de bfactor](https://philchalmers.github.io/mirt/docs/reference/bfactor.html).
5. Usa prioris lognormais nas cargas, normal no intercepto e normal no logit da assíntota inferior. Portanto, a estimação usa penalização pelas prioris. Os valores `-0.2058759` e `0.6` da lognormal são os parâmetros da distribuição na escala log.
6. Extrai discriminação, dificuldade, acerto casual e variância do testlet, com erros-padrão e intervalos de 95%. A dificuldade é calculada por `b = -d/a1`, incluindo a covariância entre `a1` e `d` em seu erro-padrão.
7. Estima `theta` e `tau` por EAP, a média posterior, e compara estimativas e valores simulados.
8. Produz curvas condicionais, infit/outfit, S_X2 e comparações entre frequências observadas e esperadas.

Espera-se recuperação aproximada dos parâmetros. O efeito individual do testlet pode ser estimado com menor precisão por depender de apenas quatro itens; os escores EAP tendem a aproximar valores extremos da média. Uma única simulação não determina viés ou cobertura geral do estimador.

### Configurar e executar

A entrada é localizada junto ao script. As saídas vão para `resultados/Testlet`, dentro desta pasta, criada automaticamente. Não é necessário executar `setwd()` nem alterar caminhos de outro computador. Para mudar o experimento, edite `n`, `sigma2tau`, `semente`, `arquivo_entrada` e `pasta_saida` no início do script. O número de itens e as posições do testlet são lidos da planilha.

Instale os pacotes uma vez, se necessário:

```r
install.packages(c("mirt", "readODS"))
```

Execute o script completo no console do R:

```r
source("caminho/para/Modelo Testlet/Simulando Testlet.R", encoding = "UTF-8")
```

Também aceita `Rscript` com o caminho completo do arquivo. A semente permite reproduzir o experimento na mesma configuração de R e pacotes; resultados podem variar entre versões. Nova execução substitui arquivos de mesmo nome. Arquivos antigos não são apagados automaticamente.

### Consultar os resultados

Todos os arquivos desta seção pertencem ao **exemplo simulado**, em `resultados/Testlet`. Os valores verdadeiros estão disponíveis porque as respostas são geradas pelo próprio script; a aplicação com dados reais não tem parâmetros verdadeiros para comparação.

#### Gráficos — 10 PDFs

| Arquivo | Conteúdo |
| --- | --- |
| `ParItens.pdf` | Valores verdadeiros versus estimados de `a`, `b` e `c`; diagonal indica igualdade. |
| `ParItensEIC.pdf` | Estimativas e ICs de 95% por item; triângulos vermelhos mostram os valores verdadeiros. |
| `TLEAT.pdf` | Dispersões e boxplots de habilidade geral e efeito testlet, simulados e estimados por EAP. |
| `VarEAT.pdf` | Variância verdadeira de 0,8 versus estimativa e seu IC de 95%. |
| `CCI.pdf` | 20 páginas, uma por item: probabilidade de acerto em função de theta para tau igual a menos um desvio-padrão, zero e mais um desvio-padrão estimados. As curvas coincidem fora do testlet. |
| `Infit.pdf`, `Outfit.pdf` | Diagnósticos por item, calculados usando as duas dimensões estimadas. |
| `RQEQMIL.pdf` | Distância entre proporções observadas e esperadas para os 190 pares de itens. |
| `S_X2.pdf` | P-valores do teste S_X2 por item, sem correção por multiplicidade. |
| `ProObsEsp.pdf` | 20 páginas: proporções observadas versus esperadas nas células das tabelas de S_X2. |

Os ICs de `a` e `b` são de Wald, simétricos na escala do parâmetro. O IC de `c` é construído no logit e transformado para probabilidade; o da variância é aproximado na escala log e transformado de volta, evitando limites negativos. São aproximações locais, não intervalos de perfil ou de uma amostra posterior completa.

`CCI.pdf` mostra curvas **condicionais** em valores de tau; não integra sobre a distribuição do efeito testlet. Em `ProObsEsp.pdf`, cada frequência é dividida pelo total de respondentes; não é uma proporção condicionada ao escore de cada faixa.

A medida em `RQEQMIL.pdf` é `sqrt(sum((p_observada - p_esperada)^2))`. É uma distância euclidiana entre proporções, não o RMSEA convencional. As frequências esperadas já incorporam o efeito testlet. As linhas de referência dos gráficos são guias visuais, não critérios universais de aceitação.

#### Tabelas — 8 CSVs

| Arquivo | Conteúdo |
| --- | --- |
| `respostas_simuladas.csv` | 3.000 linhas; identificador e respostas aos 20 itens. |
| `parametros_itens.csv` | 60 linhas: item, participação no testlet, parâmetro, verdadeiro, estimativa, erro-padrão e IC de 95%. |
| `variancia_testlet.csv` | Variância verdadeira, estimada, erro-padrão e IC de 95%. |
| `tracos_latentes.csv` | 3.000 linhas; escore, theta e tau verdadeiros, estimativas EAP e erros-padrão. |
| `ajuste_itens_infit_outfit.csv` | Infit/outfit e suas versões padronizadas, por item. |
| `ajuste_itens_S_X2.csv` | Estatística, graus de liberdade, RMSEA e p-valor por item. |
| `independencia_local.csv` | 190 pares identificados e suas distâncias. |
| `proporcoes_observadas_esperadas.csv` | Frequências e proporções das células das tabelas S_X2, por item; número de linhas depende do agrupamento de células. |

#### Objetos e configuração — 2 RDSs e 2 TXTs

- `modelo_Testlet.rds`: objeto ajustado, salvo antes da extração de resultados, inclusive se a checagem posterior de convergência falhar.
- `resultado_Testlet.rds`: lista com modelo, entrada, respostas, parâmetros, traços e configuração. Ao terminar, inclui também os diagnósticos e as tabelas de S_X2. Abra com `readRDS()`.
- `sessionInfo.txt`: versões do R e dos pacotes.
- `especificacao_modelo.txt`: sintaxe efetivamente usada no ajuste.

O script salva resultados centrais antes dos diagnósticos. Se houver falha posterior, a pasta poderá conter saídas parciais. A mensagem `Analise concluida` no console indica que todas as etapas terminaram.
