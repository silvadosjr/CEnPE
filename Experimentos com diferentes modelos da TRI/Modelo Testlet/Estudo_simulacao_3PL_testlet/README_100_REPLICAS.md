# Quadrado latino com 100 réplicas por cenário

São **900 ajustes: nove cenários × 100 réplicas**, com 30 itens por teste.
O desenho, o banco fixo de parâmetros verdadeiros, a variância testlet de 0,8,
as prioris, a quadratura, a tolerância e o limite de ciclos seguem o estudo
anterior. Não há correções da informação, regularização adicional ou novas
tentativas para resgatar ajustes sem convergência ou sem SE.

Os nove ajustes anteriores são copiados para a réplica 1, após conferir
configuração, sementes e dimensões; os arquivos de modelo são conferidos por
hash MD5. As réplicas 2 a 100 geram novas habilidades, efeitos testlet e
respostas. Os resultados anteriores e sua análise permanecem em `resultados/`;
a ampliação usa **`resultados_100_replicas/`**.

## Reproduzir e acompanhar

```sh
Rscript --vanilla estudo_100_replicas.R --processos=4
```

As 900 réplicas foram concluídas em 19/12/2026. Para reproduzir a análise final,
sem ajustar novamente os modelos:

```sh
Rscript analisar_100_replicas.R
```

Também aceita executar o arquivo inteiro por `source(..., encoding="UTF-8")`.
Requer R e mirt. O programa usa quatro processos independentes por padrão,
com paralelismo interno do mirt desativado. `--processos=1` permite execução
sequencial. O número de processos pode mudar ao retomar uma execução.

- `--preparar`: valida as 900 tarefas e importa a réplica 1, sem novos ajustes.
- `--consolidar`: atualiza as tabelas e o relatório a partir dos status salvos.
- `--limite=4`: executa no máximo quatro tarefas pendentes e termina; executar
  depois sem esse argumento retoma o restante.

O programa aleatoriza a ordem dos cenários dentro de cada rodada de réplicas,
com semente 20261217. A semente dos dados é `445000 + 9*(réplica-1) + cenário`,
em que cenário é o inteiro de 1 a 9. Há 900 sementes distintas. O banco de
30 itens usa a mesma semente 20261216 do piloto. As sementes estão no arquivo
`plano_replicas.csv` e não dependem da atribuição das tarefas aos processos.

O script atualiza as tabelas e `RELATORIO_100_REPLICAS.md` após cada lote de
até quatro ajustes. Os status individuais são gravados por renomeação ao
terminar a réplica. Uma interrupção preserva todas as réplicas finalizadas;
ao retomar, apenas tarefas sem status final são executadas. Erros e falta de
convergência também são resultados finais e não são repetidos automaticamente.

Para pausar com encerramento normal, crie um arquivo vazio chamado `PARAR`
na pasta `resultados_100_replicas/`. O programa termina o lote em andamento e
para. Remova esse arquivo antes de retomar. A pasta `execucao.lock` impede
duas instâncias simultâneas; contém o PID do controlador. Se o processo for
encerrado à força ou o computador reiniciar, verifique se aquele PID já não
está executando antes de remover a trava e relançar o script.

A execução exige que o computador permaneça ligado. Pelo piloto, os 891 novos
ajustes corresponderiam a aproximadamente 25 horas sequenciais. Quatro
processos podem reduzir a duração de parede, mas não se deve assumir uma
redução exata para um quarto. Carga da máquina e dificuldades de estimação
variam entre réplicas. A configuração de processos e o tempo de CPU são
registrados, pois o tempo de parede sob concorrência difere do piloto.

## Métricas Monte Carlo

A recuperação usa estimativas de modelos convergidos, incluindo os que não
fornecem SE. Cada resumo informa o número de réplicas efetivamente disponível.
Modelos sem convergência têm estimativas preservadas nos registros individuais
e nas tabelas completas, e são excluídos da recuperação Monte Carlo principal.

Por parâmetro de item ou variância testlet são calculados viés, RMSE, MAE,
desvio-padrão empírico, SE médio e cobertura. Por família de parâmetros e
cenário, o viés reúne erros de todos os itens/testlets e réplicas válidas; o
RMSE é a raiz da média dos erros quadráticos. A média dos RMSE por réplica
também é fornecida com nome distinto.

Os erros Monte Carlo de viés e RMSE usam a réplica como unidade independente,
com médias de erros ou erros quadráticos dentro de cada réplica. Isso evita
tratar os 30 itens da mesma réplica como observações independentes. O erro
Monte Carlo do RMSE usa aproximação delta.

IC 95%: Wald para a e b, com método delta para b=-d/a; intervalo no logit de c
e na escala log da variância, transformados de volta. São as mesmas escalas
de SE do estudo e aproximações locais da estimação penalizada. A cobertura é
condicional a convergência, informação positiva e não singular, SE finitos e
ausência de variância na fronteira pelo critério original. Os denominadores
de IC e os números de réplicas elegíveis são informados; IC indisponível não
é classificado como falha de cobertura.

As taxas de convergência usam todas as réplicas finalizadas, incluindo erros.
A informação singular é contada entre diagnósticos conhecidos, com quantidade
de casos indeterminados registrada separadamente. Intervalos de Wilson são
fornecidos para convergência e cobertura por parâmetro. A cobertura das
famílias é a média das coberturas por réplica, com erro Monte Carlo entre
réplicas. Todos os resultados permanecem condicionais ao banco fixo de itens.

## Saídas da ampliação

- `RELATORIO_100_REPLICAS.md`: progresso e resumo automaticamente atualizado.
- `cenarios.csv`, `plano_replicas.csv`, `configuracao.rds`, `sessionInfo.txt`.
- `execucao.csv`: PID, processos, início, última atualização e estado do controlador.
- `workers.log`: mensagens e erros dos processos de estimação.
- `resumo_replicas.csv`: um registro por réplica finalizada, com tempo, origem,
  convergência, erros, informação, fronteira e disponibilidade de SE.
- `resumo_cenarios.csv`: contagens, taxas e distribuição dos tempos por cenário.
- `replicas_problemas_informacao.csv`: identificação dos casos problemáticos.
- `metricas_por_replica.csv`: as métricas descritivas dentro de cada réplica.
- `parametros_todas_replicas.csv`: verdadeiros, estimativas, SE, IC e elegibilidade.
- `recuperacao_por_parametro.csv`: recuperação entre réplicas, item a item e
  variância a variância.
- `resumo_recuperacao.csv`: viés, RMSE, dispersão, cobertura e erros Monte Carlo
  por cenário e família.
- `Cxx/replica_yyy/`: dados, mapa dos itens, modelo, informação, autovalores,
  vcov, parâmetros, métricas, avisos e status de cada ajuste.

`motor_100_replicas.R` contém a geração e a estimação originais, com saída por
réplica e controle de processos. Seu hash faz parte da configuração para
evitar misturar versões ao retomar. `consolidar_100_replicas.R` apenas lê e
resume os ajustes existentes. Relatórios com menos de 900 ajustes são
explicitamente marcados como parciais.

A análise final está em
[analise_100_replicas/ANALISE_RESULTADOS.md](analise_100_replicas/ANALISE_RESULTADOS.md).
Ela usa todas as 900 réplicas e substitui a análise parcial de 67 réplicas por
cenário: tabelas, gráficos, interpretação e metadados foram sobrescritos.
`comparacao_com_parcial.csv` registra apenas a comparação dos resumos numéricos
dos fatores, para verificar a estabilidade dos achados anteriores.
