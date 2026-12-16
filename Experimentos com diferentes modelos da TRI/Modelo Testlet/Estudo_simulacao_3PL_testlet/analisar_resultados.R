# Analise descritiva: le os ajustes existentes, sem reestimar ou alterar modelos.
if (.Platform$OS.type=="windows")Sys.setlocale("LC_CTYPE",".UTF-8")
stopifnot(requireNamespace("mirt",quietly=TRUE))
arg<-grep("^--file=",commandArgs(FALSE),value=TRUE)
pasta<-dirname(normalizePath(sub("^--file=","",arg[1]),mustWork=TRUE))
saida<-file.path(pasta,"resultados")
csv<-function(x,f)write.csv(x,file.path(saida,f),row.names=FALSE,fileEncoding="UTF-8",na="NA")
s<-read.csv(file.path(saida,"resumo_cenarios.csv"))
m<-read.csv(file.path(saida,"metricas_recuperacao.csv"))
stopifnot(nrow(s)==9L,nrow(m)==36L,all(s$n_itens==30L),all(s$replica==1L))
tempos<-do.call(rbind,lapply(s$cenario,function(id){
  mod<-readRDS(file.path(saida,id,"modelo.rds"));tt<-mod@time
  data.frame(cenario=id,tempo_E_s=unname(tt["Estep"]),tempo_M_s=unname(tt["Mstep"]),
    tempo_EM_s=unname(tt["Estep"]+tt["Mstep"]),tempo_SE_s=unname(tt["SE"]))
}))
s<-merge(s,tempos,by="cenario",sort=TRUE)
csv(s,"tempos_detalhados.csv")
fatores<-c(numero_testlets="n_testlets",tamanho_testlet="tamanho_testlet",respondentes="n_respondentes")
resumos<-list();longos<-list()
for(f in names(fatores))for(nivel in sort(unique(s[[fatores[[f]]]]))) {
  ss<-s[s[[fatores[[f]]]]==nivel,];mm<-m[m$cenario%in%ss$cenario,]
  linha<-data.frame(fator=f,nivel=nivel,n_cenarios=nrow(ss),
    tempo_medio_s=mean(ss$tempo_total_s),ciclos_medios=mean(ss$iteracoes),
    tempo_EM_medio_s=mean(ss$tempo_EM_s),tempo_SE_medio_s=mean(ss$tempo_SE_s))
  for(param in c("a","b","c","variancia_testlet")) {
    x<-mm[mm$parametro==param,]
    linha[[paste0("RMSE_",param)]]<-mean(x$RMSE)
    longos[[length(longos)+1]]<-data.frame(fator=f,nivel=nivel,parametro=param,
      n_cenarios=nrow(x),RMSE_medio_cenarios=mean(x$RMSE),MAE_medio_cenarios=mean(x$MAE),
      erro_medio_cenarios=mean(x$erro_medio),
      RMSE_agrupado_parametros=sqrt(weighted.mean(x$RMSE^2,x$n)),
      correlacao_media=if(all(is.na(x$correlacao)))NA_real_ else mean(x$correlacao,na.rm=TRUE))
  }
  resumos[[length(resumos)+1]]<-linha
}
r<-do.call(rbind,resumos);csv(r,"resumo_por_fator.csv")
csv(do.call(rbind,longos),"metricas_por_fator.csv")
v<-do.call(rbind,lapply(s$cenario,function(id){
  x<-read.csv(file.path(saida,id,"recuperacao_variancias.csv"));cbind(cenario=id,x)
}))
v<-merge(v,s[,c("cenario","n_testlets","tamanho_testlet","n_respondentes")],by="cenario")
csv(v,"variancias_todos_cenarios.csv")
est_se<-aggregate(v[,c("estimativa","erro_padrao")],list(tamanho_testlet=v$tamanho_testlet),mean)
csv(est_se,"variancias_por_tamanho.csv")
fmt<-function(x,d=3)formatC(x,format="f",digits=d,decimal.mark=",")
txt<-c("# Análise descritiva do quadrado latino","",
  "A relação mais consistente nesta execução foi a associação de testlets maiores com melhor recuperação das variâncias testlet e menor tempo de computação. Cinco testlets demandaram mais tempo do que um ou três. O aumento de respondentes melhorou a recuperação da discriminação em relação a N=500, mas não produziu melhora uniforme nos demais parâmetros.","",
  "## Como ler as comparações","",
  "Cada nível de um fator aparece em três cenários, uma vez com cada nível dos outros dois fatores. A tabela usa a média aritmética dos RMSE desses três cenários e a média dos tempos totais. Não é o RMSE calculado entre réplicas nem a raiz da média dos erros quadráticos reunidos. Para consulta, `metricas_por_fator.csv` também fornece o RMSE agrupado, ponderado pela quantidade de parâmetros de cada cenário. Os mesmos 30 itens e parâmetros verdadeiros são usados em todos os testes.","",
  "|Fator|Nível|RMSE a|RMSE b|RMSE c|RMSE variâncias|Tempo médio (s)|Ciclos médios|",
  "|---|---:|---:|---:|---:|---:|---:|---:|")
rotulos<-c(numero_testlets="Número de testlets",tamanho_testlet="Itens por testlet",respondentes="Respondentes")
for(i in seq_len(nrow(r)))txt<-c(txt,paste0("|",rotulos[r$fator[i]],"|",r$nivel[i],"|",
  paste(c(fmt(r$RMSE_a[i]),fmt(r$RMSE_b[i]),fmt(r$RMSE_c[i]),fmt(r$RMSE_variancia_testlet[i]),
    fmt(r$tempo_medio_s[i],1),fmt(r$ciclos_medios[i],1)),collapse="|"),"|"))
txt<-c(txt,"","## Número de testlets","",
  "A média do RMSE de a foi semelhante com um e três testlets (0,148 e 0,147), aumentando para 0,173 com cinco. Para c, houve aumento de 0,057 para 0,063 e 0,068. Para b não houve tendência monotônica (0,334; 0,371; 0,348). A recuperação da variância também não piorou monotonicamente: 0,234; 0,451; 0,291. O valor elevado com três testlets é fortemente influenciado por C04, cujo RMSE das variâncias foi 0,800.","",
  "O tempo médio aumentou de 59,8 s para 102,9 s e 139,7 s: cinco testlets custaram cerca de 2,34 vezes o tempo de um. Isso não decorreu de mais ciclos, pois as médias foram 625, 628 e 516. A decomposição interna do pacote mostra aumento tanto do custo acumulado do EM quanto do cálculo dos SE, compatível com mais efeitos específicos e parâmetros de variância, mesmo com o total de itens fixo.","",
  "## Tamanho dos testlets","",
  "O RMSE médio das variâncias caiu de 0,523 com dois itens para 0,247 com quatro e 0,205 com seis: redução de aproximadamente 61% entre dois e seis itens. A conclusão descritiva também se mantém usando o RMSE agrupado. A organização oferece mais respostas por estímulo para distinguir o efeito compartilhado do testlet, uma interpretação coerente com o padrão observado; não é uma demonstração causal com esta única execução.","",
  "Os testlets de dois itens exigiram, em média, 1.158 ciclos e 175,4 s. Com quatro itens, foram 405 ciclos e 77,1 s; com seis, 205 ciclos e 49,8 s. A redução de tempo entre dois e seis itens foi de aproximadamente 72%, acompanhando a redução de ciclos. A recuperação dos parâmetros dos itens não acompanhou uma tendência uniforme: a ficou entre 0,151 e 0,160; c, entre 0,060 e 0,064; b teve o menor RMSE com quatro itens (0,319), seguido por seis (0,351) e dois (0,383). Portanto, a associação mais forte do tamanho ocorreu na variância e na convergência computacional.","",
  "## Número de respondentes","",
  "Para a, o RMSE médio caiu de 0,173 em N=500 para 0,146 em N=1.000, ficando em 0,150 em N=2.000. Em relação a 500 respondentes, as reduções foram de aproximadamente 15% e 13%. A recuperação da variância foi melhor em N=2.000 (0,234) que em N=500 (0,356) ou N=1.000 (0,386). O resultado de N=1.000 foi influenciado por C04.","",
  "Para b e c, N=2.000 teve os maiores RMSE médios (0,391 e 0,071). Isso não sustenta a conclusão de que mais respondentes prejudiquem a estimação. Cada tamanho amostral aparece em combinações distintas de número e tamanho dos testlets, com dados simulados diferentes; efeitos de interação e flutuação de uma réplica não são separados pelo desenho. C07, com cinco testlets de dois itens e N=2.000, apresentou os maiores RMSE de b (0,427) e c (0,079).", "",
  "O tempo médio aumentou com N: 76,7 s; 99,8 s; 125,9 s. A multiplicação da amostra por quatro aumentou o tempo médio em cerca de 64%, e não quatro vezes, porque os ciclos médios caíram de 741 para 636 e 392. O tempo médio registrado especificamente no cálculo dos SE aumentou de aproximadamente 8,3 s para 15,7 s e 30,2 s. O custo total mistura o trabalho por ciclo, a quantidade de ciclos e o cálculo da informação.","",
  "## Recuperação não se resume à convergência","",
  "Todos os nove modelos convergiram e forneceram SE pelos critérios registrados. Nenhuma informação singular ou indefinida foi observada; tampouco houve variância no limite registrado. Isso descreve esta execução, sem estimar taxas de falha ou cobertura dos SE.","",
  "C04 (três testlets de dois itens, N=1.000) ilustra a distinção: as variâncias verdadeiras de 0,8 foram estimadas como 2,054, 0,236 e 0,624, com SE de 0,816, 0,736 e 0,318. C01 estimou a variância em 0,332, com SE de 1,024. Portanto, uma matriz invertível pode coexistir com recuperação fraca e grande incerteza.","",
  "A ordenação dos itens por dificuldade foi bem recuperada (correlações entre 0,918 e 0,969), mas b apresentou erro médio positivo em todos os cenários (0,081 a 0,193). Para c, o erro médio também foi sempre positivo (0,019 a 0,041), e as correlações entre valores verdadeiros e estimados foram baixas (-0,085 a 0,385). A discriminação teve correlações entre 0,773 e 0,903. Assim, alta correlação de b não elimina o deslocamento sistemático observado, e a recuperação de c merece atenção mesmo sem falhas numéricas. Esses erros médios entre itens não são estimativas de viés Monte Carlo.","",
  "C07 foi o cenário mais demorado (244,25 s); C06, com três testlets de seis itens e N=500, foi o mais rápido (32,71 s). Os maiores números de ciclos ocorreram em C04 (1.380) e C01 (1.365), ambos com testlets de dois itens. Não se deve atribuir o custo apenas a N ou à quantidade de parâmetros.","",
  "## Limites e leitura prática","",
  "O padrão observado favorece blocos de quatro ou seis itens para recuperar as variâncias e reduzir o esforço do algoritmo. Para a, sair de 500 respondentes foi favorável. A recuperação de b e c não apresentou uma resposta uniforme ao tamanho amostral. Essas são associações exploratórias, sem testes de significância ou recomendação de desenho ótimo.","",
  "O número de itens independentes é necessariamente 30-K*m. Assim, variar o número ou o tamanho dos testlets também altera a proporção do teste afetada pelos efeitos específicos. O quadrado equilibra os níveis dos fatores, mas não permite estimar separadamente suas interações; uma única réplica não permite generalizar os padrões nem avaliar cobertura, viés e variabilidade Monte Carlo. Os tempos também dependem da máquina e da carga durante a execução.","",
  "## Arquivos","",
  "[Resumo por fator](resumo_por_fator.csv), [métricas completas por fator](metricas_por_fator.csv), [tempos detalhados](tempos_detalhados.csv), [variâncias de todos os cenários](variancias_todos_cenarios.csv) e [relatório dos cenários](RELATORIO.md). A análise somente lê os ajustes existentes: não altera modelos, SE ou critérios de estimação.")
writeLines(enc2utf8(txt),file.path(saida,"ANALISE_QUADRADO_LATINO.md"),useBytes=TRUE)
print(r,digits=5)
message("Analise descritiva salva; ajustes originais preservados.")
