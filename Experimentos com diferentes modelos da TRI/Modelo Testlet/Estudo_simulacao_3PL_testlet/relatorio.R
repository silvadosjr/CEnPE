# Execute depois de estudo.R para consolidar o quadrado latino.
if (.Platform$OS.type == "windows") Sys.setlocale("LC_CTYPE", ".UTF-8")
arg <- grep("^--file=", commandArgs(FALSE), value = TRUE)
pasta <- dirname(normalizePath(sub("^--file=", "", arg[1]), mustWork = TRUE))
saida <- file.path(pasta, "resultados")
s <- read.csv(file.path(saida, "resumo_cenarios.csv"))
m <- read.csv(file.path(saida, "metricas_recuperacao.csv"))
stopifnot(nrow(s) == 9L, !anyDuplicated(s$cenario), all(s$n_itens == 30L),
  all(s$replica == 1L), all(s$n_independentes == 30L-s$n_testlets*s$tamanho_testlet),
  all(table(s$n_testlets,s$n_respondentes)==1L),
  all(table(s$tamanho_testlet,s$n_respondentes)==1L),
  all(is.finite(s$tempo_total_s)))
referencia <- NULL
for (i in seq_len(nrow(s))) {
  d <- readRDS(file.path(saida, s$cenario[i], "dados.rds"))
  stopifnot(ncol(d$respostas)==30L, nrow(d$respostas)==s$n_respondentes[i],
    all(d$respostas %in% 0:1), length(d$specific)==30L,
    sum(is.na(d$specific))==s$n_independentes[i],
    all(table(d$specific)==s$tamanho_testlet[i]))
  if(is.null(referencia))referencia <- d$itens
  stopifnot(identical(referencia,d$itens))
  if(s$status[i]=="erro")next
  p <- read.csv(file.path(saida,s$cenario[i],"recuperacao_itens.csv"))
  v <- read.csv(file.path(saida,s$cenario[i],"recuperacao_variancias.csv"))
  stopifnot(nrow(p)==90L,nrow(v)==s$n_testlets[i],
    isTRUE(all.equal(p$verdadeiro,as.vector(t(d$itens)))))
  if(s$SE_disponiveis[i])stopifnot(all(is.finite(c(p$erro_padrao,v$erro_padrao))))
  hi <- file.path(saida,s$cenario[i],"informacao.rds")
  if(file.exists(hi)) {
    H <- readRDS(hi)
    stopifnot(is.matrix(H),nrow(H)==90L+s$n_testlets[i],ncol(H)==nrow(H))
    if(all(is.finite(H))) {
      ev <- eigen((H+t(H))/2,symmetric=TRUE,only.values=TRUE)$values
      stopifnot(isTRUE(all.equal(min(ev),s$autovalor_min[i])),
        sum(ev<0)==s$n_autovalores_negativos[i])
    }
  }
}
stopifnot(nrow(m)==4L*sum(s$status!="erro"), all(is.finite(m$RMSE)), all(is.finite(m$MAE)))
cores <- c("500"="#3283a8","1000"="#57a773","2000"="#e39445")
rotulos <- paste0(s$cenario,ifelse(!is.na(s$convergiu)&s$convergiu,"","*"))
png(file.path(saida,"recuperacao_RMSE.png"),width=1400,height=1000,res=130)
par(mfrow=c(2,2),mar=c(5,4,3,1))
for(p in c("a","b","c","variancia_testlet")) {
  x <- m[m$parametro==p,];y<-x$RMSE[match(s$cenario,x$cenario)]
  barplot(y,names.arg=rotulos,las=2,col=cores[as.character(s$n_respondentes)],
    ylab="RMSE entre parametros",main=p,ylim=c(0,max(y,na.rm=TRUE)*1.35))
  legend("topright",paste0("N=",names(cores)),fill=cores,bty="n",cex=.8)
}
dev.off()
png(file.path(saida,"tempo_cenarios.png"),width=1400,height=700,res=130)
par(mar=c(5,4,3,1))
barplot(s$tempo_total_s,names.arg=rotulos,las=2,col=cores[as.character(s$n_respondentes)],
  ylab="Tempo total (segundos)",main="Quadrado latino: 30 itens por teste",
  ylim=c(0,max(s$tempo_total_s)*1.2))
legend("topright",paste0("N=",names(cores)),fill=cores,bty="n")
dev.off()
formatar <- function(x)ifelse(is.na(x),"indeterminado",ifelse(x,"sim","nao"))
nomes <- function(x)if(length(x))paste(x,collapse=", ") else "nenhum"
txt <- c("# Resultados: quadrado latino do 3PL com efeitos testlet","",
  sprintf("Nove cenários, uma réplica por cenário e 30 itens por teste. Convergência: %d/9; erros-padrão disponíveis: %d/9; SE utilizáveis segundo os critérios registrados: %d/9.",
    sum(s$convergiu,na.rm=TRUE),sum(s$SE_disponiveis),sum(s$SE_utilizaveis)),"",
  "O número de testlets (1, 3, 5) define as linhas; o tamanho (2, 4, 6) define as colunas; o número de respondentes (500, 1.000, 2.000) é o tratamento do quadrado. Itens independentes = 30 - número de testlets × tamanho. Os mesmos parâmetros dos 30 itens são usados em todos os cenários; muda a organização dos itens em testlets.","",
  "Execução aleatorizada com semente 20261217. Estimação original: Oakes, 31 pontos, TOL=1e-4 e até 1.500 ciclos. Não foram aplicadas correções da informação, pseudoinversas, regularização adicional ou tentativas de resgate dos casos problemáticos.","",
  "## Tempo e problemas de informação","",
  sprintf("Tempo acumulado: %.2f minutos; mínimo %.2f s e máximo %.2f s por cenário. Tempo de ajuste inclui cálculo da informação e SE; tempo total inclui geração, ajuste e exportações do cenário.",
    sum(s$tempo_total_s)/60,min(s$tempo_total_s),max(s$tempo_total_s)),"",
  paste0("Informação singular: ",nomes(s$cenario[which(s$informacao_singular)]),"."),
  paste0("Informação indefinida: ",nomes(s$cenario[s$diagnostico_informacao=="indefinida"]),"."),
  paste0("Singularidade indeterminada: ",nomes(s$cenario[is.na(s$informacao_singular)]),"."),
  paste0("Variância testlet na fronteira (<=1,01e-4): ",nomes(s$cenario[which(s$variancia_na_fronteira)]),"."),"",
  "Informação indefinida e informação singular são diagnósticos diferentes. Singularidade numérica usa razão entre autovalores mínimo e máximo em módulo <=1e-10. SE utilizáveis exigem convergência, informação positiva e não singular, covariância positiva definida, SE finitos e nenhuma variância testlet no limite registrado.","",
  "|Cenário|Testlets|Tamanho|Independentes|N|Ordem|Tempo (s)|Convergiu|Diagnóstico|SE disponíveis|",
  "|---|---:|---:|---:|---:|---:|---:|---|---|---|")
for(i in seq_len(nrow(s)))txt<-c(txt,with(s[i,],sprintf("|%s|%d|%d|%d|%d|%d|%.2f|%s|%s|%s|",
  cenario,n_testlets,tamanho_testlet,n_independentes,n_respondentes,ordem_execucao,
  tempo_total_s,formatar(convergiu),diagnostico_informacao,formatar(SE_disponiveis))))
txt<-c(txt,"","![Tempo por cenário](tempo_cenarios.png)","","## Recuperação dos parâmetros","",
  "|Cenário|RMSE a|RMSE b|RMSE c|RMSE variâncias|","|---|---:|---:|---:|---:|")
for(id in s$cenario) {
  mm<-m[m$cenario==id,];z<-mm$RMSE[match(c("a","b","c","variancia_testlet"),mm$parametro)]
  txt<-c(txt,sprintf("|%s|%.4f|%.4f|%.4f|%.4f|",id,z[1],z[2],z[3],z[4]))
}
txt<-c(txt,"","![RMSE por cenário](recuperacao_RMSE.png)","",
  "Nos gráficos, um asterisco no cenário indica falta de convergência; suas métricas são apenas o registro do ponto retornado pelo algoritmo.","",
  "Tabelas completas: [metricas_recuperacao.csv](metricas_recuperacao.csv), [resumo_cenarios.csv](resumo_cenarios.csv) e [cenarios_problemas_informacao.csv](cenarios_problemas_informacao.csv). Cada pasta Cxx contém dados, modelo, sintaxe, informação, autovalores, parâmetros, SE, métricas e avisos.","",
  "## Limites da interpretação","",
  "As métricas são descritivas de uma réplica: não estimam viés Monte Carlo, cobertura ou taxas de falha. Não se separam interações entre os três fatores. A quantidade de itens independentes varia necessariamente com o número e o tamanho dos testlets; não é um fator independente. C09 tem todos os itens em testlets. Estimativas sem convergência são preservadas e sinalizadas, sem serem tratadas como recuperação válida. Os SE pertencem à estimação penalizada pelas prioris originais.","",
  sprintf("Validação automática: nove cenários, 30 itens por teste, equilíbrio do quadrado, organização dos testlets, mesmos parâmetros verdadeiros e %d linhas de métricas. Falhas de execução: %d.",nrow(m),sum(s$status=="erro")))
writeLines(enc2utf8(txt),file.path(saida,"RELATORIO.md"),useBytes=TRUE)
message("Relatorio e verificacoes concluidos.")
