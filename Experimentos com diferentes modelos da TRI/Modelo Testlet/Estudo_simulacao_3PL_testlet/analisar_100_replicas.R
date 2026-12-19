# Analise final de 100 replicas por cenario; somente le os ajustes existentes.
# Rscript analisar_100_replicas.R
if(.Platform$OS.type=="windows")Sys.setlocale("LC_CTYPE",".UTF-8")
arg<-grep("^--file=",commandArgs(FALSE),value=TRUE)
pasta<-dirname(normalizePath(sub("^--file=","",arg[1]),mustWork=TRUE))
raiz<-file.path(pasta,"resultados_100_replicas")
plano<-read.csv(file.path(raiz,"cenarios.csv"))
ss<-do.call(rbind,lapply(list.files(raiz,"^status.rds$",recursive=TRUE,full.names=TRUE),readRDS))
completas<-vapply(seq_len(100L),function(r)all(plano$cenario%in%ss$cenario[ss$replica==r]),logical(1))
prefixo<-if(all(completas))100L else which(!completas)[1]-1L
R<-100L
stopifnot(prefixo==100L,nrow(ss)==900L)
destino<-file.path(pasta,"analise_100_replicas")
anterior_fator<-file.path(destino,"resumo_por_fator.csv")
parcial<-if(file.exists(anterior_fator))read.csv(anterior_fator) else NULL
anterior_config<-file.path(destino,"configuracao_analise.rds")
era_parcial<-file.exists(anterior_config)&&readRDS(anterior_config)$replicas_por_cenario<100L
source(file.path(pasta,"consolidar_100_replicas.R"),encoding="UTF-8")
consolidar_100(raiz,plano)
consolidar_100(raiz,plano,limite_replica=R,destino_resumos=destino)
csv<-function(x,n)write.csv(x,file.path(destino,n),row.names=FALSE,na="NA",fileEncoding="UTF-8")
s<-read.csv(file.path(destino,"resumo_cenarios.csv"))
st<-read.csv(file.path(destino,"resumo_replicas.csv"))
m<-read.csv(file.path(destino,"resumo_recuperacao.csv"))
p<-read.csv(file.path(destino,"parametros_todas_replicas.csv"))
unidades<-read.csv(file.path(destino,"recuperacao_por_parametro.csv"))
stopifnot(nrow(st)==9L*R,all(table(st$cenario)==R),!anyDuplicated(paste(st$cenario,st$replica)),
  nrow(m)==36L,all(st$n_itens==30L),all(st$replica<=R))
stopifnot(all(st$semente==445000L+9L*(st$replica-1L)+as.integer(sub("C","",st$cenario))),
  all(is.finite(st$tempo_total_s)),sum(st$origem=="piloto")==9L,
  all(st$SE_utilizaveis<=st$SE_disponiveis),
  all(st$convergiu[st$SE_utilizaveis]%in%TRUE))
for(i in seq_len(nrow(st))) {
  x<-p[p$cenario==st$cenario[i]&p$replica==st$replica[i],]
  if(st$status[i]!="erro")stopifnot(nrow(x)==90L+st$n_testlets[i])
}
validos<-p[p$convergiu%in%TRUE & is.finite(p$estimativa),]
for(i in seq_len(nrow(m))) {
  x<-validos[validos$cenario==m$cenario[i]&validos$parametro==m$parametro[i],]
  stopifnot(abs(sqrt(mean(x$erro^2))-m$RMSE[i])<1e-10,
    length(unique(x$replica))==m$replicas_convergidas[i])
}
# Comparacao SE versus dispersao usando somente as MESMAS replicas elegiveis.
eligiveis<-validos[validos$IC_elegivel,]
comparacao_SE<-do.call(rbind,lapply(split(eligiveis,interaction(eligiveis$cenario,eligiveis$parametro,drop=TRUE)),function(x){
  desvios<-vapply(split(x$estimativa,x$item),sd,numeric(1))
  data.frame(cenario=x$cenario[1],parametro=x$parametro[1],SE_medio=mean(x$erro_padrao),
    DP_empirico_medio_elegiveis=mean(desvios),razao_SE_DP=mean(x$erro_padrao)/mean(desvios))
}))
csv(comparacao_SE,"comparacao_SE_DP_mesmas_replicas.csv")
fatores<-c(numero_testlets="n_testlets",tamanho_testlet="tamanho_testlet",respondentes="n_respondentes")
f<-list()
for(nome in names(fatores))for(nivel in sort(unique(s[[fatores[[nome]]]]))) {
  z<-s[s[[fatores[[nome]]]]==nivel,];mm<-m[m$cenario%in%z$cenario,]
  linha<-data.frame(fator=nome,nivel=nivel,tempo_novas_medio_s=mean(z$tempo_novas_medio_s),
    taxa_convergencia=sum(z$convergiram)/sum(z$replicas_finalizadas),
    taxa_SE_utilizaveis=sum(z$SE_utilizaveis)/sum(z$replicas_finalizadas))
  for(par in c("a","b","c","variancia_testlet")) {
    x<-mm[mm$parametro==par,]
    # Peso igual para os tres cenarios, preservando o equilibrio do quadrado.
    rmse<-sqrt(mean(x$RMSE^2))
    linha[[paste0("RMSE_",par)]]<-rmse
    linha[[paste0("vies_",par)]]<-mean(x$vies)
    linha[[paste0("MCSE_RMSE_",par)]]<-sqrt(sum((x$RMSE/(3*rmse))^2*x$MCSE_RMSE^2))
  }
  f[[length(f)+1]]<-linha
}
f<-do.call(rbind,f);csv(f,"resumo_por_fator.csv")
if(era_parcial&&!is.null(parcial)) {
  cp<-merge(parcial,f,by=c("fator","nivel"),suffixes=c("_parcial","_final"))
  csv(cp,"comparacao_com_parcial.csv")
}
tempos<-data.frame(cenario=st$cenario,replica=st$replica,n_testlets=st$n_testlets,
  tamanho_testlet=st$tamanho_testlet,n_respondentes=st$n_respondentes,origem=st$origem,
  iteracoes=st$iteracoes,tempo_s=st$tempo_total_s,tempo_CPU_s=st$tempo_CPU_s)
csv(tempos,"tempos_incluidos.csv")
png(file.path(destino,"recuperacao_por_amostra.png"),width=1300,height=1000,res=130)
par(mfrow=c(2,2),mar=c(4,4,3,1))
nf<-f[f$fator=="respondentes",]
for(par in c("a","b","c","variancia_testlet")) {
  y<-nf[[paste0("RMSE_",par)]];ep<-nf[[paste0("MCSE_RMSE_",par)]]
  plot(nf$nivel,y,type="b",pch=19,col="#2878A0",xlab="Respondentes",ylab="RMSE equilibrado",
    main=par,ylim=c(0,max(y+1.96*ep)*1.15),xaxt="n")
  axis(1,at=nf$nivel)
  arrows(nf$nivel,y-1.96*ep,nf$nivel,y+1.96*ep,angle=90,code=3,length=.05,col="#2878A0")
}
dev.off()
png(file.path(destino,"tempo_por_fator.png"),width=1500,height=550,res=130)
par(mfrow=c(1,3),mar=c(4,4,3,1))
titulos<-c(numero_testlets="Numero de testlets",tamanho_testlet="Itens por testlet",respondentes="Respondentes")
lim<-max(f$tempo_novas_medio_s)/60*1.1
for(nome in names(fatores)) {
  z<-f[f$fator==nome,]
  barplot(z$tempo_novas_medio_s/60,names.arg=z$nivel,col="#2878A0",ylim=c(0,lim),
    xlab=titulos[nome],ylab="Tempo medio (min)",main=titulos[nome])
}
dev.off()
fmt<-function(x,d=3)formatC(x,format="f",digits=d,decimal.mark=",")
pct<-function(x)paste0(fmt(100*x,1),"%")

valor<-function(fator,nivel,coluna)f[f$fator==fator&f$nivel==nivel,coluna]
rmseN<-function(n,par)valor("respondentes",n,paste0("RMSE_",par))
rmseM<-function(n,par)valor("tamanho_testlet",n,paste0("RMSE_",par))
reducoes<-data.frame(parametro=c("a","b","c","variancia_testlet"))
reducoes$RMSE_N500<-vapply(reducoes$parametro,function(par)rmseN(500,par),numeric(1))
reducoes$RMSE_N2000<-vapply(reducoes$parametro,function(par)rmseN(2000,par),numeric(1))
reducoes$reducao_relativa<-1-reducoes$RMSE_N2000/reducoes$RMSE_N500
csv(reducoes,"efeito_tamanho_amostral.csv")
cov_familia<-do.call(rbind,lapply(split(m,m$parametro),function(x)data.frame(
  parametro=x$parametro[1],cobertura_min=min(x$cobertura_condicional),
  cobertura_max=max(x$cobertura_condicional),vies_min=min(x$vies),vies_max=max(x$vies))))
csv(cov_familia,"faixas_cobertura_vies.csv")
piores<-unidades[order(unidades$cobertura),c("cenario","item","parametro","verdadeiro","vies","RMSE","cobertura","n_IC")]
csv(piores,"cobertura_por_parametro_ordenada.csv")
falhas<-st[st$status!="concluido",c("cenario","replica","status","iteracoes","erro")]
csv(falhas,"falhas_estimacao.csv")
execucao<-read.csv(file.path(raiz,"execucao.csv"))
stopifnot(execucao$estado[1]=="concluida")
inicio<-as.POSIXct(strptime(execucao$inicio[1],"%Y-%m-%dT%H:%M:%S%z"))
fim<-as.POSIXct(strptime(execucao$atualizado[1],"%Y-%m-%dT%H:%M:%S%z"))
horas_parede<-as.numeric(difftime(fim,inicio,units="hours"))
cfg<-readRDS(file.path(raiz,"configuracao.rds"))
stopifnot(identical(unname(tools::md5sum(file.path(pasta,"motor_100_replicas.R"))),cfg$motor_md5))
nomevar<-c(a="a",b="b",c="c",variancia_testlet="variâncias testlet")
nc01<-falhas$replica[falhas$cenario=="C01"&falhas$status=="nao_convergiu"]
nc07<-falhas$replica[falhas$cenario=="C07"&falhas$status=="nao_convergiu"]
texto<-c("# Análise final: quadrado latino com 100 réplicas por cenário","",
  sprintf("**Execução concluída: 900 ajustes, 100 réplicas em cada um dos nove cenários, com 30 itens por teste.** Análise atualizada em %s. Este relatório substitui a análise parcial de 67 réplicas.",
    format(Sys.time(),"%Y-%m-%d %H:%M:%S %z")),"",
  "Os mesmos parâmetros verdadeiros dos 30 itens são usados em todos os cenários. A réplica 1 reaproveita os nove ajustes do piloto; as 99 seguintes geram novos respondentes, efeitos testlet e respostas. Os dados e modelos originais não foram alterados ou reestimados na análise. Não houve correção da informação, regularização adicional ou novas tentativas para resgatar casos problemáticos.","",
  "## Principais resultados","",
  sprintf("Convergiram %d/900 ajustes (%s); %d/900 (%s) forneceram SE utilizáveis pelos critérios registrados. Houve %d casos de informação singular, %d de informação indefinida e %d diagnóstico indeterminado. Os principais padrões da análise parcial se mantiveram: mais respondentes melhoraram a recuperação de a, b e das variâncias; testlets maiores favoreceram principalmente as variâncias e o custo; a recuperação de c permaneceu limitada.",
    sum(s$convergiram),pct(sum(s$convergiram)/900),sum(s$SE_utilizaveis),pct(sum(s$SE_utilizaveis)/900),
    sum(s$informacao_singular),sum(s$informacao_indefinida),sum(s$singularidade_indeterminada)),"",
  "## Estabilidade e disponibilidade de erros-padrão","",
  sprintf("Erros de ajuste: %d; não convergências: %d. Houve %d réplicas com variância no limite registrado. Informação singular e informação indefinida são classificadas separadamente; o indicador de fronteira pode se sobrepor aos problemas da informação.",
    sum(s$erros),sum(st$status=="nao_convergiu"),sum(s$fronteira)),"",
  "|Cenário|K|m|N|Convergiram/100|SE utilizáveis/100|Singular|Indefinida|Indeterminada|Fronteira|",
  "|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|")
for(i in seq_len(nrow(s)))texto<-c(texto,with(s[i,],paste0("|",cenario,"|",n_testlets,"|",tamanho_testlet,"|",n_respondentes,
  "|",convergiram,"|",SE_utilizaveis,"|",informacao_singular,"|",informacao_indefinida,"|",singularidade_indeterminada,"|",fronteira,"|")))
texto<-c(texto,"",
  sprintf("C01 apresentou não convergência nas réplicas %s; C07, na réplica %s. Esses cinco ajustes atingiram 1.500 ciclos. C01/R57 falhou com `sigma matrix contains negative eigenvalues`: o erro da matriz sigma do ajuste não foi classificado como singularidade comprovada da informação.",
    paste(nc01,collapse=", "),paste(nc07,collapse=", ")),"",
  sprintf("C08 concentrou os problemas inferenciais: %d casos de singularidade, %d de informação indefinida e %d de fronteira, com %d/100 réplicas elegíveis para usar SE, embora seus 100 ajustes tenham convergido. Convergência do algoritmo não garante disponibilidade de erros-padrão nem boa recuperação dos parâmetros.",
    s$informacao_singular[s$cenario=="C08"],s$informacao_indefinida[s$cenario=="C08"],
    s$fronteira[s$cenario=="C08"],s$SE_utilizaveis[s$cenario=="C08"]),"",
  "## Recuperação por nível dos fatores","",
  "Cada nível de um fator aparece em três cenários. Os RMSE abaixo são a raiz da média dos MSE desses cenários, com peso igual por cenário; não são médias aritméticas de RMSE. A recuperação considera apenas ajustes convergidos, com denominadores explícitos nos CSV. Os tempos usam as 99 réplicas novas por cenário sob quatro processos concorrentes, excluindo o piloto sequencial.","",
  "|Fator|Nível|RMSE a|RMSE b|RMSE c|RMSE variâncias|Tempo médio (min)|",
  "|---|---:|---:|---:|---:|---:|---:|")
for(i in seq_len(nrow(f)))texto<-c(texto,paste0("|",titulos[f$fator[i]],"|",f$nivel[i],"|",
  paste(c(fmt(f$RMSE_a[i]),fmt(f$RMSE_b[i]),fmt(f$RMSE_c[i]),fmt(f$RMSE_variancia_testlet[i]),
    fmt(f$tempo_novas_medio_s[i]/60,2)),collapse="|"),"|"))
texto<-c(texto,"","![Recuperação por tamanho amostral](recuperacao_por_amostra.png)","",
  "As barras mostram ±1,96 erros Monte Carlo, por aproximação delta e combinação de cenários com dados simulados independentes. Medem a precisão Monte Carlo para o banco fixo; não resolvem o confundimento de interações do quadrado latino.","",
  "**Número de respondentes.** A recuperação de a, b e das variâncias melhorou com o aumento de N:","")
for(par in c("a","b","variancia_testlet"))texto<-c(texto,sprintf(
  "- %s: RMSE de %s, %s e %s para N=500, 1.000 e 2.000; redução de %s entre os extremos.",
  nomevar[par],fmt(rmseN(500,par)),fmt(rmseN(1000,par)),fmt(rmseN(2000,par)),
  pct(1-rmseN(2000,par)/rmseN(500,par))))
texto<-c(texto,"",
  sprintf("Para c, o RMSE foi %s, %s e %s, respectivamente. O aumento de N não trouxe redução do erro total de c. Seu viés médio por cenário ficou entre %s e %s. Para b, o viés foi positivo em todos os cenários, entre %s e %s; o aumento amostral não eliminou esse deslocamento.",
    fmt(rmseN(500,"c")),fmt(rmseN(1000,"c")),fmt(rmseN(2000,"c")),
    fmt(min(m$vies[m$parametro=="c"])),fmt(max(m$vies[m$parametro=="c"])),
    fmt(min(m$vies[m$parametro=="b"])),fmt(max(m$vies[m$parametro=="b"]))),"",
  sprintf("**Tamanho dos testlets.** O RMSE das variâncias foi %s, %s e %s com 2, 4 e 6 itens por testlet: redução de %s entre dois e seis itens. A relação do tamanho com a recuperação de a, b e c foi muito menor. Mais respostas por estímulo compartilhado oferecem mais informação sobre o efeito específico, interpretação coerente com o padrão, embora a proporção de itens em testlets também varie.",
    fmt(rmseM(2,"variancia_testlet")),fmt(rmseM(4,"variancia_testlet")),fmt(rmseM(6,"variancia_testlet")),
    pct(1-rmseM(6,"variancia_testlet")/rmseM(2,"variancia_testlet"))),"",
  "**Número de testlets.** A recuperação de a e b piorou moderadamente de um para cinco testlets, c variou pouco e as variâncias não apresentaram piora monotônica. Não se isola a quantidade de efeitos da proporção de itens dependentes: o número de itens independentes é sempre 30-K*m.","",
  "C03 (um testlet de seis itens e N=2.000) apresentou os menores RMSE de a, b e variâncias entre os nove cenários. Isso não define um desenho ótimo: apenas seis de seus itens estão sujeitos ao efeito testlet, enquanto C09 contém os 30 itens em testlets.","",
  "## Erros-padrão, cobertura e heterogeneidade entre itens","",
  "As coberturas médias dos IC nominais de 95% foram:","",
  "|Família|Menor cobertura entre cenários|Maior cobertura entre cenários|",
  "|---|---:|---:|")
for(i in seq_len(nrow(cov_familia)))texto<-c(texto,paste0("|",nomevar[cov_familia$parametro[i]],"|",
  pct(cov_familia$cobertura_min[i]),"|",pct(cov_familia$cobertura_max[i]),"|"))
texto<-c(texto,"",
  "Para os parâmetros dos itens, as coberturas médias ficaram acima dos 95% nominais. A comparação entre SE e dispersão empírica, calculada nas mesmas réplicas elegíveis, é compatível com intervalos médios conservadores. Isso não demonstra calibração uniforme por item: as médias podem ocultar subcobertura localizada.","",
  "|Cenário|Item|Parâmetro|Cobertura|IC disponíveis|Viés|RMSE|",
  "|---|---|---|---:|---:|---:|---:|")
for(i in seq_len(8L))texto<-c(texto,paste0("|",piores$cenario[i],"|",piores$item[i],"|",piores$parametro[i],
  "|",pct(piores$cobertura[i]),"|",piores$n_IC[i],"|",fmt(piores$vies[i]),"|",fmt(piores$RMSE[i]),"|"))
texto<-c(texto,"",
  "A tabela lista as menores coberturas pontuais observadas por parâmetro. Os números atualizam os da análise parcial; não representam testes múltiplos de comparação entre itens. Consulte os intervalos de Wilson em `recuperacao_por_parametro.csv` para avaliar sua precisão.","",
  "Toda cobertura é condicional à convergência e à disponibilidade de IC. IC indisponível não foi contado como coberto nem como falha de cobertura; a taxa de disponibilidade de SE é apresentada separadamente. A leitura de cobertura deve sempre acompanhar seus denominadores. Os IC usam Wald para a e b, transformação do logit para c e transformação log para as variâncias, com as prioris originais da estimação.","",
  "## Tempo de computação","","![Tempo por fator](tempo_por_fator.png)","",
  sprintf("A execução registrou %s horas de parede entre o início e o encerramento do controlador. A soma dos tempos individuais dos 900 ajustes foi %s horas e não corresponde à duração da execução paralela.",
    fmt(horas_parede,2),fmt(sum(st$tempo_total_s)/3600,2)),"",
  sprintf("Com 1, 3 e 5 testlets, os tempos médios novos foram %s, %s e %s minutos. Com 2, 4 e 6 itens por testlet, foram %s, %s e %s minutos. Com N=500, 1.000 e 2.000, foram %s, %s e %s minutos.",
    fmt(valor("numero_testlets",1,"tempo_novas_medio_s")/60,2),fmt(valor("numero_testlets",3,"tempo_novas_medio_s")/60,2),fmt(valor("numero_testlets",5,"tempo_novas_medio_s")/60,2),
    fmt(valor("tamanho_testlet",2,"tempo_novas_medio_s")/60,2),fmt(valor("tamanho_testlet",4,"tempo_novas_medio_s")/60,2),fmt(valor("tamanho_testlet",6,"tempo_novas_medio_s")/60,2),
    fmt(valor("respondentes",500,"tempo_novas_medio_s")/60,2),fmt(valor("respondentes",1000,"tempo_novas_medio_s")/60,2),fmt(valor("respondentes",2000,"tempo_novas_medio_s")/60,2)),"",
  sprintf("C07 foi o cenário mais caro: %s minutos por nova réplica, contra %s em C02 e %s em C03. O tempo depende da quantidade de efeitos, do custo de cada ciclo, do número de ciclos, da informação e da carga da máquina. Os valores descrevem quatro processos concorrentes e não devem ser comparados diretamente ao piloto sequencial.",
    fmt(s$tempo_novas_medio_s[s$cenario=="C07"]/60,2),fmt(s$tempo_novas_medio_s[s$cenario=="C02"]/60,2),fmt(s$tempo_novas_medio_s[s$cenario=="C03"]/60,2)),"",
  "## Síntese e limites","",
  "A análise completa confirma que mais respondentes favorecem a recuperação de a, b e das variâncias, e que testlets de quatro ou seis itens favorecem a recuperação das variâncias e reduzem o custo em relação a blocos de dois itens. A recuperação de c e a heterogeneidade da cobertura por item permanecem pontos de atenção. Mais testlets aumentaram principalmente o custo; a disponibilidade de SE foi especialmente problemática em C08.","",
  "Os resultados são condicionais ao banco fixo de itens, à convergência e, para cobertura, à elegibilidade dos SE. O quadrado latino não permite separar todas as interações entre os três fatores, mesmo com 100 réplicas. As médias dos fatores não devem ser interpretadas como efeitos causais isolados nem como escolha comprovada de um desenho ótimo. Nenhuma correção numérica foi aplicada.","",
  "## Arquivos e reprodução","",
  "Este relatório, as tabelas, os gráficos e os metadados substituem a análise parcial. Execute `Rscript analisar_100_replicas.R` para reproduzir a análise final sem reestimar os modelos.","",
  "[Resumo dos cenários](resumo_cenarios.csv), [recuperação Monte Carlo](resumo_recuperacao.csv), [resumo por fator](resumo_por_fator.csv), [recuperação por parâmetro](recuperacao_por_parametro.csv), [SE versus dispersão nas mesmas réplicas](comparacao_SE_DP_mesmas_replicas.csv), [falhas de estimação](falhas_estimacao.csv).")
writeLines(enc2utf8(texto),file.path(destino,"ANALISE_RESULTADOS.md"),useBytes=TRUE)
saveRDS(list(replicas_por_cenario=R,n_ajustes=nrow(st),n_convergidos=sum(s$convergiram),
  atualizado=Sys.time(),base=normalizePath(raiz),criterio="100_replicas_completas_por_cenario",
  estado="final",horas_parede=horas_parede),file.path(destino,"configuracao_analise.rds"))
writeLines(c("# Análise final", "", "900 ajustes concluídos, 100 por cenário.", "",
  "Veja [ANALISE_RESULTADOS.md](ANALISE_RESULTADOS.md). Esta pasta substitui a análise parcial de 67 réplicas."),
  file.path(destino,"README.md"))
print(f,digits=5)
message("Analise final salva em ",destino)

