# Somente leitura dos ajustes; permite acompanhar uma execucao ainda em andamento.
consolidar_100 <- function(saida, plano, limite_replica=Inf, destino_resumos=saida) {
  dir.create(destino_resumos,recursive=TRUE,showWarnings=FALSE)
  csv100 <- function(x,n)write.csv(x,file.path(destino_resumos,n),row.names=FALSE,na="NA",fileEncoding="UTF-8")
  arqs <- list.files(saida,"^status.rds$",recursive=TRUE,full.names=TRUE)
  if(!length(arqs))return(invisible(NULL))
  status <- do.call(rbind,lapply(arqs,readRDS))
  status <- status[status$replica<=limite_replica,]
  if(!nrow(status))return(invisible(NULL))
  status <- status[order(status$cenario,status$replica),]
  stopifnot(!anyDuplicated(paste(status$cenario,status$replica)))
  csv100(status,"resumo_replicas.csv")
  csv100(status[is.na(status$informacao_singular)|status$informacao_singular|!status$SE_utilizaveis,],
    "replicas_problemas_informacao.csv")
  media <- function(x)if(length(x)&&any(is.finite(x)))mean(x[is.finite(x)]) else NA_real_
  mcse <- function(x)if(length(x)>1)sd(x)/sqrt(length(x)) else NA_real_
  wilson <- function(k,n) {
    if(!n)return(c(NA_real_,NA_real_))
    z<-qnorm(.975);p<-k/n;centro<-(p+z^2/(2*n))/(1+z^2/n)
    raio<-z*sqrt(p*(1-p)/n+z^2/(4*n^2))/(1+z^2/n)
    c(centro-raio,centro+raio)
  }
  res <- do.call(rbind,lapply(seq_len(nrow(plano)),function(i){
    id<-plano$cenario[i];x<-status[status$cenario==id,];n<-nrow(x)
    conv<-sum(x$convergiu%in%TRUE);sing<-sum(x$informacao_singular%in%TRUE)
    ic<-wilson(conv,n)
    data.frame(plano[i,,drop=FALSE],replicas_planejadas=100L,replicas_finalizadas=n,
      replicas_novas=sum(x$origem=="nova"),erros=sum(x$status=="erro"),convergiram=conv,
      taxa_convergencia=if(n)conv/n else NA_real_,IC95_taxa_convergencia_inf=ic[1],IC95_taxa_convergencia_sup=ic[2],
      informacao_singular=sing,denominador_singularidade=sum(!is.na(x$informacao_singular)),
      singularidade_indeterminada=sum(is.na(x$informacao_singular)),
      informacao_indefinida=sum(x$diagnostico_informacao=="indefinida"),
      SE_disponiveis=sum(x$SE_disponiveis),SE_utilizaveis=sum(x$SE_utilizaveis),
      fronteira=sum(x$variancia_na_fronteira%in%TRUE),tempo_total_s=sum(x$tempo_total_s),
      tempo_medio_s=media(x$tempo_total_s),tempo_mediano_s=if(n)median(x$tempo_total_s) else NA_real_,
      tempo_p95_s=if(n)unname(quantile(x$tempo_total_s,.95)) else NA_real_,
      tempo_novas_medio_s=media(x$tempo_total_s[x$origem=="nova"]),tempo_CPU_medio_s=media(x$tempo_CPU_s))
  }))
  csv100(res,"resumo_cenarios.csv")
  pars<-list();mets<-list()
  for(i in seq_len(nrow(status))) {
    st<-status[i,];dir<-file.path(saida,st$cenario,sprintf("replica_%03d",st$replica))
    ff<-file.path(dir,c("recuperacao_itens.csv","recuperacao_variancias.csv"))
    if(all(file.exists(ff))) {
      x<-do.call(rbind,lapply(ff,read.csv));x$cenario<-st$cenario;x$replica<-st$replica
      x$convergiu<-st$convergiu;x$SE_utilizaveis<-st$SE_utilizaveis
      pars[[length(pars)+1]]<-x
    }
    fm<-file.path(dir,"metricas.csv")
    if(file.exists(fm))mets[[length(mets)+1]]<-cbind(cenario=st$cenario,replica=st$replica,read.csv(fm))
  }
  if(length(mets))csv100(do.call(rbind,mets),"metricas_por_replica.csv")
  familia<-NULL
  if(length(pars)) {
    p<-do.call(rbind,pars);p$erro<-p$estimativa-p$verdadeiro
    p$IC_elegivel<-p$convergiu%in%TRUE & p$SE_utilizaveis & is.finite(p$erro_padrao) & p$erro_padrao>0
    p$IC95_inf<-p$estimativa-qnorm(.975)*p$erro_padrao
    p$IC95_sup<-p$estimativa+qnorm(.975)*p$erro_padrao
    ix<-which(p$parametro=="c" & p$IC_elegivel & p$estimativa>0 & p$estimativa<1)
    ep<-p$erro_padrao[ix]/(p$estimativa[ix]*(1-p$estimativa[ix]))
    p$IC95_inf[ix]<-plogis(qlogis(p$estimativa[ix])-qnorm(.975)*ep)
    p$IC95_sup[ix]<-plogis(qlogis(p$estimativa[ix])+qnorm(.975)*ep)
    ix<-which(p$parametro=="variancia_testlet" & p$IC_elegivel & p$estimativa>0)
    ep<-p$erro_padrao[ix]/p$estimativa[ix]
    p$IC95_inf[ix]<-exp(log(p$estimativa[ix])-qnorm(.975)*ep)
    p$IC95_sup[ix]<-exp(log(p$estimativa[ix])+qnorm(.975)*ep)
    p$IC_elegivel<-p$IC_elegivel & is.finite(p$IC95_inf) & is.finite(p$IC95_sup)
    p$coberto<-ifelse(p$IC_elegivel,p$IC95_inf<=p$verdadeiro & p$IC95_sup>=p$verdadeiro,NA)
    p$IC95_inf[!p$IC_elegivel]<-NA_real_;p$IC95_sup[!p$IC_elegivel]<-NA_real_
    csv100(p,"parametros_todas_replicas.csv")
    validos<-p[p$convergiu%in%TRUE & is.finite(p$estimativa),]
    if(nrow(validos)) {
      por_parametro<-do.call(rbind,lapply(split(validos,interaction(validos$cenario,validos$parametro,validos$item,drop=TRUE)),function(x){
        ok<-which(!is.na(x$coberto));n<-nrow(x);nc<-length(ok);ic<-wilson(sum(x$coberto[ok]),nc)
        data.frame(cenario=x$cenario[1],item=x$item[1],parametro=x$parametro[1],verdadeiro=x$verdadeiro[1],
          replicas_convergidas=n,estimativa_media=mean(x$estimativa),vies=mean(x$erro),MCSE_vies=mcse(x$erro),
          RMSE=sqrt(mean(x$erro^2)),MAE=mean(abs(x$erro)),DP_empirico=if(n>1)sd(x$estimativa) else NA_real_,
          SE_medio=media(x$erro_padrao[ok]),n_IC=nc,cobertura=if(nc)mean(x$coberto[ok]) else NA_real_,
          IC95_cobertura_inf=ic[1],IC95_cobertura_sup=ic[2])
      }))
      csv100(por_parametro,"recuperacao_por_parametro.csv")
      familia<-do.call(rbind,lapply(split(validos,interaction(validos$cenario,validos$parametro,drop=TRUE)),function(x){
        por_rep<-split(x,x$replica);er<-vapply(por_rep,function(z)mean(z$erro),numeric(1))
        mse<-vapply(por_rep,function(z)mean(z$erro^2),numeric(1));rmse<-sqrt(mean(mse))
        covrep<-vapply(por_rep,function(z)media(as.numeric(z$coberto)),numeric(1));covrep<-covrep[is.finite(covrep)]
        pp<-por_parametro[por_parametro$cenario==x$cenario[1]&por_parametro$parametro==x$parametro[1],]
        data.frame(cenario=x$cenario[1],parametro=x$parametro[1],replicas_convergidas=length(por_rep),
          parametros_por_replica=nrow(x)/length(por_rep),vies=mean(er),MCSE_vies=mcse(er),RMSE=rmse,
          MCSE_RMSE=if(length(mse)>1&&rmse>0)sd(mse)/(2*rmse*sqrt(length(mse))) else NA_real_,
          MAE=mean(abs(x$erro)),media_RMSE_por_replica=mean(sqrt(mse)),
          DP_empirico_medio=media(pp$DP_empirico),SE_medio=media(x$erro_padrao[x$IC_elegivel]),
          replicas_com_IC=length(covrep),parametros_com_IC=sum(x$IC_elegivel),
          cobertura_condicional=if(length(covrep))mean(covrep) else NA_real_,MCSE_cobertura=mcse(covrep))
      }))
      csv100(familia,"resumo_recuperacao.csv")
    }
  }
  feitas<-nrow(status);texto<-c(if(feitas==900L)"# Resultados finais: 100 réplicas por cenário" else "# Quadrado latino: 100 réplicas por cenário","",
    sprintf("%s: %d de 900 réplicas finalizadas. Atualizado em %s.",if(feitas==900L)"Execução concluída" else "Progresso",feitas,format(Sys.time(),"%Y-%m-%d %H:%M:%S %z")),"",
    "O desenho mantém nove cenários e 30 itens. A réplica 1 reaproveita os nove ajustes anteriores; as demais usam novos respondentes e respostas, com o mesmo banco de parâmetros verdadeiros. Ajustes finalizados, inclusive falhas e não convergência, não são repetidos.","",
    "|Cenário|Finalizadas/100|Convergiram|Informação singular|Indefinida|Indeterminada|SE utilizáveis|Tempo médio (s)|",
    "|---|---:|---:|---:|---:|---:|---:|---:|")
  for(i in seq_len(nrow(res)))texto<-c(texto,with(res[i,],sprintf("|%s|%d|%d|%d|%d|%d|%d|%.2f|",cenario,
    replicas_finalizadas,convergiram,informacao_singular,informacao_indefinida,singularidade_indeterminada,SE_utilizaveis,tempo_medio_s)))
  texto<-c(texto,"","Os denominadores e os intervalos da taxa de convergência estão em [resumo_cenarios.csv](resumo_cenarios.csv). Singularidade indeterminada não é classificada como ausência de singularidade.","",
    "A recuperação Monte Carlo considera apenas estimativas de ajustes convergidos. Cada tabela informa a quantidade efetivamente disponível. Viés e RMSE reúnem erros entre réplicas e parâmetros da mesma família; os erros Monte Carlo usam a réplica como unidade, preservando a dependência entre itens de uma réplica. A cobertura é condicional à disponibilidade de IC e à elegibilidade dos SE, com seus denominadores explícitos.","",
    "IC 95%: Wald para a e b (b com método delta); c no logit e variâncias na escala log, transformados de volta. A taxa de cobertura das famílias usa médias por réplica. Os resultados continuam condicionais ao banco fixo de 30 itens. Não há correções de informação, regularização adicional ou tentativas de resgate.","",
    "Os tempos de parede das novas réplicas incluem concorrência entre processos e não são diretamente comparáveis aos do piloto sequencial; tempo de CPU e origem são registrados por réplica. Somar tempos por réplica não representa a duração de parede da execução paralela.","",
    "[Recuperação Monte Carlo](resumo_recuperacao.csv), [recuperação por parâmetro](recuperacao_por_parametro.csv), [todas as réplicas](resumo_replicas.csv), [problemas da informação](replicas_problemas_informacao.csv).")
  if(feitas<900L)texto<-c(texto,"","**Execução parcial: os valores podem mudar até a conclusão das 900 réplicas.**")
  writeLines(enc2utf8(texto),file.path(destino_resumos,"RELATORIO_100_REPLICAS.md"),useBytes=TRUE)
  invisible(res)
}
