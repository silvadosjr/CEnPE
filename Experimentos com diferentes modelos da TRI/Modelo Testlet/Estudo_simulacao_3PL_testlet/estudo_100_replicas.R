# Rscript estudo_100_replicas.R --processos=4
# --preparar valida o plano e importa as nove replicas existentes, sem ajustar.
# --consolidar somente atualiza o relatorio, inclusive durante a execucao.
if(.Platform$OS.type=="windows")Sys.setlocale("LC_CTYPE",".UTF-8")
arg<-grep("^--file=",commandArgs(FALSE),value=TRUE)
origem<-if(length(arg))sub("^--file=","",arg[1]) else tail(Filter(Negate(is.null),lapply(sys.frames(),function(x)x$ofile)),1)[[1]]
pasta<-dirname(normalizePath(origem,mustWork=TRUE))
saida<-file.path(pasta,"resultados_100_replicas")
opcoes<-commandArgs(TRUE)
opcao_inteira<-function(nome,padrao){x<-grep(paste0("^--",nome,"="),opcoes,value=TRUE);if(length(x))as.integer(sub(".*=","",x[1])) else padrao}
processos<-opcao_inteira("processos",4L);limite<-opcao_inteira("limite",900L)
stopifnot(is.finite(processos),processos>=1L,processos<=16L,is.finite(limite),limite>=1L)
csv<-function(x,f)write.csv(x,f,row.names=FALSE,na="NA",fileEncoding="UTF-8")
plano<-data.frame(n_testlets=rep(c(1L,3L,5L),each=3L),tamanho_testlet=rep(c(2L,4L,6L),3L),
  n_respondentes=c(500L,1000L,2000L,1000L,2000L,500L,2000L,500L,1000L))
plano$n_independentes<-with(plano,30L-n_testlets*tamanho_testlet)
plano$cenario<-sprintf("C%02d",seq_len(9L));plano$n_itens<-30L
tarefas<-plano[rep(seq_len(9L),times=100L),];rownames(tarefas)<-NULL
tarefas$replica<-rep(seq_len(100L),each=9L)
tarefas$semente<-445000L+seq_len(900L)
set.seed(20261217L)
ordens<-unlist(lapply(seq_len(100L),function(r)(r-1L)*9L+sample.int(9L)),use.names=FALSE)
tarefas$ordem_execucao<-match(seq_len(900L),ordens)
stopifnot(nrow(tarefas)==900L,!anyDuplicated(tarefas$semente),all(table(tarefas$cenario)==100L),
  all(table(plano$n_testlets,plano$n_respondentes)==1L),all(table(plano$tamanho_testlet,plano$n_respondentes)==1L))
config<-list(variancia_testlet=.8,ciclos=1500L,tolerancia=1e-4,quadratura=31L,SE_tipo="Oakes",
  tolerancia_singular=1e-10,replicas=100L,desenho=plano,semente_banco=20261216L,
  semente_ordem=20261217L,versao=3L,motor_md5=unname(tools::md5sum(file.path(pasta,"motor_100_replicas.R"))))
dir.create(saida,recursive=TRUE,showWarnings=FALSE)
cfg<-file.path(saida,"configuracao.rds")
if(file.exists(cfg)&&!identical(readRDS(cfg),config))stop("Configuracao difere da execucao salva.")
saveRDS(config,cfg);csv(plano,file.path(saida,"cenarios.csv"));csv(tarefas,file.path(saida,"plano_replicas.csv"))
source(file.path(pasta,"motor_100_replicas.R"),encoding="UTF-8")
source(file.path(pasta,"consolidar_100_replicas.R"),encoding="UTF-8")
importar_piloto<-function(){
  cp<-readRDS(file.path(pasta,"resultados","configuracao.rds"))
  for(n in c("variancia_testlet","ciclos","tolerancia","quadratura","SE_tipo","tolerancia_singular","semente_banco"))
    stopifnot(isTRUE(all.equal(cp[[n]],config[[n]])))
  for(i in seq_len(9L)) {
    id<-plano$cenario[i];dest<-file.path(saida,id,"replica_001")
    if(file.exists(file.path(dest,"status.rds")))next
    antigo<-file.path(pasta,"resultados",id);st<-readRDS(file.path(antigo,"status.rds"))
    d<-readRDS(file.path(antigo,"dados.rds"))
    stopifnot(st$replica==1L,st$semente==tarefas$semente[i],ncol(d$respostas)==30L,
      nrow(d$respostas)==plano$n_respondentes[i],st$n_testlets==plano$n_testlets[i],st$tamanho_testlet==plano$tamanho_testlet[i])
    dir.create(dest,recursive=TRUE,showWarnings=FALSE)
    fs<-list.files(antigo,full.names=TRUE);fs<-fs[basename(fs)!="status.rds"]
    stopifnot(all(file.copy(fs,dest,overwrite=TRUE,recursive=TRUE)))
    st$origem<-"piloto";st$processos_configurados<-1L;st$PID<-NA_integer_
    hash_antigo<-unname(tools::md5sum(file.path(antigo,"modelo.rds")))
    hash_copia<-unname(tools::md5sum(file.path(dest,"modelo.rds")))
    stopifnot(identical(hash_antigo,hash_copia))
    csv(st,file.path(dest,"status.csv"));saveRDS(st,file.path(dest,"status.rds"))
  }
}
executar_lote<-function(){
  trava<-file.path(saida,"execucao.lock")
  if(!dir.create(trava,showWarnings=FALSE))stop("Ja existe uma trava de execucao. Consulte o PID em execucao.lock/PID.txt.")
  writeLines(as.character(Sys.getpid()),file.path(trava,"PID.txt"))
  on.exit({if(dir.exists(trava)) {
    alvo<-normalizePath(trava,winslash="/",mustWork=TRUE)
    raiz<-normalizePath(saida,winslash="/",mustWork=TRUE)
    if(!identical(tolower(dirname(alvo)),tolower(raiz)))stop("Trava fora da pasta de resultados")
    unlink(alvo,recursive=TRUE)
  }},add=TRUE)
  inicio<-Sys.time();estado<-"interrompida";cl<-NULL
  registro<-function(){csv(data.frame(PID=Sys.getpid(),processos=processos,inicio=format(inicio,"%Y-%m-%dT%H:%M:%S%z"),
    atualizado=format(Sys.time(),"%Y-%m-%dT%H:%M:%S%z"),estado=estado),file.path(saida,"execucao.csv"))}
  on.exit({if(!is.null(cl))try(parallel::stopCluster(cl),silent=TRUE);registro()},add=TRUE)
  estado<-"em_execucao";registro()
  importar_piloto();consolidar_100(saida,plano)
  concluidas<-vapply(seq_len(900L),function(i)file.exists(file.path(saida,tarefas$cenario[i],sprintf("replica_%03d",tarefas$replica[i]),"status.rds")),logical(1))
  pendentes<-ordens[!concluidas[ordens]];pendentes<-head(pendentes,limite)
  if(!length(pendentes)){estado<-"concluida";return(invisible(NULL))}
  Sys.setenv(OMP_NUM_THREADS="1",OPENBLAS_NUM_THREADS="1",MKL_NUM_THREADS="1")
  stopifnot(requireNamespace("mirt",quietly=TRUE))
  writeLines(capture.output(sessionInfo()),file.path(saida,"sessionInfo.txt"))
  if(processos>1L) {
    # O worker abre seu log antes de configurar LC_CTYPE. Caminho relativo evita
    # corrupcao do nome de usuario com acentos no locale inicial do Windows.
    wd_anterior<-getwd();setwd(saida)
    on.exit(setwd(wd_anterior),add=TRUE)
    cl<-parallel::makePSOCKcluster(processos,outfile="workers.log",rscript_args="--vanilla")
    parallel::clusterCall(cl,function(lib){Sys.setlocale("LC_CTYPE",".UTF-8");.libPaths(lib);
      Sys.setenv(OMP_NUM_THREADS="1",OPENBLAS_NUM_THREADS="1",MKL_NUM_THREADS="1");
      stopifnot(requireNamespace("mirt",quietly=TRUE));NULL},.libPaths())
    parallel::clusterExport(cl,c("executar","metricas","csv","config","saida","processos","tarefas"),envir=environment())
  }
  lotes<-split(pendentes,ceiling(seq_along(pendentes)/max(1L,processos)))
  for(lote in lotes) {
    if(file.exists(file.path(saida,"PARAR"))){estado<-"pausada";break}
    message(format(Sys.time(),"%Y-%m-%d %H:%M:%S")," iniciando: ",paste(paste0(tarefas$cenario[lote],"/R",tarefas$replica[lote]),collapse=", "))
    if(is.null(cl))for(i in lote)executar(tarefas[i,,drop=FALSE]) else
      parallel::parLapplyLB(cl,lote,function(i){executar(tarefas[i,,drop=FALSE]);NULL})
    consolidar_100(saida,plano);registro()
  }
  n<-length(list.files(saida,"^status.rds$",recursive=TRUE))
  if(estado!="pausada")estado<-if(n==900L)"concluida" else "lote_finalizado"
  message("Replicas finalizadas: ",n,"/900; estado: ",estado)
}
if("--consolidar"%in%opcoes){consolidar_100(saida,plano)} else if("--preparar"%in%opcoes){
  importar_piloto();consolidar_100(saida,plano);message("Plano validado; nove replicas existentes importadas.")
} else executar_lote()
