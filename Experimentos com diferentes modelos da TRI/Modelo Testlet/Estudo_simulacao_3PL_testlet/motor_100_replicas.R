metricas <- function(tabela) {
  do.call(rbind, lapply(split(tabela, tabela$parametro), function(x) {
    ok <- is.finite(x$estimativa) & is.finite(x$verdadeiro)
    e <- x$estimativa[ok] - x$verdadeiro[ok]
    data.frame(parametro = x$parametro[1], n = sum(ok), erro_medio = mean(e),
      MAE = mean(abs(e)), RMSE = sqrt(mean(e^2)),
      correlacao = if (sum(ok) > 2 && sd(x$verdadeiro[ok]) > 0 && sd(x$estimativa[ok]) > 0)
        cor(x$verdadeiro[ok], x$estimativa[ok]) else NA_real_,
      fracao_SE = mean(is.finite(x$erro_padrao)))
  }))
}

executar <- function(s) {
  destino <- file.path(saida, s$cenario, sprintf("replica_%03d", s$replica)); dir.create(destino, recursive = TRUE, showWarnings = FALSE)
  inicio <- Sys.time(); relogio <- proc.time()[3]
  cpu_inicio <- sum(proc.time()[1:2])
  status <- data.frame(s, origem = "nova", processos_configurados = processos, PID = Sys.getpid(), convergiu = NA, iteracoes = NA_integer_,
    status = "erro", erro = "", erro_SE = "", tempo_ajuste_SE_s = NA_real_, tempo_total_s = NA_real_,
    tempo_CPU_s = NA_real_,
    informacao_singular = NA, informacao_positiva = NA, condicao_informacao = NA_real_,
    autovalor_min = NA_real_, autovalor_max = NA_real_, n_autovalores_negativos = NA_integer_,
    variancia_testlet_min = NA_real_, variancia_na_fronteira = NA,
    SE_disponiveis = FALSE, SE_utilizaveis = FALSE, diagnostico_informacao = "nao_avaliada")
  avisos <- character(); mensagens <- character()
  on.exit({
    status$tempo_total_s <- unname(proc.time()[3] - relogio)
    status$tempo_CPU_s <- unname(sum(proc.time()[1:2]) - cpu_inicio)
    status$inicio <- format(inicio, "%Y-%m-%dT%H:%M:%S%z")
    status$fim <- format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")
    csv(status, file.path(destino, "status.csv"))
    writeLines(unique(c(avisos, mensagens)), file.path(destino, "avisos.txt"))
    temporario <- file.path(destino, "status.tmp.rds"); saveRDS(status, temporario); if (!file.rename(temporario, file.path(destino, "status.rds"))) stop("Falha ao finalizar status atomico")
  })
  tryCatch(withCallingHandlers({
    K <- s$n_testlets; J <- s$n_itens; N <- s$n_respondentes
    # Os mesmos 30 itens em todos os cenarios; muda apenas sua organizacao.
    set.seed(config$semente_banco)
    banco <- data.frame(a = exp(rnorm(30, -0.2058759, 0.4)),
      b = rnorm(30), c = runif(30, 0.10, 0.25))
    ids <- seq_len(30L)
    verdade <- banco[ids, ]; nomes <- paste0("Item_", ids)
    specific <- c(rep(seq_len(K), each = s$tamanho_testlet), rep(NA_integer_, s$n_independentes))
    stopifnot(length(specific) == 30L, !anyDuplicated(ids),
      all(table(specific) == s$tamanho_testlet))
    set.seed(s$semente)
    theta <- rnorm(N); tau <- matrix(rnorm(N*K, sd = sqrt(config$variancia_testlet)), N, K)
    eta <- matrix(theta, N, J)
    for (j in seq_len(J)) if (!is.na(specific[j])) eta[, j] <- eta[, j] + tau[, specific[j]]
    prob <- sweep(plogis(sweep(sweep(eta, 2, verdade$b), 2, verdade$a, "*")), 2, 1-verdade$c, "*")
    prob <- sweep(prob, 2, verdade$c, "+")
    y <- matrix(rbinom(N*J, 1, prob), N, J, dimnames = list(NULL, nomes))
    saveRDS(list(respostas = y, theta = theta, tau = tau, itens = verdade,
      banco_id = ids, specific = specific, cenario = s), file.path(destino, "dados.rds"))
    csv(data.frame(item = nomes, testlet = specific, verdade), file.path(destino, "mapa_itens.csv"))
    eq <- unlist(lapply(seq_len(K), function(k) sprintf("(%d, a1, a%d)", which(specific == k), k+1L)))
    sintaxe <- paste0("G = 1-", J,
      "\nPRIOR = (1-", J, ", a1, lnorm, -0.2058759, 0.6), (1-", J,
      ", d, norm, 0, 10), (1-", J, ", g, norm, -1.3, 0.7)",
      "\nCONSTRAIN = ", paste(eq, collapse = ", "), "\nCOV = ",
      paste(sprintf("S%d*S%d", seq_len(K), seq_len(K)), collapse = ", "))
    writeLines(sintaxe, file.path(destino, "modelo.txt"))
    tic <- proc.time()[3]
    # O mirt descarta a informacao quando falha a inversao. Captura a matriz
    # efetivamente usada, depois de reduzir restricoes e parametros fixos.
    captura <- new.env(parent = emptyenv())
    suppressMessages(trace("loadESTIMATEinfo", where = asNamespace("mirt"),
      exit = substitute(assign("info", info, envir = AMBIENTE), list(AMBIENTE = captura)), print = FALSE))
    mod <- tryCatch(mirt::bfactor(y, specific, model2 = mirt::mirt.model(sintaxe),
      itemtype = "3PL", quadpts = config$quadratura, SE = TRUE, SE.type = config$SE_tipo,
      TOL = config$tolerancia, technical = list(NCYCLES = config$ciclos, omp = FALSE, parallel = FALSE), verbose = FALSE),
      finally = suppressMessages(untrace("loadESTIMATEinfo", where = asNamespace("mirt"))))
    status$tempo_ajuste_SE_s <- unname(proc.time()[3] - tic)
    saveRDS(mod, file.path(destino, "modelo.rds"))
    status$convergiu <- isTRUE(mirt::extract.mirt(mod, "converged"))
    status$iteracoes <- mirt::extract.mirt(mod, "iterations")
    V <- mirt::vcov(mod); saveRDS(V, file.path(destino, "vcov.rds"))
    info <- captura$info
    if (!is.null(info)) saveRDS(info, file.path(destino, "informacao.rds"))
    matriz_diagnostico <- if (!is.null(info)) info else V
    if (is.numeric(matriz_diagnostico) && is.matrix(matriz_diagnostico) && nrow(matriz_diagnostico) > 0 && all(is.finite(matriz_diagnostico))) {
      ev <- eigen((matriz_diagnostico+t(matriz_diagnostico))/2, symmetric = TRUE, only.values = TRUE)$values
      csv(data.frame(indice = seq_along(ev), autovalor = ev), file.path(destino, "autovalores_informacao.csv"))
      status$autovalor_min <- min(ev)
      status$autovalor_max <- max(ev)
      status$n_autovalores_negativos <- sum(ev < 0)
      status$condicao_informacao <- max(abs(ev))/min(abs(ev))
      status$informacao_singular <- min(abs(ev)) <= config$tolerancia_singular * max(abs(ev))
      status$informacao_positiva <- all(ev > 0)
      status$SE_disponiveis <- status$informacao_positiva && !status$informacao_singular &&
        is.numeric(V) && all(is.finite(V))
      status$diagnostico_informacao <- if (status$informacao_singular) "singular_numericamente" else
        if (!status$informacao_positiva) "indefinida" else "invertivel_positiva"
    } else {
      detalhe <- c(avisos, mensagens, if (is.character(V)) as.vector(V))
      writeLines(detalhe, file.path(destino, "diagnostico_informacao.txt"))
      singular <- any(grepl("singular|cannot be inverted|could not be inverted", detalhe, ignore.case = TRUE))
      status$informacao_singular <- if (singular) TRUE else NA
      status$diagnostico_informacao <- if (singular) "singular_reportada_mirt" else "indisponivel_causa_indeterminada"
    }
    co <- mirt::coef(mod, simplify = TRUE); p <- co$items
    tab <- data.frame(item = rep(nomes, each = 3), testlet = rep(specific, each = 3),
      parametro = rep(c("a", "b", "c"), J), verdadeiro = as.vector(t(verdade)),
      estimativa = as.vector(t(cbind(p[, "a1"], -p[, "d"]/p[, "a1"], p[, "g"]))), erro_padrao = NA_real_)
    vt <- data.frame(item = paste0("S", seq_len(K)), testlet = seq_len(K),
      parametro = "variancia_testlet", verdadeiro = config$variancia_testlet,
      estimativa = diag(co$cov)[-1], erro_padrao = NA_real_)
    status$variancia_testlet_min <- min(vt$estimativa)
    status$variancia_na_fronteira <- any(vt$estimativa <= 1.01e-4)
    if (status$SE_disponiveis) {
      tryCatch({
      chol((V + t(V))/2)
      ce <- mirt::coef(mod, printSE = TRUE, rawug = TRUE)
      valores <- mirt::mod2values(mod)
      indice <- function(num) {
        z <- which(vapply(strsplit(colnames(V), ".", fixed = TRUE), function(x) as.character(num) %in% x[-1], logical(1)))
        if (length(z) != 1) stop("Parametro nao localizado em vcov")
        z
      }
      for (j in seq_len(J)) {
        it <- ce[[nomes[j]]]; a <- p[j, "a1"]; d <- p[j, "d"]; g <- p[j, "g"]
        vj <- valores[valores$item == nomes[j], ]
        pos <- vapply(vj$parnum[match(c("a1", "d"), vj$name)], indice, integer(1))
        grad <- c(d/a^2, -1/a)
        tab$erro_padrao[(j-1)*3+1:3] <- c(it["SE", "a1"],
          sqrt(drop(t(grad) %*% V[pos,pos] %*% grad)), g*(1-g)*it["SE", "logit(g)"])
      }
      vt$erro_padrao <- vapply(seq_len(K), function(k) ce$GroupPars["SE", sprintf("COV_%d%d", k+1, k+1)], numeric(1))
      status$SE_disponiveis <- all(is.finite(c(tab$erro_padrao, vt$erro_padrao)))
      }, error = function(e) {
        status$erro_SE <<- conditionMessage(e)
        status$SE_disponiveis <<- FALSE
      })
    }
    if (!status$SE_disponiveis) {
      tab$erro_padrao <- NA_real_; vt$erro_padrao <- NA_real_
    }
    status$SE_utilizaveis <- status$SE_disponiveis && status$convergiu && !status$variancia_na_fronteira
    csv(tab, file.path(destino, "recuperacao_itens.csv")); csv(vt, file.path(destino, "recuperacao_variancias.csv"))
    mt <- metricas(rbind(tab, vt)); mt$convergiu <- status$convergiu
    csv(mt, file.path(destino, "metricas.csv"))
    status$status <- if (status$convergiu) "concluido" else "nao_convergiu"
  }, warning = function(w) {avisos <<- c(avisos, conditionMessage(w)); invokeRestart("muffleWarning")},
     message = function(m) {mensagens <<- c(mensagens, conditionMessage(m)); invokeRestart("muffleMessage")}),
    error = function(e) {status$erro <<- conditionMessage(e)})
  invisible(NULL)
}


