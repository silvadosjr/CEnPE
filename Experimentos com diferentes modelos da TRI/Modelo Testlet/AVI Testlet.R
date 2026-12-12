# =============================================================================
# AVI CEARA 2023.2 - MATEMATICA: MODELO TESTLET 3PL, TRES SERIES
# Execute o arquivo inteiro com source(..., encoding = "UTF-8") ou Rscript.
# Dependencia: install.packages("mirt"). Nao altera getwd() nem limpa o ambiente.
# =============================================================================

# 1. CONTROLES -----------------------------------------------------------------
serie <- 2L                         # 1, 2 ou 3 (ensino medio)
amostragem <- "estratificada"        # "censo" ou "estratificada"
n_amostra <- 5000L                   # total exato; >= numero de municipios
semente <- 20232L
omissao <- "NA"                    # "erro" ou "NA" para -, * e vazio
somente_preparar <- FALSE            # TRUE: valida dados/amostra sem ajustar
calcular_SE <- T
ciclos <- 3000L

# Agrupamentos conferidos nos cadernos 143_CADERNO_*_2023_2_MAT.pdf em
# AVI_CE_2023_2/Provas: apenas conjuntos com "Texto referente as questoes".
# Bordas da planilha e temas semelhantes nao definem um estimulo compartilhado.
# Itens fora destes conjuntos nao recebem efeito testlet (specific = NA).
# 1EM: estrada (p.1), municipios (p.2), triangulos (p.4), retangulos (p.5).
# 2EM: estrada (p.1), cinema (p.2), triangulos e retangulos (p.4).
# 3EM: carnes (p.1-2), videos (p.2), bola (p.4), funcao (p.5),
#      quadrilateros (p.5-6), internet (p.7).
blocos_por_serie <- list(
  list(2:4, 8:9, 12:13, 14:15, 16:17),
  list(2:4, 5:7, 12:13, 14:15),
  list(4:6, 9:10, 15:16, 17:18, 19:21, 25:26)
)

localizar_pasta <- function() {
  arquivos <- Filter(Negate(is.null), lapply(sys.frames(), function(x) x$ofile))
  if (length(arquivos)) return(dirname(normalizePath(tail(arquivos, 1)[[1]])))
  arg <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  if (length(arg)) return(dirname(normalizePath(sub("^--file=", "", arg[1]))))
  candidatas <- c(getwd(), file.path(getwd(),
    "Experimentos com diferentes modelos da TRI", "Modelo Testlet"))
  ok <- dir.exists(file.path(candidatas, "AVI_CE_2023_2"))
  if (!any(ok)) stop("Execute o arquivo inteiro por source() ou Rscript.")
  normalizePath(candidatas[which(ok)[1]])
}

# Exportador independente: tambem pode ser chamado com um modelo ja ajustado.
graficos_avi <- function(modelo, specific, saida, calcular_SE = TRUE) {
  if (!isTRUE(mirt::extract.mirt(modelo, "converged")))
    stop("Graficos exigem um modelo convergido.")
  dir.create(saida, recursive = TRUE, showWarnings = FALSE)
  salvar_csv <- function(x, nome) write.csv(x, file.path(saida, nome),
    row.names = FALSE, fileEncoding = "UTF-8")
  pdf <- function(nome, desenho) {
    grDevices::pdf(file.path(saida, nome), width = 11, height = 7)
    on.exit(grDevices::dev.off(), add = TRUE)
    force(desenho)
  }
  co <- mirt::coef(modelo, simplify = TRUE)
  itens <- rownames(co$items)
  nI <- length(itens)
  K <- nrow(co$cov) - 1L
  stopifnot(length(specific) == nI,
    all(is.na(specific) | specific %in% seq_len(K)))
  a <- co$items[, "a1"]
  d <- co$items[, "d"]
  acerto <- co$items[, "g"]
  variancias <- diag(co$cov)[-1L]
  if (any(!is.finite(c(a, d, acerto, variancias))) || any(a <= 0) || any(variancias < 0))
    stop("Parametros invalidos para gerar os graficos.")
  parametros <- data.frame(item = rep(itens, each = 3L),
    testlet = rep(specific, each = 3L), parametro = rep(c("a", "b", "c"), nI),
    estimativa = as.vector(rbind(a, -d / a, acerto)), erro_padrao = NA_real_,
    ic95_inferior = NA_real_, ic95_superior = NA_real_)
  efeitos <- data.frame(testlet = paste0("S", seq_len(K)),
    itens = vapply(seq_len(K), function(k) paste(which(specific == k), collapse = ", "), character(1)),
    estimativa = unname(variancias), erro_padrao = NA_real_,
    ic95_inferior = NA_real_, ic95_superior = NA_real_)
  status_ic <- "ICs indisponiveis: calcular_SE = FALSE."
  if (isTRUE(calcular_SE)) {
    intervalos <- tryCatch({
      V <- mirt::vcov(modelo)
      if (!is.matrix(V) || !nrow(V) || is.null(colnames(V)) || any(!is.finite(V)))
        stop("matriz de covariancias indisponivel ou nao finita")
      # Uma inversao numerica pode retornar matriz indefinida: nao usar seus ICs.
      chol((V + t(V)) / 2)
      valores <- mirt::mod2values(modelo)
      indice <- function(numero) {
        rotulos <- strsplit(colnames(V), ".", fixed = TRUE)
        pos <- which(vapply(rotulos, function(x)
          as.character(numero) %in% x[-1L], logical(1)))
        if (length(pos) != 1L) stop("parametro nao localizado em vcov: ", numero)
        pos
      }
      ce <- mirt::coef(modelo, printSE = TRUE, rawug = TRUE)
      z <- qnorm(0.975)
      for (i in seq_len(nI)) {
        ci <- ce[[itens[i]]]
        if (!all(c("par", "SE") %in% rownames(ci))) stop("SEs dos itens indisponiveis")
        linha <- valores[valores$item == itens[i], ]
        pos <- vapply(linha$parnum[match(c("a1", "d"), linha$name)], indice, integer(1))
        gradiente <- c(d[i] / a[i]^2, -1 / a[i])
        vb <- drop(t(gradiente) %*% V[pos, pos, drop = FALSE] %*% gradiente)
        if (!is.finite(vb) || vb < 0) stop("variancia invalida para dificuldade")
        gi <- ci["par", "logit(g)"]
        ep_g <- ci["SE", "logit(g)"]
        ep <- c(ci["SE", "a1"], sqrt(vb), acerto[i] * (1 - acerto[i]) * ep_g)
        if (any(!is.finite(c(ep, gi))) || any(ep < 0)) stop("SEs dos itens invalidos")
        ix <- (i - 1L) * 3L + 1:3
        parametros$erro_padrao[ix] <- ep
        parametros$ic95_inferior[ix] <- parametros$estimativa[ix] - z * ep
        parametros$ic95_superior[ix] <- parametros$estimativa[ix] + z * ep
        # IC de c no logit e transformado; nao usa truncamento de Wald em 0/1.
        parametros$ic95_inferior[ix[3]] <- plogis(gi - z * ep_g)
        parametros$ic95_superior[ix[3]] <- plogis(gi + z * ep_g)
      }
      for (k in seq_len(K)) {
        nome <- sprintf("COV_%d%d", k + 1L, k + 1L)
        ep <- ce$GroupPars["SE", nome]
        v <- variancias[k]
        if (!is.finite(ep) || ep < 0 || v <= 0) stop("variancia/SE do testlet invalido ou na fronteira")
        efeitos$erro_padrao[k] <- ep
        efeitos$ic95_inferior[k] <- exp(log(v) - z * ep / v)
        efeitos$ic95_superior[k] <- exp(log(v) + z * ep / v)
      }
      if (any(!is.finite(c(parametros$ic95_inferior, parametros$ic95_superior,
                          efeitos$ic95_inferior, efeitos$ic95_superior))))
        stop("limites de confianca nao finitos")
      list(parametros = parametros, efeitos = efeitos)
    }, error = function(e) {
      status_ic <<- paste0("ICs indisponiveis: ", conditionMessage(e), ".")
      NULL
    })
    if (!is.null(intervalos)) {
      parametros <- intervalos$parametros
      efeitos <- intervalos$efeitos
      status_ic <- "ICs de 95% calculados; aproximacoes locais com as prioris do ajuste."
    } else {
      # Descarta resultados parciais para nao sugerir que todos os ICs sao validos.
      parametros[, c("erro_padrao", "ic95_inferior", "ic95_superior")] <- NA_real_
      efeitos[, c("erro_padrao", "ic95_inferior", "ic95_superior")] <- NA_real_
    }
  }
  writeLines(status_ic, file.path(saida, "status_intervalos.txt"))
  if (anyNA(parametros$ic95_inferior)) warning(status_ic, call. = FALSE)
  salvar_csv(parametros, "parametros_itens_IC.csv")
  salvar_csv(efeitos, "variancias_testlets_IC.csv")
  desenhar_ic <- function(tabela, rotulos, titulo, eixo) {
    x <- seq_len(nrow(tabela))
    limites <- range(c(tabela$estimativa, tabela$ic95_inferior, tabela$ic95_superior), finite = TRUE)
    if (diff(limites) == 0) limites <- limites + c(-0.1, 0.1)
    plot(x, tabela$estimativa, xaxt = "n", xlim = c(0.5, length(x) + 0.5), ylim = limites, pch = 19,
      xlab = "", ylab = eixo, main = titulo, cex.main = 1)
    axis(1, at = x, labels = rotulos, las = 2, cex.axis = 0.75)
    ok <- is.finite(tabela$ic95_inferior) & is.finite(tabela$ic95_superior) &
      tabela$ic95_superior > tabela$ic95_inferior
    arrows(x[ok], tabela$ic95_inferior[ok], x[ok], tabela$ic95_superior[ok],
      angle = 90, code = 3, length = 0.04, col = "#2878A0")
    mtext(if (any(ok)) "Pontos: estimativas; barras: IC 95%" else
      "ICs indisponiveis: veja status_intervalos.txt", side = 3, line = 0.2, cex = 0.75)
  }
  pdf("ParItensEIC.pdf", {
    graphics::par(mfrow = c(3, 1), mar = c(3.5, 4, 3, 1))
    for (nome in c("a", "b", "c")) desenhar_ic(
      parametros[parametros$parametro == nome, ], seq_len(nI),
      paste("Parametro", nome), nome)
  })
  pdf("VarianciasTestletsEIC.pdf", {
    graphics::par(mar = c(5, 4, 4, 1))
    desenhar_ic(efeitos, efeitos$testlet, "Variancias dos efeitos testlet", "Variancia")
    abline(h = 0, lty = 2, col = "gray60")
  })
  # Curvas condicionais: varia apenas o tau do bloco do item; os outros sao 0.
  # Nos itens isolados a curva depende somente de G. Nao sao curvas marginais.
  pdf("CCI.pdf", {
    theta <- seq(-4, 4, length.out = 201)
    for (i in seq_len(nI)) {
      k <- specific[i]
      grade <- matrix(0, nrow = length(theta), ncol = K + 1L)
      grade[, 1] <- theta
      item <- mirt::extract.item(modelo, i)
      cortes <- if (is.na(k)) 0 else c(-1, 0, 1) * sqrt(variancias[k])
      prob <- vapply(cortes, function(tau) {
        if (!is.na(k)) grade[, k + 1L] <- tau
        mirt::probtrace(item, Theta = grade)[, 2]
      }, numeric(length(theta)))
      cores <- if (is.na(k)) "black" else c("#2878A0", "black", "#C44136")
      matplot(theta, prob, type = "l", lty = seq_along(cortes), col = cores,
        lwd = 2, ylim = c(0, 1), xlab = "Habilidade geral (theta)",
        ylab = "Probabilidade de acerto", main = paste("CCI condicional -", itens[i]),
        sub = if (is.na(k)) "Item sem efeito testlet" else paste0("Testlet S", k,
          "; demais efeitos fixados em zero"))
      legend("topleft", if (is.na(k)) "Habilidade geral" else
        c("tau = -DP", "tau = 0", "tau = +DP"),
        col = cores, lty = seq_along(cortes), lwd = 2, bty = "n")
    }
  })
  invisible(list(parametros = parametros, variancias = efeitos, status_ic = status_ic))
}

executar_avi <- function(pasta) {
  inicio <- Sys.time()
  cronometro <- proc.time()[["elapsed"]]
  saida <- NULL
  status_execucao <- "interrompida"
  # on.exit registra tambem falhas de convergencia e outros erros propagados.
  # Tempo decorrido real, incluindo leitura, ajuste, SE, escores e exportacoes.
  on.exit({
    fim <- Sys.time()
    segundos <- unname(proc.time()[["elapsed"]] - cronometro)
    duracao <- sprintf("%02d:%02d:%06.3f", as.integer(segundos %/% 3600),
      as.integer((segundos %% 3600) %/% 60), segundos %% 60)
    message("Tempo total de execucao: ", duracao, " (",
            format(round(segundos, 3), nsmall = 3), " segundos); status: ", status_execucao)
    if (!is.null(saida) && dir.exists(saida)) {
      # Uma eventual falha ao gravar o tempo nao deve ocultar o erro original.
      tryCatch(write.csv(data.frame(
        inicio = format(inicio, "%Y-%m-%dT%H:%M:%OS3%z"),
        fim = format(fim, "%Y-%m-%dT%H:%M:%OS3%z"),
        tempo_total_segundos = segundos, tempo_total_hms = duracao,
        status = status_execucao), file.path(saida, "tempo_execucao.csv"),
        row.names = FALSE, fileEncoding = "UTF-8"),
        error = function(e) message("Nao foi possivel salvar o tempo: ", conditionMessage(e)))
    }
  }, add = TRUE)
  stopifnot(length(serie) == 1L, serie %in% 1:3,
    amostragem %in% c("censo", "estratificada"), omissao %in% c("erro", "NA"))
  entrada <- file.path(pasta, "AVI_CE_2023_2")
  arquivos <- list.files(entrada, pattern = "^microdados_2023[.]2.*csv$", full.names = TRUE)
  arquivo <- arquivos[grepl(paste0(serie, "ª SÉRIE"), basename(arquivos), fixed = TRUE)]
  if (length(arquivo) != 1L) stop("Microdados da serie nao localizados univocamente.")
  saida <- file.path(pasta, "resultados", "AVI_CE_2023_2",
                     paste0(serie, "EM_", amostragem))
  dir.create(saida, recursive = TRUE, showWarnings = FALSE)
  csv <- function(x, nome) write.csv(x, file.path(saida, nome), row.names = FALSE,
                                    fileEncoding = "UTF-8")
  ler <- function(f) {
    cab <- readLines(f, n = 1L, encoding = "UTF-8", warn = FALSE)
    read.table(f, header = TRUE, sep = if (grepl(";", cab, fixed = TRUE)) ";" else ",",
      quote = "\"", comment.char = "", colClasses = "character", check.names = FALSE,
      fileEncoding = "UTF-8-BOM", na.strings = character())
  }
  dados <- ler(arquivo)
  gab <- ler(file.path(entrada, paste0("Gabarito", serie, "serie.csv")))
  itens <- sprintf("RP_%03d", 1:26)
  respostas <- sub("RP_", "RPA_", itens, fixed = TRUE)
  obrigatorias <- c("CD_ALUNO", "CD_MUNICIPIO", "NM_MUNICIPIO", "FL_AVALIADO",
                    "NM_SERIE", "OFERTA", itens, respostas)
  if (!all(obrigatorias %in% names(dados))) stop("Colunas obrigatorias ausentes.")
  if (anyDuplicated(gab$Item) || !setequal(gab$Item, itens)) stop("Gabarito invalido.")
  chave <- toupper(trimws(gab$Gabarito[match(itens, gab$Item)]))
  if (!all(chave %in% LETTERS[1:5])) stop("Gabarito deve conter A a E.")
  n_original <- nrow(dados)
  if (any(dados$OFERTA != "2023.2") ||
      any(!grepl(paste0("^", serie), dados$NM_SERIE))) stop("Serie/edicao inconsistente.")
  dados$linha_origem <- seq_len(n_original)
  dados <- dados[dados$FL_AVALIADO == "1", , drop = FALSE]
  n_nao_avaliado <- n_original - nrow(dados)
  repetida <- duplicated(dados[, setdiff(names(dados), "linha_origem")])
  n_repetida <- sum(repetida)
  dados <- dados[!repetida, , drop = FALSE]
  conflito <- duplicated(dados$CD_ALUNO) | duplicated(dados$CD_ALUNO, fromLast = TRUE)
  n_conflito <- sum(conflito)
  # Sem criterio documentado para escolher entre registros conflitantes,
  # exclui TODOS os registros desses alunos; contabiliza para auditoria.
  dados <- dados[!conflito, , drop = FALSE]
  if (!nrow(dados)) stop("Nenhum aluno avaliado.")
  if (any(dados$CD_ALUNO == "") || anyDuplicated(dados$CD_ALUNO)) {
    stop("Identificadores ausentes/duplicados entre avaliados: revisar antes de analisar.")
  }
  if (any(dados$CD_MUNICIPIO == "")) stop("Municipio ausente entre avaliados.")
  # RP contem o gabarito; RPA contem a resposta efetiva do aluno.
  rp <- as.matrix(dados[, itens])
  if (any(sweep(rp, 2, chave, FUN = "!=") & rp != "")) stop("RP diverge do gabarito.")
  r <- as.matrix(dados[, respostas])
  r[] <- toupper(trimws(r))
  desconhecidos <- setdiff(unique(as.vector(r)), c(LETTERS[1:5], "", "-", "*"))
  if (length(desconhecidos)) stop("Codigos de resposta nao previstos: ",
                                 paste(desconhecidos, collapse = ", "))
  y <- 1L * sweep(r, 2, chave, FUN = "==")
  ausente <- !(r %in% LETTERS[1:5]); dim(ausente) <- dim(r)
  if (omissao == "NA") y[ausente] <- NA_integer_
  sem_resposta <- rowSums(!ausente) == 0L
  n_sem_resposta <- sum(sem_resposta)
  dados <- dados[!sem_resposta, , drop = FALSE]
  y <- y[!sem_resposta, , drop = FALSE]
  if (!nrow(y)) stop("Nao ha respostas validas.")
  colnames(y) <- itens

  # 2. AMOSTRA ALEATORIA SEM REPOSICAO EM CADA MUNICIPIO ------------------------
  estratos <- split(seq_len(nrow(dados)), dados$CD_MUNICIPIO)
  Nh <- lengths(estratos)
  nh <- Nh
  if (amostragem == "estratificada") {
    if (length(n_amostra) != 1L || !is.finite(n_amostra) ||
        n_amostra != as.integer(n_amostra) || n_amostra < length(Nh) ||
        n_amostra > sum(Nh)) stop("n_amostra deve estar entre o numero de municipios e N elegivel.")
    # Alocacao proporcional com minimo de 1 por municipio e arredondamento
    # limitado por Nh. Ajustes unitarios minimizam desvios da quota proporcional.
    quota <- n_amostra * Nh / sum(Nh)
    nh <- pmin(Nh, pmax(1L, floor(quota)))
    while (sum(nh) < n_amostra) {
      j <- which.max(ifelse(nh < Nh, quota - nh, -Inf)); nh[j] <- nh[j] + 1L
    }
    while (sum(nh) > n_amostra) {
      j <- which.max(ifelse(nh > 1L, nh - quota, -Inf)); nh[j] <- nh[j] - 1L
    }
  }
  set.seed(semente)
  indice <- sort(unlist(Map(function(ii, tamanho) ii[sample.int(length(ii), tamanho)],
                             estratos, as.integer(nh)), use.names = FALSE))
  plano <- data.frame(CD_MUNICIPIO = names(Nh), N_elegivel = as.integer(Nh),
                       n_selecionado = as.integer(nh), probabilidade = nh / Nh,
                       peso = Nh / nh, row.names = NULL)
  meta <- dados[indice, c("linha_origem", "CD_ALUNO", "CD_MUNICIPIO", "NM_MUNICIPIO")]
  meta$peso <- plano$peso[match(meta$CD_MUNICIPIO, plano$CD_MUNICIPIO)]
  y <- y[indice, , drop = FALSE]
  blocos <- blocos_por_serie[[serie]]
  todos <- unlist(blocos)
  if (anyDuplicated(todos) || any(!todos %in% 1:26) || any(lengths(blocos) < 2L))
    stop("Definicao dos testlets invalida.")
  specific <- rep(NA_integer_, 26)
  for (k in seq_along(blocos)) specific[blocos[[k]]] <- k
  csv(plano, "plano_amostral.csv")
  csv(meta, "alunos_selecionados.csv")
  # Mesma matriz e ordem de alunos passadas ao bfactor; NA preserva ausencias.
  csv(data.frame(meta, y, check.names = FALSE), "respostas_binarias.csv")
  csv(data.frame(item = itens, gabarito = chave, testlet = specific), "mapa_itens.csv")
  csv(data.frame(n_original, n_nao_avaliado, n_repetida, n_conflito,
    n_sem_resposta, n_elegivel = sum(Nh), n_analisado = nrow(y)), "fluxo_amostra.csv")
  csv(data.frame(item = itens, n_observado = colSums(!is.na(y)),
    proporcao_acerto = colMeans(y, na.rm = TRUE)), "descritivas_itens.csv")
  saveRDS(list(serie = serie, amostragem = amostragem, n_amostra = n_amostra,
    semente = semente, omissao = omissao, blocos = blocos, arquivo = arquivo,
    calcular_SE = calcular_SE, ciclos = ciclos), file.path(saida, "configuracao.rds"))
  if (somente_preparar) {
    status_execucao <- "preparacao_concluida"
    message("Preparacao concluida: serie ", serie, "; N elegivel = ", sum(Nh),
            "; n selecionado = ", nrow(y)); return(invisible(list(y = y, plano = plano)))
  }
  if (!requireNamespace("mirt", quietly = TRUE)) stop('Instale mirt: install.packages("mirt")')
  if (any(vapply(seq_len(ncol(y)), function(j)
    length(unique(na.omit(y[, j]))) < 2L, logical(1)))) stop("Item constante/sem dados na amostra.")

  # 3. MODELO: P = c + (1-c)*logistic[a*(theta + tau_bloco - b)] ---------------
  # Mesmo modelo/prioris da simulacao, agora com varios efeitos independentes.
  # G: media 0, variancia 1. Sk: media 0, variancia livre, covariancias zero.
  # a1 = a(k+1) em CADA item do bloco k identifica a variancia de tau_k.
  igualdades <- unlist(lapply(seq_along(blocos), function(k)
    sprintf("(%d, a1, a%d)", blocos[[k]], k + 1L)))
  prior_especifica <- unlist(lapply(seq_along(blocos), function(k)
    sprintf("(%d, a%d, lnorm, -0.2058759, 0.6)", blocos[[k]], k + 1L)))
  sintaxe <- paste0("G = 1-26\nPRIOR = (1-26, a1, lnorm, -0.2058759, 0.6), ",
    paste(prior_especifica, collapse = ", "),
    ", (1-26, d, norm, 0, 10), (1-26, g, norm, -1.3, 0.7)\nCONSTRAIN = ",
    paste(igualdades, collapse = ", "), "\nCOV = ",
    paste(sprintf("S%d*S%d", seq_along(blocos), seq_along(blocos)), collapse = ", "))
  writeLines(sintaxe, file.path(saida, "especificacao_modelo.txt"))
  # Calibracao nao ponderada, como no exemplo simulado. Os pesos de desenho
  # ficam disponiveis para descritivas; SE do mirt NAO sao SE de amostragem complexa.
  modelo <- mirt::bfactor(y, specific, model2 = mirt::mirt.model(sintaxe),
    itemtype = "3PL", SE = calcular_SE, technical = list(NCYCLES = ciclos))
  saveRDS(modelo, file.path(saida, "modelo_Testlet.rds"))
  writeLines(capture.output(sessionInfo()), file.path(saida, "sessionInfo.txt"))
  if (!isTRUE(mirt::extract.mirt(modelo, "converged"))) stop("Modelo nao convergiu; objeto salvo.")
  co <- mirt::coef(modelo, simplify = TRUE)
  par <- co$items
  csv(data.frame(item = itens, testlet = specific, a = par[, "a1"],
    b = -par[, "d"] / par[, "a1"], c = par[, "g"], par, check.names = FALSE),
    "parametros_itens.csv")
  csv(data.frame(testlet = paste0("S", seq_along(blocos)),
    variancia = diag(co$cov)[-1]), "variancias_testlets.csv")
  # mod2values/coef preservam SEs na parametrizacao original; b=-d/a exige delta.
  saveRDS(mirt::coef(modelo, printSE = calcular_SE, rawug = TRUE),
          file.path(saida, "coeficientes_com_SE.rds"))
  graficos_avi(modelo, specific, saida, calcular_SE)
  # EAP com quadratura quasi Monte Carlo evita uma grade exponencial em K+1.
  escores <- mirt::fscores(modelo, method = "EAP", QMC = TRUE,
                           quadpts = 10000, full.scores.SE = TRUE)
  csv(data.frame(meta, n_respondido = rowSums(!is.na(y)),
                 escore = rowSums(y, na.rm = TRUE), escores), "tracos_latentes.csv")
  # Diagnostico Q3 aceita respostas ausentes. S_X2 e omitido quando ha NA.
  q3 <- mirt::residuals(modelo, type = "Q3", Theta = escores[, seq_len(length(blocos) + 1L), drop = FALSE])
  csv(data.frame(item = rownames(q3), q3, check.names = FALSE), "Q3.csv")
  if (!anyNA(y)) {
    ajuste <- mirt::itemfit(modelo, fit_stats = "S_X2", QMC = TRUE)
    ajuste$p_BH <- p.adjust(ajuste$p.S_X2, method = "BH")
    csv(ajuste, "ajuste_itens_S_X2.csv")
  }
  status_execucao <- "analise_concluida"
  message("Analise concluida. Resultados em: ", saida)
  invisible(modelo)
}

resultado_avi <- local({
  anterior <- Sys.getlocale("LC_CTYPE")
  if (.Platform$OS.type == "windows" && identical(anterior, "C")) {
    on.exit(Sys.setlocale("LC_CTYPE", anterior), add = TRUE)
    Sys.setlocale("LC_CTYPE", ".UTF-8")
  }
  executar_avi(localizar_pasta())
})
