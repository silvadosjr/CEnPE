# =============================================================================
# AVI CEARA 2023.2 - MATEMATICA: MODELO TESTLET 3PL, TRES SERIES
# Execute o arquivo inteiro com source(..., encoding = "UTF-8") ou Rscript.
# Dependencia: install.packages("mirt"). Nao altera getwd() nem limpa o ambiente.
# =============================================================================

# 1. CONTROLES -----------------------------------------------------------------
serie <- 1L                         # 1, 2 ou 3 (ensino medio)
amostragem <- "estratificada"        # "censo" ou "estratificada"
n_amostra <- 3000L                   # total exato; >= numero de municipios
semente <- 20232L
omissao <- "erro"                    # "erro" ou "NA" para -, * e vazio
somente_preparar <- FALSE            # TRUE: valida dados/amostra sem ajustar
calcular_SE <- F
ciclos <- 3000L

# Agrupamentos transcritos das bordas dos blocos nas abas 2023-2 de
# AVI_CE_2023_2/Provas/Blocos.xlsx. Itens isolados nao recebem efeito testlet.
# A definicao e substantiva (estimulos comuns), nao inferida das correlacoes.
# Centralizada aqui para permitir revisao junto aos cadernos de prova.
blocos_por_serie <- list(
  list(2:4, 5:7, 8:9, 10:11, 12:13, 14:15, 16:17),
  list(2:4, 5:7, 8:11, 12:13, 14:15),
  list(1:3, 4:6, 7:8, 9:10, 11:14, 15:16, 17:18, 19:21, 22:24, 25:26)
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

executar_avi <- function(pasta) {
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
  csv(data.frame(item = itens, gabarito = chave, testlet = specific), "mapa_itens.csv")
  csv(data.frame(n_original, n_nao_avaliado, n_repetida, n_conflito,
    n_sem_resposta, n_elegivel = sum(Nh), n_analisado = nrow(y)), "fluxo_amostra.csv")
  csv(data.frame(item = itens, n_observado = colSums(!is.na(y)),
    proporcao_acerto = colMeans(y, na.rm = TRUE)), "descritivas_itens.csv")
  saveRDS(list(serie = serie, amostragem = amostragem, n_amostra = n_amostra,
    semente = semente, omissao = omissao, blocos = blocos, arquivo = arquivo,
    calcular_SE = calcular_SE, ciclos = ciclos), file.path(saida, "configuracao.rds"))
  if (somente_preparar) {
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
