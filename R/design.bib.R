# Incomplete block designs: exact or approximately balanced incomplete block designs (BIBD).

.bib_initial <- function(v, k, r, b) {
# Bipartite construction with treatment and block degrees of k.
  X <- matrix(0L, b, v)
  faltan <- rep.int(r, v)
  for (i in seq_len(b)) {
    candidatos <- which(faltan > 0L)
    if (length(candidatos) < k) return(NULL)
    orden <- order(-faltan[candidatos], runif(length(candidatos)))
    elegidos <- candidatos[orden[seq_len(k)]]
    X[i, elegidos] <- 1L
    faltan[elegidos] <- faltan[elegidos] - 1L
  }
  if (any(faltan != 0L)) return(NULL)
  X
}

.bib_look <- function(v, k, r, b, exact, iterations) {
  objetivo <- r * (k - 1) / (v - 1)
  mejor <- NULL
  mejor_perdida <- Inf
  # Restarting makes the method less dependent on the initial configuration..
  for (reinicio in seq_len(5L)) {
    X <- .bib_initial(v, k, r, b)
    if (is.null(X)) next
    C <- crossprod(X)
    diag(C) <- 0L
    perdida <- sum((C[upper.tri(C)] - objetivo)^2)
    if (perdida < mejor_perdida) {
      mejor <- X
      mejor_perdida <- perdida
    }
    if (exact && perdida < 1e-9) break
    if (b < 2L) next
    for (paso in seq_len(iterations)) {
      filas <- sample.int(b, 2L)
      a <- which(X[filas[1L], ] == 1L & X[filas[2L], ] == 0L)
      d <- which(X[filas[1L], ] == 0L & X[filas[2L], ] == 1L)
      if (!length(a) || !length(d)) next
      a <- sample(a, 1L)
      d <- sample(d, 1L)
      # 2x2 swap: preserves k and r exact.
      Y <- X
      Y[filas[1L], a] <- 0L
      Y[filas[1L], d] <- 1L
      Y[filas[2L], d] <- 0L
      Y[filas[2L], a] <- 1L
      CY <- crossprod(Y)
      diag(CY) <- 0L
      nueva <- sum((CY[upper.tri(CY)] - objetivo)^2)
      temperatura <- max(0.01, 1.5 * (1 - paso / iterations)^2)
      if (nueva <= perdida || runif(1L) < exp((perdida - nueva) / temperatura)) {
        X <- Y
        perdida <- nueva
        if (perdida < mejor_perdida) {
          mejor <- X
          mejor_perdida <- perdida
        }
        if (exact && perdida < 1e-9) break
      }
    }
    if (exact && mejor_perdida < 1e-9) break
  }
  list(X = mejor, perdida = mejor_perdida)
}

design.bib <- function(trt, k, r.max = NULL, serie = 2, seed = 0,
                     kinds = "Super-Duper", balance = c("exact", "approximate"),
                      iterations = 3000L) {
  balance <- match.arg(balance)
  v <- length(trt)
  if (v < 3L || length(k) != 1L || is.na(k) || k != as.integer(k) ||
      k < 2L || k >= v) stop("Length(trt) > k >= 2 is required, with at least 3 treatments.")
  if (anyNA(trt) || anyDuplicated(as.character(trt)))
    stop("The treatments must be unique and contain no null values (NA).")
  if (length(serie) != 1L || !is.finite(serie) || serie < 0 || serie != as.integer(serie))
    stop("'serie' must be a non-negative integer.")
  if (is.null(r.max)) {
    r.limite <- if (balance == "exact") choose(v - 1L, k - 1L) else v
  } else {
    if (length(r.max) != 1L || !is.finite(r.max) || r.max < 1 ||
        r.max != as.integer(r.max)) stop("'r.max' must be a positive integer.")
    r.limite <- r.max
  }
  if (!is.finite(r.limite)) stop("The problem is too big: establish 'r.max'.")
  if (length(iterations) != 1L || !is.finite(iterations) ||
      iterations < 1 || iterations != as.integer(iterations))
    stop("'iterations' must be a positive integer.")
  if (length(seed) != 1L || is.na(seed) || seed != as.integer(seed) || seed < 0)
    stop("'seed' must be a non-negative integer.")
  if (seed == 0L) seed <- sample.int(.Machine$integer.max, 1L)
  set.seed(seed, kind = kinds)

  # Avoid excessive allocations; it can be scaled up for large experiments.
  max_bloques <- 5000L
  r.candidatos <- seq_len(min(r.limite, max_bloques))
  r.candidatos <- r.candidatos[(v * r.candidatos) %% k == 0L]
  if (balance == "exact") {
    r.candidatos <- r.candidatos[(r.candidatos * (k - 1L)) %% (v - 1L) == 0L]
    r.candidatos <- r.candidatos[v * r.candidatos / k >= v]
  } else {
    # Each pair must have at least the possibility of matching once.
    r.candidatos <- r.candidatos[r.candidatos * (k - 1L) >= v - 1L]
  }
  r.candidatos <- r.candidatos[v * r.candidatos / k <= max_bloques]
  if (!length(r.candidatos))
    stop("There are no admissible parameters for this k and r.max. Increase r.max or change k.")

  resultado <- NULL
  r <- b <- NA_integer_
  r.completo <- choose(v - 1L, k - 1L)
  b.completo <- choose(v, k)

  for (rr in r.candidatos) {
    bb <- as.integer(v * rr / k)
    if (balance == "exact" && rr == r.completo && b.completo <= max_bloques) {
      md <- t(combn(seq_len(v), k))
      X <- matrix(0L, nrow(md), v)
      X[cbind(rep(seq_len(nrow(md)), each = k), as.vector(t(md)))] <- 1L
      resultado <- list(X = X, perdida = 0)
    } else {
      resultado <- .bib_look(v, k, rr, bb,
                               exact = (balance == "exact"),
                               iterations = as.integer(iterations))
    }
    if (!is.null(resultado$X) &&
        (balance == "approximate" || resultado$perdida < 1e-9)) {
      r <- rr
      b <- bb
      break
    }
    resultado <- NULL
  }
  if (is.null(resultado)) {
    stop("No exact BIB design was found within the repetition limit.",
         "Try a larger r.max, more iterations, or balance='approximate'.")
  }

  X <- resultado$X
  X <- X[sample.int(b), , drop = FALSE]
  md <- t(apply(X, 1L, function(fila) sample(which(fila == 1L))))
  if (!is.matrix(md)) md <- matrix(md, nrow = b)
  incidencia <- matrix(0L, b, v)
  incidencia[cbind(rep(seq_len(b), each = k), as.vector(t(md)))] <- 1L
  pares <- crossprod(incidencia)
  repeticiones <- diag(pares)
  frecuencias <- pares[upper.tri(pares)]
  lambda.teorico <- r * (k - 1) / (v - 1)
  es.exact <- all(frecuencias == lambda.teorico)
  # The efficiency formula for a BIBD is only displayed when it is exact.
  eficiencia <- if (es.exact) lambda.teorico * v / (r * k) else NA_real_

  numero <- 10^max(1L, serie)
  book <- data.frame(
    plots = rep(seq_len(b) * numero, each = k) + rep(seq_len(k), b),
    block = factor(rep(seq_len(b), each = k)),
    trt = factor(trt[as.vector(t(md))], levels = trt)
  )
  names(book)[3L] <- deparse(substitute(trt))
  parameters <- list(design = if (es.exact) "bib" else "bib-approximate",
                     trt = trt, k = k, serie = serie, seed = seed,
                     kinds = kinds, balance = balance, r.max = r.max)
  statistics <- data.frame(lambda = if (es.exact) lambda.teorico else NA_real_,
                           treatmeans = v, blockSize = k,
                           blocks = b, r = r, Efficiency = eficiencia,
                           lambda.media = lambda.teorico,                           
                           par.min = min(frecuencias),
                           par.max = max(frecuencias),
                           balance.exact = es.exact)
  rownames(statistics) <- "values"
  dimnames(pares) <- list(as.character(trt), as.character(trt))
  cat("\nParameters BIB\n==============",
      "\nBalance     :", if (es.exact) "exact" else "approximate",
      "\nLambda media:", lambda.teorico,
      "\nTreatments  :", v,
      "\nBlock size  :", k,
      "\nBlocks      :", b,
      "\nReplication :", r,
      "\nPair min/max:", min(frecuencias), "/", max(frecuencias),
      "\nEfficiency  :", if (es.exact) as.character(eficiencia) else "NA (no BIBD exact)",
      "\n\n")
  list(parameters = parameters, statistics = statistics, sketch = matrix(book[, 3], byrow = TRUE, ncol = k),
       book = book, concurrences = pares,
       pair.frequency = table(frecuencias),
       replication = setNames(as.integer(repeticiones), as.character(trt)))
}
