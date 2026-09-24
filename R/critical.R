## Simulate nsim values of lambda* for samples of size k from N(0, 1).
## lambda* is scale-free once divided by sigma^2, so sigma = 1 suffices.
## Fully vectorised; works in chunks so memory stays around chunk * k doubles.
skm2_sim_lambda <- function(k, nsim, chunk = max(1000L, floor(5e6 / k))) {
  stopifnot(k >= 2)
  out  <- numeric(nsim)
  done <- 0L
  while (done < nsim) {
    m <- min(chunk, nsim - done)
    M <- matrix(stats::rnorm(m * k), m, k)
    M <- matrix(M[order(row(M), M)], m, k, byrow = TRUE)   # sort each row
    M <- M - rowMeans(M)
    S <- M[, 1]
    Bmax <- S^2 * k / (k - 1)                               # j = 1
    if (k > 2) for (j in 2:(k - 1)) {
      S <- S + M[, j]
      Bmax <- pmax(Bmax, S^2 * k / (j * (k - j)))
    }
    out[done + seq_len(m)] <- Bmax
    done <- done + m
  }
  pi * out / (2 * (pi - 2))
}

## Critical values from simulated lambdas, using the paper's rule: the
## (nsim * alpha)-th largest value. Also returns an approximate 95% Monte
## Carlo interval from the binomial distribution of order statistics.
skm2_quantiles <- function(lam, alpha) {
  n  <- length(lam)
  ls <- sort(lam, decreasing = TRUE)
  r  <- pmax(1L, floor(n * alpha))
  h  <- ceiling(1.96 * sqrt(n * alpha * (1 - alpha)))
  list(crit  = ls[r],
       lower = ls[pmin(n, r + h)],
       upper = ls[pmax(1L, r - h)])
}

## Single simulated critical value
skm2_critical <- function(k, alpha = 0.01, nsim = 10000) {
  skm2_quantiles(skm2_sim_lambda(k, nsim), alpha)$crit
}

#' Number of cores to use for simulation
#'
#' Chooses how many worker processes [skm2_make_table()] and [skm2_table()]
#' use by default:
#'
#' * the option `skm2.cores`, if set (e.g. `options(skm2.cores = 2)`);
#' * otherwise the number of physical cores less one, so the machine stays
#'   responsive (falling back to logical cores if physical cores cannot be
#'   detected, and to 1 if neither can);
#' * at most 2 when running under `R CMD check` with
#'   `_R_CHECK_LIMIT_CORES_` set, as CRAN requires.
#'
#' @return A positive integer.
#' @export
#' @examples
#' skm2_cores()
skm2_cores <- function() {
  opt <- getOption("skm2.cores")
  if (!is.null(opt)) return(max(1L, as.integer(opt)))
  n <- suppressWarnings(parallel::detectCores(logical = FALSE))
  if (is.na(n)) n <- suppressWarnings(parallel::detectCores())
  if (is.na(n)) n <- 1L
  n <- max(1L, as.integer(n) - 1L)
  lim <- Sys.getenv("_R_CHECK_LIMIT_CORES_", "")
  if (nzchar(lim) && !identical(toupper(lim), "FALSE")) n <- min(n, 2L)
  n
}

#' Regenerate the table of SKM2 critical values
#'
#' Simulates the critical values \eqn{\lambda^*(\alpha; k)} as described in
#' Section 2 of Triggs et al. (1997): `nsim` samples of size \eqn{k} are
#' drawn from a standard normal distribution, \eqn{\lambda^*} is computed for
#' each, and the critical value is the \eqn{(n_{sim}\alpha)}-th largest.
#'
#' For \eqn{k = 2} the distribution is known exactly:
#' \eqn{\lambda^* = \pi/(2(\pi - 2)) \chi^2_1}, and this is used when
#' `exact2 = TRUE`.
#'
#' Each value of \eqn{k} gets its own L'Ecuyer-CMRG random number stream,
#' derived from `seed`, so the result for a given `seed` is the same whatever
#' the number of cores. The caller's random number generator state is
#' restored afterwards. In parallel runs the values of \eqn{k} are sent to
#' the workers in batches, largest first, since they take longest.
#'
#' @param k Integer vector of sample sizes (the original table is `2:99`).
#' @param alpha Numeric vector of test sizes; these become the columns.
#' @param nsim Number of simulated samples per value of `k`. The original
#'   table used 10,000.
#' @param seed Optional random number seed, for reproducibility.
#' @param exact2 Use the exact values for \eqn{k = 2}?
#' @param cores Number of worker processes; defaults to [skm2_cores()].
#'   Small jobs are always run serially, since starting workers would take
#'   longer than the simulation. Parallel runs use [parallel::makeCluster()],
#'   which works on all platforms.
#' @param progress Show a progress bar? Defaults to [interactive()]. Uses
#'   the \pkg{cli} package (with an estimated time remaining) if it is
#'   installed, and [utils::txtProgressBar()] otherwise. Progress is
#'   measured in simulated values, so it reflects the time taken by each
#'   \eqn{k} rather than the number of \eqn{k} completed.
#'
#' @return A numeric matrix with rows named by `k` and columns by `alpha`,
#'   in the same layout as [crit_table], so it can be passed to the `table`
#'   argument of [skm2()]. Attributes `lower` and `upper` hold approximate
#'   95% Monte Carlo intervals for each entry, and `nsim` records the number
#'   of simulations.
#'
#' @seealso [skm2_table()] to regenerate and save the default table,
#'   [crit_table], [balpha_1997], [skm2_cores()]
#' @export
#' @examples
#' tab <- skm2_make_table(k = 2:6, nsim = 2000, seed = 1)
#' tab
#' attr(tab, "upper") - attr(tab, "lower")   # Monte Carlo precision
#'
#' \dontrun{
#' ## Full table with 10 times the original simulation effort
#' tab <- skm2_make_table(nsim = 1e5, seed = 1997)
#' }
skm2_make_table <- function(k = 2:99, alpha = c(0.1, 0.05, 0.01),
                            nsim = 1e5, seed = NULL, exact2 = TRUE,
                            cores = skm2_cores(), progress = interactive()) {
  k <- as.integer(k)
  stopifnot(length(k) >= 1, all(k >= 2),
            all(alpha > 0 & alpha < 1), nsim * min(alpha) >= 1)

  ## --- one L'Ecuyer-CMRG stream per k, independent of the number of cores
  genv <- globalenv()
  had_seed <- exists(".Random.seed", envir = genv, inherits = FALSE)
  if (is.null(seed)) seed <- sample.int(.Machine$integer.max, 1L)
  old_seed <- if (had_seed) get(".Random.seed", envir = genv) else NULL
  old_kind <- RNGkind()
  on.exit({
    RNGkind(old_kind[1], old_kind[2], old_kind[3])
    if (had_seed) assign(".Random.seed", old_seed, envir = genv)
    else if (exists(".Random.seed", envir = genv, inherits = FALSE))
      rm(".Random.seed", envir = genv)
  }, add = TRUE)
  RNGkind("L'Ecuyer-CMRG")
  set.seed(seed)
  s <- get(".Random.seed", envir = genv)
  tasks <- vector("list", length(k))
  for (i in seq_along(k)) {
    s <- parallel::nextRNGStream(s)
    tasks[[i]] <- list(k = k[i], stream = s)
  }

  one_k <- function(task) {
    kk <- task$k
    if (exact2 && kk == 2L) {
      v <- pi / (2 * (pi - 2)) * stats::qchisq(1 - alpha, 1)
      return(list(crit = v, lower = v, upper = v))
    }
    assign(".Random.seed", task$stream, envir = globalenv())
    quant(sim(kk, nsim), alpha)
  }

  ## --- decide whether parallel is worthwhile
  work  <- nsim * sum(k[!(exact2 & k == 2L)])     # normals to generate
  cores <- max(1L, min(as.integer(cores), length(k)))
  if (work < 2e7) cores <- 1L

  if (cores > 1L) {
    ## Self-contained copies of the helpers, so this works with
    ## devtools::load_all() as well as with the installed package.
    sim   <- skm2_sim_lambda; environment(sim)   <- globalenv()
    quant <- skm2_quantiles;  environment(quant) <- globalenv()
    environment(one_k) <- list2env(
      list(alpha = alpha, nsim = nsim, exact2 = exact2,
           sim = sim, quant = quant),
      parent = globalenv())
  } else {
    sim   <- skm2_sim_lambda
    quant <- skm2_quantiles
  }

  ## --- progress, measured in simulated values (the cost of each k)
  wt <- ifelse(exact2 & k == 2L, 0, k)
  pb <- .make_progress(sum(wt), progress && sum(wt) > 0,
                       sprintf("Simulating %d table rows", length(k)))
  on.exit(pb$close(), add = TRUE)
  res <- vector("list", length(k))

  if (cores > 1L) {
    cl <- parallel::makeCluster(cores)
    on.exit(parallel::stopCluster(cl), add = TRUE)
    ## One task per worker per batch, largest k first, so the batches are
    ## well balanced and the bar can move after each one.
    run <- order(k, decreasing = TRUE)
    for (b in split(run, ceiling(seq_along(run) / cores))) {
      res[b] <- parallel::parLapply(cl, tasks[b], one_k)
      pb$tick(sum(wt[b]))
    }
  } else {
    for (i in seq_along(tasks)) {
      res[[i]] <- one_k(tasks[[i]])
      pb$tick(wt[i])
    }
  }

  grab <- function(what) {
    m <- do.call(rbind, lapply(res, `[[`, what))
    dimnames(m) <- list(as.character(k), as.character(alpha))
    m
  }
  tab <- grab("crit")
  attr(tab, "lower") <- grab("lower")
  attr(tab, "upper") <- grab("upper")
  attr(tab, "nsim")  <- nsim
  attr(tab, "seed")  <- seed
  tab
}

## Look up a critical value in `table`; simulate (and cache) it if k or
## alpha is not in the table.
skm2_crit <- function(k, alpha, nsim, table) {
  col <- which(abs(as.numeric(colnames(table)) - alpha) < 1e-12)
  row <- match(as.character(k), rownames(table))
  if (length(col) == 1L && !is.na(row))
    return(unname(table[row, col]))
  key <- paste("sim", k, alpha, nsim, sep = "_")
  if (is.null(.skm2_cache[[key]])) {
    message(sprintf("Simulating critical value for k = %d, alpha = %g",
                    k, alpha))
    .skm2_cache[[key]] <- skm2_critical(k, alpha, nsim)
  }
  .skm2_cache[[key]]
}

## A minimal progress bar: cli if available (with ETA), else txtProgressBar.
## Returns a list with tick(n) and close(). The cli bar is attached to the
## caller's frame so it survives until the caller finishes.
.make_progress <- function(total, show, label = "Simulating",
                           envir = parent.frame()) {
  noop <- list(tick = function(n) invisible(NULL),
               close = function() invisible(NULL))
  if (!isTRUE(show)) return(noop)

  if (requireNamespace("cli", quietly = TRUE)) {
    id <- cli::cli_progress_bar(
      name = label, total = total, clear = FALSE, .envir = envir,
      format = paste("{cli::pb_name} {cli::pb_bar} {cli::pb_percent}",
                     "| {cli::pb_elapsed} elapsed | ETA {cli::pb_eta}"))
    return(list(
      tick  = function(n) cli::cli_progress_update(id = id, inc = n,
                                                   .envir = envir),
      close = function() cli::cli_progress_done(id = id, .envir = envir)))
  }

  bar <- utils::txtProgressBar(min = 0, max = total, style = 3)
  done <- 0
  list(tick  = function(n) {
         done <<- done + n
         utils::setTxtProgressBar(bar, done)
       },
       close = function() close(bar))
}
