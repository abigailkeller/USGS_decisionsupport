library(coda)

# Convergence checks used by run_model.R to decide when to stop sampling.
#
# The fit runs until every monitored quantity has split R-hat below
# RHAT_MAX and an effective sample size of at least ESS_MIN, checked every
# CHECK_EVERY iterations, up to MAX_ITER. Each check uses the second half of
# the samples so far (the first half is burn-in), which is also what the fit
# keeps.
RHAT_MAX <- 1.05
ESS_MIN <- 400
CHECK_EVERY <- 10000
MAX_ITER <- 300000

# second half of each chain's samples (the first half is burn-in)
second_half <- function(chains) {
  n <- nrow(chains[[1]])
  lapply(chains, function(ch) ch[(floor(n / 2) + 1):n, , drop = FALSE])
}

# split R-hat (Gelman et al., Bayesian Data Analysis, 3rd ed.): each chain is
# split in half, so a chain that is still drifting looks like two chains that
# disagree. `chains` is a list of matrices (draws x quantities); returns one
# value per column (NA for quantities that never vary, e.g. fixed at 0).
split_rhat <- function(chains) {
  n <- floor(nrow(chains[[1]]) / 2)
  halves <- unlist(lapply(chains, function(ch) {
    list(ch[1:n, , drop = FALSE], ch[(n + 1):(2 * n), , drop = FALSE])
  }), recursive = FALSE)
  means <- sapply(halves, colMeans)
  vars <- sapply(halves, function(h) apply(h, 2, var))
  if (is.null(dim(means))) {
    means <- matrix(means, nrow = 1)
    vars <- matrix(vars, nrow = 1)
  }
  W <- rowMeans(vars)
  B <- n * apply(means, 1, var)
  var_hat <- (n - 1) / n * W + B / n
  rhat <- sqrt(var_hat / W)
  # all draws identical: nothing to check
  rhat[W == 0 & B == 0] <- NA
  # stuck within each half but the halves disagree: not converged
  rhat[W == 0 & B > 0] <- Inf
  names(rhat) <- colnames(chains[[1]])
  rhat
}

# effective sample size, summed over chains (coda's spectral estimate); NA
# for quantities that never vary, 0 for one stuck in any chain
ess <- function(chains) {
  sapply(colnames(chains[[1]]), function(col) {
    per_chain <- lapply(chains, function(ch) ch[, col])
    sds <- sapply(per_chain, sd)
    if (all(sds == 0)) return(NA_real_)
    if (any(sds == 0)) return(0)
    tryCatch(sum(sapply(per_chain, function(v) effectiveSize(mcmc(v)))),
             error = function(e) 0)
  })
}

# convergence summary of the second half of `chains`
check_convergence <- function(chains, iterations) {
  kept <- second_half(chains)
  rhat <- split_rhat(kept)
  n_eff <- ess(kept)
  checked <- !is.na(rhat) & !is.na(n_eff)
  worst_rhat <- if (any(checked)) names(which.max(rhat[checked])) else NA
  worst_ess <- if (any(checked)) names(which.min(n_eff[checked])) else NA
  list(
    converged = all(rhat[checked] < RHAT_MAX & n_eff[checked] >= ESS_MIN),
    iterations = iterations,
    max_rhat = if (any(checked)) unname(rhat[worst_rhat]) else NA,
    max_rhat_param = worst_rhat,
    min_ess = if (any(checked)) unname(n_eff[worst_ess]) else NA,
    min_ess_param = worst_ess,
    n_not_converged = sum(rhat[checked] >= RHAT_MAX | n_eff[checked] < ESS_MIN),
    rhat_threshold = RHAT_MAX,
    ess_threshold = ESS_MIN,
    max_iterations = MAX_ITER
  )
}
