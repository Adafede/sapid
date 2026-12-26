sign_test_pvalue <- function(x, md = 0) {
  diffs <- x[!is.na(x)] - md
  nz <- diffs[diffs != 0]
  if (length(nz) == 0L) {
    return(1)
  }
  stats::binom.test(sum(nz > 0), length(nz), p = 0.5)$p.value
}

pratt_wilcox_pvalue <- function(x, md = 0) {
  diffs <- x[!is.na(x)] - md
  n <- length(diffs)
  if (n == 0L) {
    return(1)
  }
  n0 <- sum(diffs == 0)
  if (n0 == n) {
    return(1)
  }
  nz_idx <- which(diffs != 0)
  abs_nz <- abs(diffs[nz_idx])
  r_nz <- rank(abs_nz, ties.method = "average") + n0
  w_plus <- sum(r_nz[diffs[nz_idx] > 0])
  if (n < 50L) {
    # Exact null distribution of the doubled (integer) rank sum over all sign
    # assignments, built by convolution.
    r2 <- as.integer(round(2 * r_nz))
    prob <- 1
    for (r in r2) {
      prob <- (c(prob, numeric(r)) + c(numeric(r), prob)) / 2
    }
    dev <- abs(2 * (seq_along(prob) - 1L) - sum(r2))
    return(min(1, sum(prob[dev >= abs(4 * w_plus - sum(r2)) - 1e-6])))
  }
  mu_w <- sum(r_nz) / 2
  var_w <- sum(r_nz^2) / 4
  z <- (abs(w_plus - mu_w) - 0.5) / sqrt(var_w)
  min(1, 2 * stats::pnorm(-z))
}

fit_afc_psychometric <- function(
  conc,
  k,
  n,
  m = 3L,
  lambda = 0.05,
  n_grid = 200L
) {
  if (length(conc) != length(k) || length(conc) != length(n)) {
    stop("'conc', 'k', and 'n' must have the same length.", call. = FALSE)
  }
  if (!is_scalar_finite(m) || m < 2) {
    stop("'m' must be a single numeric value >= 2.", call. = FALSE)
  }
  if (!is_scalar_finite(lambda) || lambda < 0) {
    stop("'lambda' must be a single non-negative finite number.", call. = FALSE)
  }
  if (!is_scalar_int_ge(n_grid, 2L)) {
    stop("'n_grid' must be a single integer >= 2.", call. = FALSE)
  }
  conc <- as_num(conc)
  k <- as_num(k)
  n <- as_num(n)
  valid <- is.finite(conc) & is.finite(k) & is.finite(n) & (conc > 0) & (n > 0)
  conc <- conc[valid]
  k <- k[valid]
  n <- n[valid]
  if (length(conc) == 0L) {
    stop(
      "At least one valid positive concentration with n > 0 is required.",
      call. = FALSE
    )
  }
  if (any(k < 0 | k > n)) {
    stop("'k' must satisfy 0 <= k <= n.", call. = FALSE)
  }
  if (any(k != floor(k) | n != floor(n))) {
    stop("'k' and 'n' must contain integer counts.", call. = FALSE)
  }
  if (length(unique(conc)) < 2L) {
    stop(
      "At least two distinct concentrations are required to estimate a ",
      "threshold.",
      call. = FALSE
    )
  }
  gamma <- 1 / as.numeric(m)
  x <- log10(conc)

  neg_ll <- function(par) {
    mu <- par[1L]
    log_slope <- par[2L]
    slope <- exp(log_slope)
    p <- gamma + (1 - gamma) * stats::plogis(slope * (x - mu))
    p <- pmin(pmax(p, 1e-12), 1 - 1e-12)
    -sum(k * log(p) + (n - k) * log(1 - p)) + 0.5 * lambda * (log_slope^2)
  }

  opt <- stats::optim(
    par = c(mean(x), log(2)),
    fn = neg_ll,
    method = "BFGS",
    hessian = TRUE
  )
  mu_hat <- opt$par[1L]
  log_slope_hat <- opt$par[2L]
  slope_hat <- exp(log_slope_hat)

  if (opt$convergence != 0L) {
    warning("optim() did not converge: ", opt$message, call. = FALSE)
  }
  if (mu_hat < min(x) || mu_hat > max(x)) {
    warning(
      "Estimated threshold lies outside the tested concentration range; ",
      "it is an extrapolation.",
      call. = FALSE
    )
  }

  h_mat <- opt$hessian
  h_sym <- 0.5 * (h_mat + t(h_mat))
  chol_h <- if (all(is.finite(h_sym)) && rcond(h_sym) > .Machine$double.eps) {
    tryCatch(chol(h_sym), error = function(e) NULL)
  } else {
    NULL
  }
  if (!is.null(chol_h)) {
    cov_mat <- chol2inv(chol_h)
  } else {
    warning(
      "Hessian is singular or non-finite; confidence band is NA.",
      call. = FALSE
    )
    cov_mat <- matrix(NA_real_, 2L, 2L)
  }

  x_grid <- seq(min(x), max(x), length.out = as.integer(n_grid))
  eta <- slope_hat * (x_grid - mu_hat)
  d_mu <- -slope_hat
  d_ls <- eta
  var_eta <- pmax(
    0,
    (d_mu^2) *
      cov_mat[1L, 1L] +
      2 * d_mu * d_ls * cov_mat[1L, 2L] +
      (d_ls^2) * cov_mat[2L, 2L]
  )
  se_eta <- sqrt(var_eta)

  z_975 <- stats::qnorm(0.975)
  y_hat <- gamma + (1 - gamma) * stats::plogis(eta)
  y_lo <- gamma + (1 - gamma) * stats::plogis(eta - z_975 * se_eta)
  y_hi <- gamma + (1 - gamma) * stats::plogis(eta + z_975 * se_eta)

  list(
    curve = data.frame(
      x = 10^x_grid,
      y = y_hat,
      ymin = y_lo,
      ymax = y_hi,
      stringsAsFactors = FALSE
    ),
    mu = mu_hat,
    slope = slope_hat,
    ec50 = 10^mu_hat,
    gamma = gamma,
    p_threshold = (1 + gamma) / 2
  )
}
