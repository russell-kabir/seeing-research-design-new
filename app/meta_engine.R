# =============================================================================
# Meta-analysis engine (base R only, so it runs in the browser via webR).
# Mirrors metafor::rma() conventions so students can check the numbers in R:
#   tau² by REML (default), DerSimonian–Laird, or 0 (common/"fixed" effect);
#   optional Knapp–Hartung adjustment; I² and H² from the estimated tau²
#   (Higgins & Thompson, 2002, "typical" within-study variance); Q-profile CIs
#   for tau², I², H² (Viechtbauer, 2007); prediction interval as in predict.rma.
# Verified against metafor 4.x in tests/ (see README).
# =============================================================================

ma_fit <- function(y, v, X = NULL, method = "REML", knha = FALSE, level = .95) {
  y <- as.numeric(y); v <- as.numeric(v); k <- length(y)
  if (is.null(X)) X <- matrix(1, k, 1, dimnames = list(NULL, "intrcpt"))
  X <- as.matrix(X); p <- ncol(X); dfr <- k - p
  if (k < 2 || dfr < 1) return(NULL)
  wf <- 1 / v
  XtWX0 <- crossprod(X, wf * X)
  if (qr(X)$rank < p) return(NULL)
  b0 <- solve(XtWX0, crossprod(X, wf * y))
  QE <- sum(wf * (y - X %*% b0)^2)
  Pf <- diag(wf, k) - (wf * X) %*% solve(XtWX0) %*% t(wf * X)
  trP <- sum(diag(Pf))
  tau2 <- 0
  if (method == "DL") tau2 <- max(0, (QE - dfr) / trP)
  if (method == "REML") {
    nll <- function(t2) {
      w <- 1 / (v + t2); A <- crossprod(X, w * X)
      b <- solve(A, crossprod(X, w * y)); r <- y - X %*% b
      0.5 * (sum(log(v + t2)) + as.numeric(determinant(A)$modulus) + sum(w * r^2))
    }
    up <- max(1, 10 * stats::var(y), 10 * max(v))
    o <- stats::optimize(nll, c(0, up), tol = 1e-12)
    tau2 <- if (nll(0) <= o$objective) 0 else o$minimum
  }
  w <- 1 / (v + tau2)
  A <- crossprod(X, w * X)
  vb <- solve(A)
  b <- as.numeric(vb %*% crossprod(X, w * y))
  res <- as.numeric(y - X %*% b)
  s2kh <- if (knha) sum(w * res^2) / dfr else 1
  vb <- vb * s2kh
  se <- sqrt(diag(vb))
  stat <- b / se
  crit <- if (knha) stats::qt(1 - (1 - level) / 2, dfr) else stats::qnorm(1 - (1 - level) / 2)
  pval <- if (knha) 2 * stats::pt(-abs(stat), dfr) else 2 * stats::pnorm(-abs(stat))
  # omnibus test of moderators (all but the intercept)
  QM <- NA; QMp <- NA; QMdf <- c(p - 1, if (knha) dfr else NA)
  if (p > 1) {
    idx <- 2:p
    QM <- as.numeric(t(b[idx]) %*% solve(vb[idx, idx, drop = FALSE]) %*% b[idx])
    if (knha) { QM <- QM / (p - 1); QMp <- stats::pf(QM, p - 1, dfr, lower.tail = FALSE) }
    else QMp <- stats::pchisq(QM, p - 1, lower.tail = FALSE)
  }
  vt <- dfr / trP                      # "typical" within-study variance
  I2 <- 100 * tau2 / (vt + tau2); H2 <- (vt + tau2) / vt
  if (method == "FE") { I2 <- max(0, 100 * (QE - dfr) / QE); H2 <- QE / dfr }   # as metafor: Q-based for common-effect models
  # prediction interval (intercept-only models)
  pi <- c(NA, NA)
  if (p == 1) pi <- b[1] + c(-1, 1) * crit * sqrt(se[1]^2 + tau2)
  list(k = k, p = p, b = b, se = se, stat = stat, pval = pval, ci.lb = b - crit * se, ci.ub = b + crit * se,
       tau2 = tau2, tau = sqrt(tau2), QE = QE, QEdf = dfr, QEp = stats::pchisq(QE, dfr, lower.tail = FALSE),
       QM = QM, QMp = QMp, QMdf = QMdf, I2 = I2, H2 = H2, vt = vt, pi.lb = pi[1], pi.ub = pi[2],
       w = w / sum(w) * 100, method = method, knha = knha, names = colnames(X), X = X, y = y, v = v, crit = crit)
}

# Q-profile confidence interval for tau² (and the I², H² it implies)
ma_qprofile <- function(fit, level = .95) {
  if (is.null(fit)) return(NULL)
  y <- fit$y; v <- fit$v; X <- fit$X; dfr <- fit$QEdf
  Qgen <- function(t2) { w <- 1 / (v + t2); b <- solve(crossprod(X, w * X), crossprod(X, w * y)); sum(w * (y - X %*% b)^2) }
  hi_crit <- stats::qchisq(1 - (1 - level) / 2, dfr); lo_crit <- stats::qchisq((1 - level) / 2, dfr)
  find <- function(crit) {
    if (Qgen(0) < crit) return(0)
    up <- max(1, 10 * stats::var(y)); while (Qgen(up) > crit && up < 1e6) up <- up * 4
    stats::uniroot(function(t2) Qgen(t2) - crit, c(0, up), tol = 1e-10)$root
  }
  lb <- find(hi_crit); ub <- find(lo_crit)
  vt <- fit$vt
  list(tau2 = c(lb, ub), tau = sqrt(c(lb, ub)), I2 = 100 * c(lb, ub) / (vt + c(lb, ub)), H2 = (vt + c(lb, ub)) / vt)
}

# Egger-type regression test (metafor::regtest default: mixed-effects model with the SE as predictor)
ma_egger <- function(y, v, method = "REML", knha = FALSE) {
  f <- ma_fit(y, v, cbind(intrcpt = 1, sei = sqrt(v)), method, knha)
  if (is.null(f)) return(NULL)
  list(stat = f$stat[2], p = f$pval[2], b = f$b[2], limit = f$b[1], df = if (knha) f$QEdf else NA)
}

# Leave-one-out and cumulative analyses
ma_loo <- function(y, v, method = "REML", knha = FALSE) {
  lapply(seq_along(y), function(i) ma_fit(y[-i], v[-i], method = method, knha = knha))
}
ma_cumul <- function(y, v, ord, method = "REML", knha = FALSE) {
  o <- order(ord); lapply(seq_along(o), function(j) if (j < 2) NULL else ma_fit(y[o[1:j]], v[o[1:j]], method = method, knha = knha))
}

# Permutation test for moderators (Higgins & Thompson, 2004)
ma_permtest <- function(y, v, X, method = "REML", knha = FALSE, iter = 1000, seed = 1) {
  f0 <- ma_fit(y, v, X, method, knha); if (is.null(f0) || ncol(X) < 2) return(NULL)
  k <- length(y)
  old <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv()) else NULL
  set.seed(seed)
  on.exit(if (!is.null(old)) assign(".Random.seed", old, envir = globalenv()))
  exact <- k <= 7
  perms <- if (exact) {
    pm <- function(v) if (length(v) <= 1) list(v) else do.call(c, lapply(seq_along(v), function(i) lapply(pm(v[-i]), function(r) c(v[i], r))))
    pm(seq_len(k))
  } else c(list(seq_len(k)), replicate(iter - 1, sample.int(k), simplify = FALSE))
  qm <- vapply(perms, function(o) { f <- ma_fit(y, v, X[o, , drop = FALSE], method, knha); if (is.null(f)) NA_real_ else f$QM }, 0)
  list(p = mean(qm >= f0$QM - 1e-10, na.rm = TRUE), n = sum(is.finite(qm)), exact = exact)
}

# ---- Effect sizes ---------------------------------------------------------------
# Correlation -> Fisher's z (metafor "ZCOR")
es_zcor <- function(x, y) {
  ok <- is.finite(x) & is.finite(y); n <- sum(ok)
  if (n < 4 || stats::sd(x[ok]) == 0 || stats::sd(y[ok]) == 0) return(c(r = NA, n = n, yi = NA, vi = NA))
  r <- stats::cor(x[ok], y[ok])
  c(r = r, n = n, yi = atanh(r), vi = 1 / (n - 3))
}
# Standardized mean change, raw-score standardization (metafor "SMCR"): post minus pre over SD(pre)
es_smcr <- function(pre, post) {
  ok <- is.finite(pre) & is.finite(post); n <- sum(ok)
  if (n < 4 || stats::sd(pre[ok]) == 0) return(c(r = NA, n = n, yi = NA, vi = NA, m1 = NA, m2 = NA, sd1 = NA))
  ri <- stats::cor(pre[ok], post[ok]); m1 <- mean(post[ok]); m2 <- mean(pre[ok]); sd1 <- stats::sd(pre[ok])
  m <- n - 1; cm <- exp(lgamma(m / 2) - log(sqrt(m / 2)) - lgamma((m - 1) / 2))   # exact small-sample correction
  yi <- cm * (m1 - m2) / sd1
  vi <- 2 * (1 - ri) / n + yi^2 / (2 * n)
  c(r = ri, n = n, yi = yi, vi = vi, m1 = m1, m2 = m2, sd1 = sd1)
}
