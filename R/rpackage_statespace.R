SERIES <- c("rent", "sale", "indicator", "gam")

# Input matrices
prepare_data <- function(long, regions, years,
                         q_ind = character(), g_ind = character(),
                         regressors = character(), no_log = character(), freq) {
  N <- length(regions); TT <- length(years) * freq
  long$t <- (match(long$year, years) - 1) * freq + long$sub
  # Centre each period and series
  log_rows <- !long$series %in% no_log
  long$l <- long$value
  long$l[log_rows] <- log(long$value[log_rows])
  key <- paste(long$t, long$series)
  long$l <- long$l - ave(long$l, key, FUN = function(v) mean(v, na.rm = TRUE))

  to_matrix <- function(s, col = "l") {
    M <- matrix(NA_real_, TT, N)
    d <- long[long$series == s, ]
    if (nrow(d) == 0 && s != "gam") stop("series '", s, "' not found in the data")
    M[cbind(d$t, match(d$region, regions))] <- d[[col]]
    M
  }
  ex <- c(q_ind, g_ind)
  Y <- do.call(cbind, lapply(c(SERIES, ex), to_matrix))
  SR <- to_matrix("rent", "se"); SS <- to_matrix("sale", "se")
  E  <- to_matrix("earnings")
  EX <- if (length(regressors)) do.call(cbind, lapply(regressors, to_matrix)) else matrix(0, TT, 0)
  if (anyNA(EX) || anyNA(E)) stop("Earnings and configured regressors need a value for every period and kraj.")
  list(Y = Y, SR = SR, SS = SS, E = E, EX = EX, N = N, TT = TT,
       K = length(ex), ex_names = ex, ex_type = c(rep("q", length(q_ind)), rep("g", length(g_ind))),
       J = length(regressors), reg_names = regressors,
       regions = regions, years = years, freq = freq,
       year_of = rep(years, each = freq))
}

make_index <- function(Y) ifelse(is.na(Y), 0, 1)

fill_missing <- function(Y) { Y[is.na(Y)] <- 0; Y }

# Model parameters
unpack <- function(th, N, theta_free = TRUE, K = 0, J = 0) {
  th <- unname(th)
  p <- list(beta = th[1], lambda = th[2], rho = 1 / (1 + exp(-th[3])), # rho in (0, 1)
       theta = if (theta_free) th[4] else 0,
       s_zeta = th[5], s_nu = th[6], s_z = th[7], s_m = th[8], kappa = th[9],
       alpha = th[9 + 1:N], c = th[9 + N + 1:N], d = th[9 + 2 * N + 1:N])
  b <- 9 + 3 * N
  p$ex_load <- p$ex_s <- numeric(K); p$ex_c <- matrix(0, K, N)
  for (k in seq_len(K)) {
    i0 <- b + (k - 1) * (2 + N)
    p$ex_load[k] <- th[i0 + 1]; p$ex_s[k] <- th[i0 + 2]; p$ex_c[k, ] <- th[i0 + 2 + 1:N]
  }
  p$kap_x <- if (J > 0) th[b + K * (2 + N) + 1:J] else numeric(0)
  p
}

matrices <- function(th, dat, theta_free = TRUE) {
  N <- dat$N; TT <- dat$TT; I <- diag(N); O <- matrix(0, N, N)
  p <- unpack(th, N, theta_free, dat$K, dat$J)

  # Observation equations
  H <- rbind(cbind(p$beta * I, I), # rent
             cbind(I, O), # sale
             cbind(p$lambda * I, O), # indicator
             cbind(p$beta * I, I)) # GAM/LOESS

  # State transitions for q and g
  F <- rbind(cbind(I, O), cbind(O, p$rho * I))

  Q <- rbind(cbind(p$s_zeta^2 * I,           p$theta * p$s_zeta^2 * I),
             cbind(p$theta * p$s_zeta^2 * I, (p$theta^2 * p$s_zeta^2 + p$s_nu^2) * I))

  # Intercepts, earnings and regressors
  KI <- if (dat$J > 0) do.call(cbind, lapply(p$kap_x, function(k) k * I)) else matrix(0, N, 0)
  Z0 <- matrix(0, N, dat$J * N)
  D <- rbind(cbind(p$alpha,       p$kappa * I, KI),
             cbind(rep(0, N),     O,           Z0),
             cbind(p$c,           O,           Z0),
             cbind(p$alpha + p$d, p$kappa * I, KI))

  # Measurement variances by period
  R <- cbind(dat$SR^2, dat$SS^2,
             matrix(p$s_z^2, TT, N), matrix(p$s_m^2, TT, N))

  # Optional indicators
  for (k in seq_len(dat$K)) {
    H <- rbind(H, if (dat$ex_type[k] == "q") cbind(p$ex_load[k] * I, O) else cbind(O, p$ex_load[k] * I))
    D <- rbind(D, cbind(p$ex_c[k, ], O, Z0))
    R <- cbind(R, matrix(p$ex_s[k]^2, TT, N))
  }
  R[is.na(R)] <- 1 # placeholder where y is missing

  list(R = R, Q = Q, H = H, F = F, D = D, p = p)
}

# Kalman filter
kalman_filter <- function(th, dat, theta_free = TRUE, P0_q = 10) {
  N <- dat$N; TT <- dat$TT; ns <- 2 * N
  mats <- matrices(th, dat, theta_free)
  H <- mats$H; F <- mats$F; Q <- mats$Q; D <- mats$D; R <- mats$R; p <- mats$p
  yv <- fill_missing(dat$Y); index <- make_index(dat$Y)

  beta00 <- rep(0, ns) # state at t = 0
  P00 <- diag(c(rep(P0_q, N), # q: almost diffuse
                rep((p$theta^2 * p$s_zeta^2 + p$s_nu^2) / (1 - p$rho^2), N))) # g: stationary

  like <- numeric(TT)
  b10 <- b11 <- matrix(0, TT, ns)
  P10s <- P11s <- array(0, c(ns, ns, TT))

  for (it in 1:TT) {
    Hit <- index[it, ] * H # zero rows if missing
    Dxt <- index[it, ] * (D %*% c(1, dat$E[it, ], dat$EX[it, ])) # zero if missing
    Rit <- diag(ifelse(index[it, ] == 1, R[it, ], 1)) # 1 if missing

    beta10 <- F %*% beta00 # prediction
    P10 <- F %*% P00 %*% t(F) + Q

    n10 <- yv[it, ] - Hit %*% beta10 - Dxt # prediction error
    F10 <- Hit %*% P10 %*% t(Hit) + Rit # its variance

    like[it] <- -0.5 * (log(2 * pi) * length(n10) + determinant(F10)$modulus[1] +
                          t(n10) %*% solve(F10, n10))

    K <- P10 %*% t(Hit) %*% solve(F10) # Kalman gain
    beta11 <- beta10 + K %*% n10 # update
    P11 <- P10 - K %*% Hit %*% P10

    b10[it, ] <- beta10; b11[it, ] <- beta11
    P10s[, , it] <- P10; P11s[, , it] <- P11
    beta00 <- beta11; P00 <- P11
  }
  list(like = like, b10 = b10, b11 = b11, P10 = P10s, P11 = P11s, mats = mats)
}

# Scalar likelihood updates by kraj
filter_likelihood <- function(th, dat, theta_free) {
  m <- matrices(th, dat, theta_free)
  N <- dat$N
  region <- seq_len(N)
  gap <- N + region
  rho <- m$p$rho
  Qq <- diag(m$Q)[region]
  Qg <- diag(m$Q)[gap]
  Qqg <- m$Q[cbind(region, gap)]
  q <- g <- qg <- numeric(N)
  qq <- rep(10, N)
  gg <- Qg / (1 - rho^2)

  y <- fill_missing(dat$Y)
  observed <- make_index(dat$Y)
  offset <- cbind(1, dat$E, dat$EX) %*% t(m$D)
  cols <- seq_len(ncol(y))
  kraje <- rep(region, times = 4L + dat$K)
  hq <- m$H[cbind(cols, kraje)]
  hg <- m$H[cbind(cols, N + kraje)]
  blocks <- split(cols, rep(seq_len(4L + dat$K), each = N))
  loglik <- 0
  for (t in seq_len(dat$TT)) {
    g <- rho * g
    qq <- qq + Qq
    gg <- rho^2 * gg + Qg
    qg <- rho * qg + Qqg
    for (i in blocks) {
      obs <- observed[t, i]
      a <- obs * hq[i]
      b <- obs * hg[i]
      cq <- qq * a + qg * b
      cg <- qg * a + gg * b
      v <- a * cq + b * cg + ifelse(obs == 1, m$R[t, i], 1)
      if (any(!is.finite(v) | v <= 0)) return(-Inf)
      e <- y[t, i] - obs * offset[t, i] - a * q - b * g
      if (t > 1L) loglik <- loglik - 0.5 * sum(log(2 * pi) + log(v) + e^2 / v)
      q <- q + cq * e / v
      g <- g + cg * e / v
      qq <- qq - cq^2 / v
      gg <- gg - cg^2 / v
      qg <- qg - cq * cg / v
    }
  }
  loglik
}

# Exclude the diffuse initial period
ofn <- function(th, dat, theta_free = TRUE) {
  val <- tryCatch(-filter_likelihood(th, dat, theta_free),
                  error = function(e) 1e10)
  if (!is.finite(val)) 1e10 else val
}

# Fixed-interval Kalman smoother
kalman_smoother <- function(kf) {
  TT <- nrow(kf$b11); F <- kf$mats$F
  bT <- kf$b11; PT <- kf$P11
  for (t in rev(seq_len(TT - 1L))) {
    J <- kf$P11[, , t] %*% t(F) %*% solve(kf$P10[, , t + 1])
    bT[t, ] <- kf$b11[t, ] + J %*% (bT[t + 1, ] - kf$b10[t + 1, ])
    PT[, , t] <- kf$P11[, , t] + J %*% (PT[, , t + 1] - kf$P10[, , t + 1]) %*% t(J)
  }
  list(bT = bT, PT = PT)
}

# Starting values and likelihood fit
start_values <- function(dat, rho0 = 0.5^(1 / dat$freq)) {
  N <- dat$N; Y <- dat$Y; sf <- 1 / sqrt(dat$freq)
  R <- Y[, 1:N]; S <- Y[, N + 1:N]; Z <- Y[, 2 * N + 1:N]; M <- Y[, 3 * N + 1:N]
  cm <- function(A) { v <- colMeans(A, na.rm = TRUE); v[is.na(v)] <- 0; v }
  base <- c(beta = 1, lambda = 1, rho = log(rho0 / (1 - rho0)), theta = 0,
    s_zeta = 0.02 * sf, s_nu = 0.02 * sf, s_z = 0.02, s_m = 0.02, kappa = 0,
    alpha = cm(R - S), c = cm(Z - S), d = cm(M - R))
  slope <- function(y, x) {
    ok <- !is.na(y) & !is.na(x); if (sum(ok) < 3) return(1)
    y <- y[ok] - mean(y[ok]); x <- x[ok] - mean(x[ok]); b <- sum(x * y) / sum(x^2)
    if (is.finite(b)) max(min(b, 2), -2) else 1
  }
  ex <- numeric(0)
  for (k in seq_len(dat$K)) {
    Zk <- Y[, (3 + k) * N + 1:N]
    ex <- c(ex, if (dat$ex_type[k] == "q") slope(Zk, S) else slope(Zk, R - S),
            0.02, if (dat$ex_type[k] == "q") cm(Zk - S) else cm(Zk))
  }
  c(base, ex, rep(0, dat$J))
}

estimate <- function(dat, theta_free = FALSE, start = start_values(dat)) {
  opt <- optim(start, ofn, dat = dat, theta_free = theta_free,
               method = "BFGS", control = list(maxit = 2000, reltol = 1e-10))
  list(th = opt$par, loglik = -opt$value, conv = opt$convergence,
       theta_free = theta_free)
}

# Smoothed rent and conditional uncertainty
rent_signal <- function(fit, dat) {
  kf <- kalman_filter(fit$th, dat, fit$theta_free)
  sm <- kalman_smoother(kf)
  p <- kf$mats$p; N <- dat$N
  qT <- sm$bT[, 1:N]; gT <- sm$bT[, N + 1:N]
  level <- sweep(p$beta * qT + gT + p$kappa * dat$E, 2, p$alpha, "+")
  for (j in seq_len(dat$J)) level <- level + p$kap_x[j] * dat$EX[, (j - 1) * N + 1:N]
  sd <- sapply(1:N, function(i) sapply(1:dat$TT, function(t) {
    a <- c(p$beta, 1); idx <- c(i, N + i)
    sqrt(drop(t(a) %*% sm$PT[idx, idx, t] %*% a))
  }))
  list(level = level, sd = sd, qT = qT, gT = gT)
}

# Validate and align the input CSV
prepare_rent_data <- function(long, freq, regions = NULL, q_ind = character(),
                              g_ind = character(), regressors = character(),
                              no_log = character()) {
  frequencies <- c(1L, 4L, 12L)
  if (length(freq) != 1L || !is.numeric(freq) || !freq %in% frequencies) {
    stop("Set model_frequency to 1 (annual), 4 (quarterly) or 12 (monthly).")
  }
  required <- c("year", "region", "series", "value", "se")
  missing <- setdiff(required, names(long))
  if (length(missing)) stop("Missing CSV columns: ", paste(missing, collapse = ", "))
  series <- c(SERIES, "earnings", q_ind, g_ind, regressors)
  if (anyDuplicated(series)) stop("Assign each series to only one model role.")
  if (any(no_log %in% c("rent", "sale", "gam"))) stop("Rent, sale and GAM values must be logged.")
  if (anyNA(long$series) || any(!nzchar(long$series))) stop("Every row needs a series name.")
  long <- long[long$series %in% series, , drop = FALSE]
  if (is.null(regions)) regions <- unique(long$region)
  if (length(regions) < 2L || anyNA(regions) || any(!nzchar(regions)) ||
      anyDuplicated(regions)) {
    stop("Supply at least two distinct kraj names.")
  }
  if (!all(regions %in% long$region)) stop("Some requested kraje have no rows for the configured series.")
  long <- long[long$region %in% regions, , drop = FALSE]

  if (!"frequency" %in% names(long)) long$frequency <- freq
  if (!is.numeric(long$frequency) || any(!long$frequency %in% frequencies) ||
      any(freq %% long$frequency != 0)) {
    stop("Every input frequency must be 1, 4 or 12 and divide model_frequency.")
  }
  if (!"sub" %in% names(long) && all(long$frequency == 1L)) long$sub <- 1L
  if (!is.numeric(long$year) || any(!is.finite(long$year)) ||
      any(long$year != trunc(long$year)) ||
      !is.numeric(long$sub) || any(!is.finite(long$sub)) ||
      any(long$sub != trunc(long$sub) | long$sub < 1 | long$sub > long$frequency)) {
    stop("Use integer years and sub from 1 to the row's frequency.")
  }
  if (!is.numeric(long$value)) stop("Supply numeric values for the model series.")
  used <- !is.na(long$value)
  if (any(!is.finite(long$value[used])) ||
      any(long$value[used & !long$series %in% no_log] <= 0)) {
    stop("Observed values must be finite and positive for series that are logged.")
  }
  required_series <- setdiff(series, "gam")
  absent <- setdiff(required_series, long$series[used])
  if (length(absent)) stop("No observed values for: ", paste(absent, collapse = ", "))
  measured <- used & long$series %in% c("rent", "sale")
  if (!is.numeric(long$se) || any(!is.finite(long$se[measured])) || any(long$se[measured] <= 0)) {
    stop("Each observed rent and sale price needs a positive log-scale standard error.")
  }

  years <- seq.int(min(long$year), max(long$year))
  if (length(years) * freq < 2L) stop("Supply at least two model periods.")
  long <- long[used, , drop = FALSE]
  width <- freq %/% long$frequency
  covariate <- long$series %in% c("earnings", regressors)
  # Measure at period end and repeat covariates within period
  long$sub <- long$sub * width - ifelse(covariate, width - 1L, 0L)
  copies <- ifelse(covariate, width, 1L)
  long <- long[rep(seq_len(nrow(long)), copies), , drop = FALSE]
  long$sub <- long$sub + sequence(copies) - 1L
  if (anyDuplicated(long[c("year", "sub", "region", "series")])) {
    stop("Multiple values for the same series, kraj and model period after frequency alignment.")
  }
  prepare_data(long, regions, years, q_ind, g_ind, regressors, no_log, freq)
}

target_periods <- function(dat, target) {
  k <- which(dat$year_of == target)
  if (length(k) != dat$freq) stop("Choose an integer target year within the input span.")
  k
}

# Fit and return one estimate per target period and kraj
fit_target_year <- function(dat, target) {
  k <- target_periods(dat, target)
  rent <- !is.na(dat$Y[, seq_len(dat$N), drop = FALSE])
  if (!any(rent)) stop("Supply observed rents outside the gap to fit the model.")
  bracketed <- vapply(seq_len(dat$N), function(i) {
    observed <- which(rent[, i])
    if (!length(observed)) return(rep(FALSE, length(k)))
    k > min(observed) & k < max(observed)
  }, logical(length(k)))
  fit <- estimate(dat)
  if (!is.finite(fit$loglik) || fit$loglik <= -1e10) stop("The model could not be fitted.")
  if (fit$conv != 0L) warning("Optimisation returned convergence code ", fit$conv, ".")
  sig <- rent_signal(fit, dat)
  res <- data.frame(year = target, sub = rep(seq_len(dat$freq), dat$N), frequency = dat$freq,
                    region = rep(dat$regions, each = dat$freq),
                    rent_used = as.vector(rent[k, , drop = FALSE]),
                    bracketed = as.vector(bracketed),
                    log_rent = as.vector(sig$level[k, , drop = FALSE]),
                    sd = as.vector(sig$sd[k, , drop = FALSE]))
  if (any(!is.finite(res$log_rent)) || any(!is.finite(res$sd))) {
    stop("The smoother returned a non-finite target-year estimate or standard error.")
  }
  res$index <- 100 * exp(res$log_rent)
  res$lower <- 100 * exp(res$log_rent - qnorm(.975) * res$sd)
  res$upper <- 100 * exp(res$log_rent + qnorm(.975) * res$sd)
  if (any(!is.finite(as.matrix(res[c("index", "lower", "upper")])))) {
    stop("The rent index or its interval is outside the numeric range.")
  }
  res$convergence <- fit$conv
  res
}
