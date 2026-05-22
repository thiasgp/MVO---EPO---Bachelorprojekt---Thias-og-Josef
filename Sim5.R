###############################
# SIM5_EPO_DAILY_RISK_MODEL.R #
###############################

rm(list = ls())
options(width = 150)


# 1. Parametre
n_assets        <- as.integer(Sys.getenv("N_ASSETS", "14"))
trading_days    <- as.integer(Sys.getenv("TRADING_DAYS", "252"))
T_total         <- trading_days * 10
warmup_days     <- trading_days * 5
oos_days        <- T_total - warmup_days
rebalance_every <- as.integer(round(trading_days / 12))
decision_horizon_days <- trading_days / 12
mom_lookback    <- trading_days
report_freq     <- 12

vol_com         <- 60
corr_com        <- 150
corr_overlap    <- 3
gerber_threshold <- 0.5

MC_M            <- as.integer(Sys.getenv("MC_M", "10"))
mc_base_seed    <- as.integer(Sys.getenv("MC_BASE_SEED", "10000"))
progress_every  <- as.integer(Sys.getenv("PROGRESS_EVERY", "100"))

signal_scale    <- 0.10
gamma_target_ann_vol <- as.numeric(Sys.getenv("GAMMA_TARGET_ANN_VOL", "0.40"))
paper_gamma <- function(n_assets) {
  signal_scale * sqrt(report_freq) * n_assets / gamma_target_ann_vol
}
gamma           <- paper_gamma(n_assets)

w_grid <- sort(unique(c(seq(0, 1, by = 0.05), 0.99)))
table_w_grid <- c(0, 0.10, 0.25, 0.50, 0.75, 0.90, 0.99, 1.00)
signal_type <- "epo_0.1_sharpe"
layers <- c("L1", "L2", "L3", "L4")

project_dir <- Sys.getenv("BACHELOR_PROJECT_DIR", unset = getwd())
output_dir <- file.path(project_dir, "output", "Simuleringer", "EPO_Daily_Risk_Model_Output")
dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)

cat("=== Sim5: EPO daily risk model uden 10% vol-target ===\n")
cat(sprintf("n_assets=%d | trading_days=%d | T_total=%d | warmup=%d | OOS=%d | MC_M=%d\n",
            n_assets, trading_days, T_total, warmup_days, oos_days, MC_M))
cat(sprintf("Rebalance hver %d handelsdage | Momentum=%d dage\n",
            rebalance_every, mom_lookback))
cat(sprintf("Beslutningshorisont: %.2f handelsdage (daglig risk model skaleres til maanedlig horisont)\n",
            decision_horizon_days))
cat(sprintf("Risk model: EWMA vol COM=%d (mean-subtracted, seed-led) | 3-day overlap corr COM=%d (mean-subtracted, seed-led)\n",
            vol_com, corr_com))
cat(sprintf("Lag: %s | Signal=%s | gamma=0.1*sqrt(12)*N/%.2f=%.2f\n",
            paste(layers, collapse = ", "), signal_type,
            gamma_target_ann_vol, gamma))
cat(sprintf("Mellem rebalanceringer bruges buy-and-hold drift i vaegtene\n"))
cat("EPO_OOS: vaelger w ud fra maanedlig/periodevis Sharpe og udvider historikken ved hver rebalance\n\n")


# 2. Funktioner
draw_random_corr <- function(N, lower = -0.1, upper = 0.5,
                             max_attempts = 10000) {
  for (i in seq_len(max_attempts)) {
    rho_vals <- runif(N * (N - 1) / 2, lower, upper)
    R <- diag(N)
    R[lower.tri(R)] <- rho_vals
    R[upper.tri(R)] <- t(R)[upper.tri(R)]
    if (min(eigen(R, symmetric = TRUE, only.values = TRUE)$values) > 1e-8) {
      return(R)
    }
  }
  stop("Kunne ikke traekke PSD korrelationsmatrix.")
}

simulate_layer_returns <- function(n_assets, T_total, layer,
                                   param_seed, noise_seed) {
  layer <- match.arg(layer, layers)
  set.seed(param_seed)
  
  if (layer == "L1") {
    mu_annual <- rep(0.08, n_assets)
    sd_annual <- rep(0.20, n_assets)
    Corr_true <- diag(n_assets)
  } else if (layer == "L2") {
    mu_annual <- rep(0.08, n_assets)
    sd_annual <- runif(n_assets, 0.15, 0.25)
    Corr_true <- diag(n_assets)
  } else if (layer == "L3") {
    mu_annual <- rep(0.08, n_assets)
    sd_annual <- runif(n_assets, 0.15, 0.25)
    Corr_true <- draw_random_corr(n_assets)
  } else if (layer == "L4") {
    mu_annual <- runif(n_assets, -0.08, 0.24)
    sd_annual <- runif(n_assets, 0.15, 0.25)
    Corr_true <- draw_random_corr(n_assets)
  }
  
  mu_d <- mu_annual / trading_days
  sd_d <- sd_annual / sqrt(trading_days)
  Sigma_true <- Corr_true * tcrossprod(sd_d)
  
  set.seed(noise_seed)
  L <- chol(Sigma_true)
  Z <- matrix(rnorm(T_total * n_assets), nrow = T_total)
  R <- sweep(Z %*% L, 2, mu_d, "+")
  
  colnames(R) <- paste0("Asset_", seq_len(n_assets))
  list(returns = R)
}

ewma_weights <- function(n, center_of_mass) {
  lambda <- center_of_mass / (1 + center_of_mass)
  (1 - lambda) * lambda ^ rev(seq_len(n) - 1)
}

ewma_daily_vol <- function(R_window, center_of_mass = vol_com) {
  R_window <- as.matrix(R_window)
  n <- nrow(R_window)
  lambda <- center_of_mass / (1 + center_of_mass)
  w <- ewma_weights(nrow(R_window), center_of_mass)
  
  seed_mean <- colMeans(R_window)
  seed_mean[!is.finite(seed_mean)] <- 0
  seed_centered <- sweep(R_window, 2, seed_mean, "-")
  seed_var <- if (n > 1) colSums(seed_centered^2) / (n - 1) else rep(0, ncol(R_window))
  seed_var[!is.finite(seed_var)] <- 0
  
  mu <- colSums(sweep(R_window, 1, w, "*")) + lambda^n * seed_mean
  R_centered <- sweep(R_window, 2, mu, "-")
  ewma_var <- colSums(sweep(R_centered^2, 1, w, "*")) + lambda^n * seed_var
  sqrt(pmax(ewma_var, 1e-12))
}

overlap_returns <- function(R_window, overlap = 3) {
  R_window <- as.matrix(R_window)
  Tn <- nrow(R_window)
  N <- ncol(R_window)
  if (Tn < overlap) {
    return(matrix(NA_real_, nrow = 0, ncol = N,
                  dimnames = list(NULL, colnames(R_window))))
  }
  
  out <- matrix(0, nrow = Tn - overlap + 1, ncol = N)
  for (k in seq_len(overlap)) {
    rows <- k:(Tn - overlap + k)
    out <- out + R_window[rows, , drop = FALSE]
  }
  colnames(out) <- colnames(R_window)
  out
}

make_corr <- function(Sigma) {
  s <- sqrt(pmax(diag(Sigma), 1e-12))
  C <- Sigma / tcrossprod(s)
  C[!is.finite(C)] <- 0
  diag(C) <- 1
  (C + t(C)) / 2
}

ewma_overlap_corr <- function(R_window, overlap = corr_overlap,
                              center_of_mass = corr_com) {
  X <- overlap_returns(R_window, overlap)
  if (nrow(X) < 2) return(diag(ncol(R_window)))
  
  n <- nrow(X)
  lambda <- center_of_mass / (1 + center_of_mass)
  w <- ewma_weights(n, center_of_mass)
  
  seed_mean <- colMeans(X)
  seed_mean[!is.finite(seed_mean)] <- 0
  seed_centered <- sweep(X, 2, seed_mean, "-")
  seed_cov <- if (n > 1) {
    crossprod(seed_centered) / (n - 1)
  } else {
    matrix(0, nrow = ncol(X), ncol = ncol(X))
  }
  seed_cov[!is.finite(seed_cov)] <- 0
  
  mu <- colSums(sweep(X, 1, w, "*")) + lambda^n * seed_mean
  Xc <- sweep(X, 2, mu, "-")
  S <- crossprod(sweep(Xc, 1, sqrt(w), "*")) + lambda^n * seed_cov
  make_corr(S)
}

gerber_corr <- function(R_window, threshold = gerber_threshold) {
  R_window <- as.matrix(R_window)
  if (ncol(R_window) == 1L) return(matrix(1, 1, 1))
  R_window <- R_window[complete.cases(R_window), , drop = FALSE]
  if (nrow(R_window) < 2) return(diag(ncol(R_window)))

  sigma_i <- apply(R_window, 2, sd, na.rm = TRUE)
  sigma_i[!is.finite(sigma_i) | sigma_i < 1e-12] <- 1e-12
  H <- matrix(rep(threshold * sigma_i, each = nrow(R_window)),
              nrow = nrow(R_window), ncol = ncol(R_window))

  zones <- matrix(0, nrow = nrow(R_window), ncol = ncol(R_window))
  zones[R_window >= H] <- 1
  zones[R_window <= -H] <- -1

  U <- zones == 1
  D <- zones == -1
  N0 <- zones == 0

  n_UU <- crossprod(U)
  n_DD <- crossprod(D)
  n_UD <- crossprod(U, D)
  n_DU <- crossprod(D, U)
  n_NN <- crossprod(N0)

  denom <- nrow(R_window) - n_NN
  numer <- n_UU + n_DD - n_UD - n_DU

  G <- matrix(0, nrow = ncol(R_window), ncol = ncol(R_window))
  ok <- denom > 0
  G[ok] <- numer[ok] / denom[ok]
  G <- (G + t(G)) / 2
  diag(G) <- 1
  G
}

make_cov <- function(sd_vec, Corr) {
  out <- Corr * tcrossprod(sd_vec)
  (out + t(out)) / 2
}

make_psd <- function(M, eps = 1e-8) {
  M <- (M + t(M)) / 2
  ev <- eigen(M, symmetric = TRUE)
  vals <- pmax(ev$values, eps)
  out <- ev$vectors %*% diag(vals, nrow = length(vals)) %*% t(ev$vectors)
  (out + t(out)) / 2
}

safe_solve <- function(A, b, ridge = 1e-7) {
  A <- (A + t(A)) / 2
  ridge_size <- ridge * mean(pmax(diag(A), 1e-12))
  A2 <- A + diag(ridge_size, nrow(A))
  chol_ok <- tryCatch({
    chol(A2)
    TRUE
  }, error = function(e) FALSE)
  if (chol_ok) {
    out <- tryCatch(solve(A2, b), error = function(e) NULL)
    if (!is.null(out) && all(is.finite(out))) return(as.numeric(out))
  }
  
  A_psd <- make_psd(A)
  ridge_size <- ridge * mean(pmax(diag(A_psd), 1e-12))
  A2 <- A_psd + diag(ridge_size, nrow(A_psd))
  as.numeric(tryCatch(solve(A2, b), error = function(e) qr.solve(A2, b)))
}

shrink_corr <- function(Corr, w) {
  out <- (1 - w) * Corr
  diag(out) <- 1
  (out + t(out)) / 2
}

epo_simple_weights <- function(sd_period, Corr, alpha, w) {
  Corr_w <- shrink_corr(Corr, w)
  Sigma_w <- make_cov(sd_period, Corr_w)
  (1 / gamma) * safe_solve(Sigma_w, alpha)
}

epo_anchored_weights <- function(sd_period, Corr, alpha, w) {
  n <- length(sd_period)
  anchor <- rep(1 / n, n)

  Corr_w <- shrink_corr(Corr, w)
  Sigma_w <- make_cov(sd_period, Corr_w)
  Sigma_base <- make_cov(sd_period, Corr)
  V <- diag(sd_period^2, nrow = n)

  solved <- safe_solve(Sigma_w, alpha)
  anchor_vol <- sqrt(as.numeric(t(anchor) %*% Sigma_base %*% anchor))
  solved_vol <- sqrt(as.numeric(t(solved) %*% Sigma_base %*% solved))
  scale <- if (is.finite(solved_vol) && solved_vol > 1e-12) {
    anchor_vol / solved_vol
  } else {
    1
  }

  inner <- as.numeric((1 - w) * scale * alpha + w * (V %*% anchor))
  safe_solve(Sigma_w, inner)
}

past_return <- function(R_mom) {
  apply(1 + R_mom, 2, prod) - 1
}

make_alpha <- function(past_ret, sd_period) {
  sign_mom <- ifelse(past_ret >= 0, 1, -1)
  signal_scale * sd_period * sign_mom
}

estimate_risk_signal <- function(R, t_now, corr_method = c("sample", "gerber")) {
  corr_method <- match.arg(corr_method)
  R_hist <- R[1:t_now, , drop = FALSE]
  R_mom <- R[(t_now - mom_lookback + 1):t_now, , drop = FALSE]
  
  sd_daily <- ewma_daily_vol(R_hist, vol_com)
  sd_period <- sd_daily * sqrt(decision_horizon_days)
  Corr <- if (corr_method == "gerber") {
    gerber_corr(overlap_returns(R_hist, corr_overlap), gerber_threshold)
  } else {
    ewma_overlap_corr(R_hist, corr_overlap, corr_com)
  }
  past_ret <- past_return(R_mom)
  alpha <- make_alpha(past_ret, sd_period)
  sign_mom <- ifelse(past_ret >= 0, 1, -1)
  
  list(sd_period = sd_period, Corr = Corr, alpha = alpha, sign_mom = sign_mom)
}

ann_return <- function(x) {
  x <- x[is.finite(x)]
  if (length(x) == 0) return(NA_real_)
  (1 + mean(x))^report_freq - 1
}

compound_return <- function(x) {
  x <- x[is.finite(x)]
  if (length(x) == 0) return(NA_real_)
  prod(1 + x) - 1
}

ann_vol <- function(x) {
  x <- x[is.finite(x)]
  if (length(x) < 2 || sd(x) < 1e-12) return(NA_real_)
  sd(x) * sqrt(report_freq)
}

ann_sharpe <- function(x) {
  x <- x[is.finite(x)]
  if (length(x) < 2 || sd(x) < 1e-12) return(NA_real_)
  mean(x) / sd(x) * sqrt(report_freq)
}

ann_ir <- function(x, benchmark) {
  ok <- is.finite(x) & is.finite(benchmark)
  if (sum(ok) < 2) return(NA_real_)
  active <- x[ok] - benchmark[ok]
  if (sd(active) < 1e-12) return(NA_real_)
  sqrt(report_freq) * mean(active) / sd(active)
}

monthly_sharpe <- function(x) {
  x <- x[is.finite(x)]
  if (length(x) < 2 || sd(x) < 1e-12) return(NA_real_)
  mean(x) / sd(x)
}

compound_oos_period_returns <- function(ret_mat, decision_times,
                                        warmup_days, T_total) {
  out <- matrix(NA_real_, nrow = length(decision_times), ncol = ncol(ret_mat),
                dimnames = list(NULL, colnames(ret_mat)))
  
  for (j in seq_along(decision_times)) {
    end_day <- if (j < length(decision_times)) decision_times[j + 1] else T_total
    rows <- (decision_times[j] + 1):end_day - warmup_days
    rows <- rows[rows >= 1 & rows <= nrow(ret_mat)]
    if (length(rows) == 0) next
    
    out[j, ] <- apply(ret_mat[rows, , drop = FALSE], 2, compound_return)
  }
  
  out
}

drift_portfolio_returns <- function(R_slice, w_start) {
  n <- nrow(R_slice)
  out <- rep(NA_real_, n)
  w_now <- as.numeric(w_start)
  
  if (n == 0 || any(!is.finite(w_now))) return(out)
  
  for (i in seq_len(n)) {
    r_i <- as.numeric(R_slice[i, ])
    if (any(!is.finite(r_i))) break
    
    port_ret <- sum(w_now * r_i)
    out[i] <- port_ret
    
    denom <- 1 + port_ret
    if (!is.finite(denom) || abs(denom) < 1e-12) break
    
    w_now <- as.numeric(w_now * (1 + r_i) / denom)
    if (any(!is.finite(w_now))) break
  }
  
  out
}

drift_end_weights <- function(R_slice, w_start) {
  w_now <- as.numeric(w_start)
  if (nrow(R_slice) == 0 || any(!is.finite(w_now))) return(rep(NA_real_, length(w_now)))

  for (i in seq_len(nrow(R_slice))) {
    r_i <- as.numeric(R_slice[i, ])
    if (any(!is.finite(r_i))) return(rep(NA_real_, length(w_now)))

    port_ret <- sum(w_now * r_i)
    denom <- 1 + port_ret
    if (!is.finite(denom) || abs(denom) < 1e-12) {
      return(rep(NA_real_, length(w_now)))
    }

    w_now <- as.numeric(w_now * (1 + r_i) / denom)
    if (any(!is.finite(w_now))) return(rep(NA_real_, length(w_now)))
  }

  w_now
}

compute_avg_turnover <- function(weights_rebal, daily_returns, decision_times,
                                 method_ids, T_total) {
  out <- setNames(rep(NA_real_, length(method_ids)), method_ids)

  for (id in method_ids) {
    prev_drifted <- NULL
    turnover <- numeric(0)

    for (j in seq_along(decision_times)) {
      w_target <- as.numeric(weights_rebal[j, id, ])
      if (any(!is.finite(w_target))) {
        prev_drifted <- NULL
        next
      }

      if (!is.null(prev_drifted) && all(is.finite(prev_drifted))) {
        turnover <- c(turnover, 0.5 * sum(abs(w_target - prev_drifted)))
      }

      end_day <- if (j < length(decision_times)) decision_times[j + 1] else T_total
      days <- (decision_times[j] + 1):end_day
      prev_drifted <- drift_end_weights(daily_returns[days, , drop = FALSE],
                                        w_target)
    }

    if (length(turnover) > 0) out[id] <- mean(turnover, na.rm = TRUE)
  }

  out
}

compute_avg_gross_leverage <- function(weights_rebal, method_ids) {
  out <- setNames(rep(NA_real_, length(method_ids)), method_ids)

  for (id in method_ids) {
    W <- weights_rebal[, id, , drop = FALSE]
    W <- matrix(W, nrow = dim(weights_rebal)[1], ncol = dim(weights_rebal)[3])
    gross <- apply(W, 1, function(w) {
      if (any(!is.finite(w))) NA_real_ else sum(abs(w))
    })
    out[id] <- mean(gross, na.rm = TRUE)
  }

  out
}

fmt_num <- function(x, digits = 3) {
  if (!is.finite(x)) return("NA")
  if (abs(x) >= 1000 || (abs(x) > 0 && abs(x) < 0.001)) {
    return(sprintf("%.2e", x))
  }
  sprintf(paste0("%.", digits, "f"), x)
}

# =============================================================================
# 3. EN MC-REPLIKATION
# =============================================================================

method_ids <- c(
  "longonly__LongOnly_1overN",
  "longonly__LongOnly_1overVol",
  "benchmark__TSMOM_1overN",
  "benchmark__TSMOM_equal_vol",
  "optimized__MVO",
  "optimized__MVO_Gerber",
  paste(signal_type, paste0("EPO_w", sprintf("%.2f", w_grid)), sep = "__"),
  paste(signal_type, "EPO_OOS", sep = "__"),
  paste(signal_type, "EPO_Simple_G", sep = "__"),
  paste(signal_type, "EPO_OOS_Anchored", sep = "__"),
  paste(signal_type, "EPO_OOS_Anchored_G", sep = "__")
)

run_one_mc <- function(mc, layer) {
  sim <- simulate_layer_returns(
    n_assets = n_assets,
    T_total = T_total,
    layer = layer,
    param_seed = mc,
    noise_seed = mc_base_seed + mc
  )
  R <- sim$returns
  
  ret_mat <- matrix(NA_real_, nrow = oos_days, ncol = length(method_ids),
                    dimnames = list(NULL, method_ids))
  epo_cols <- paste(signal_type, paste0("EPO_w", sprintf("%.2f", w_grid)),
                    sep = "__")
  epo_g_cols <- paste(signal_type, paste0("EPO_G_w", sprintf("%.2f", w_grid)),
                      sep = "__")
  anch_cols <- paste(signal_type, paste0("Anchored_EPO_w", sprintf("%.2f", w_grid)),
                     sep = "__")
  anch_g_cols <- paste(signal_type, paste0("Anchored_EPO_G_w", sprintf("%.2f", w_grid)),
                       sep = "__")
  epo_history <- matrix(NA_real_, nrow = T_total, ncol = length(epo_cols),
                        dimnames = list(NULL, epo_cols))
  epo_g_history <- matrix(NA_real_, nrow = T_total, ncol = length(epo_g_cols),
                          dimnames = list(NULL, epo_g_cols))
  anch_history <- matrix(NA_real_, nrow = T_total, ncol = length(anch_cols),
                         dimnames = list(NULL, anch_cols))
  anch_g_history <- matrix(NA_real_, nrow = T_total, ncol = length(anch_g_cols),
                           dimnames = list(NULL, anch_g_cols))
  
  oos_decision_times <- seq(warmup_days, T_total - 1, by = rebalance_every)
  pre_decision_times <- seq(warmup_days - rebalance_every,
                            mom_lookback,
                            by = -rebalance_every)
  all_decision_times <- sort(unique(c(pre_decision_times, oos_decision_times)))
  epo_weight_history <- array(NA_real_,
                              dim = c(length(all_decision_times),
                                      length(epo_cols), n_assets),
                              dimnames = list(NULL, epo_cols, colnames(R)))
  epo_g_weight_history <- array(NA_real_,
                                dim = c(length(all_decision_times),
                                        length(epo_g_cols), n_assets),
                                dimnames = list(NULL, epo_g_cols, colnames(R)))
  anch_weight_history <- array(NA_real_,
                               dim = c(length(all_decision_times),
                                       length(anch_cols), n_assets),
                               dimnames = list(NULL, anch_cols, colnames(R)))
  anch_g_weight_history <- array(NA_real_,
                                 dim = c(length(all_decision_times),
                                         length(anch_g_cols), n_assets),
                                 dimnames = list(NULL, anch_g_cols, colnames(R)))
  weights_rebal <- array(NA_real_,
                         dim = c(length(oos_decision_times),
                                 length(method_ids), n_assets),
                         dimnames = list(NULL, method_ids, colnames(R)))
  epo_oos_w <- rep(NA_real_, length(oos_decision_times))
  epo_period_history <- matrix(NA_real_, nrow = length(all_decision_times),
                               ncol = length(epo_cols),
                               dimnames = list(NULL, epo_cols))
  epo_g_period_history <- matrix(NA_real_, nrow = length(all_decision_times),
                                 ncol = length(epo_g_cols),
                                 dimnames = list(NULL, epo_g_cols))
  anch_period_history <- matrix(NA_real_, nrow = length(all_decision_times),
                                ncol = length(anch_cols),
                                dimnames = list(NULL, anch_cols))
  anch_g_period_history <- matrix(NA_real_, nrow = length(all_decision_times),
                                  ncol = length(anch_g_cols),
                                  dimnames = list(NULL, anch_g_cols))
  risk_signal_cache <- new.env(parent = emptyenv())
  get_est <- function(t_now, corr_method = "sample") {
    cache_key <- paste(corr_method, t_now, sep = "__")
    if (!exists(cache_key, envir = risk_signal_cache, inherits = FALSE)) {
      assign(cache_key, estimate_risk_signal(R, t_now, corr_method),
             envir = risk_signal_cache)
    }
    get(cache_key, envir = risk_signal_cache, inherits = FALSE)
  }
  
  # Historiske fixed-w EPO-afkast. Bruges baade til faste w og EPO_OOS-valg.
  for (j in seq_along(all_decision_times)) {
    t_now <- all_decision_times[j]
    end_day <- if (j < length(all_decision_times)) {
      all_decision_times[j + 1]
    } else {
      T_total
    }
    if (t_now >= T_total) next
    
    est <- get_est(t_now, "sample")
    est_g <- get_est(t_now, "gerber")
    
    for (w in w_grid) {
      id <- paste(signal_type, paste0("EPO_w", sprintf("%.2f", w)), sep = "__")
      id_g <- paste(signal_type, paste0("EPO_G_w", sprintf("%.2f", w)), sep = "__")
      id_a <- paste(signal_type, paste0("Anchored_EPO_w", sprintf("%.2f", w)), sep = "__")
      id_ag <- paste(signal_type, paste0("Anchored_EPO_G_w", sprintf("%.2f", w)), sep = "__")
      days <- (t_now + 1):end_day

      weights <- epo_simple_weights(est$sd_period, est$Corr, est$alpha, w)
      weights_g <- epo_simple_weights(est_g$sd_period, est_g$Corr, est_g$alpha, w)
      weights_a <- epo_anchored_weights(est$sd_period, est$Corr, est$alpha, w)
      weights_ag <- epo_anchored_weights(est_g$sd_period, est_g$Corr, est_g$alpha, w)

      period_returns <- drift_portfolio_returns(
        R[days, , drop = FALSE],
        weights
      )
      period_returns_g <- drift_portfolio_returns(
        R[days, , drop = FALSE],
        weights_g
      )
      period_returns_a <- drift_portfolio_returns(
        R[days, , drop = FALSE],
        weights_a
      )
      period_returns_ag <- drift_portfolio_returns(
        R[days, , drop = FALSE],
        weights_ag
      )

      epo_history[days, id] <- period_returns
      epo_g_history[days, id_g] <- period_returns_g
      anch_history[days, id_a] <- period_returns_a
      anch_g_history[days, id_ag] <- period_returns_ag
      epo_period_history[j, id] <- compound_return(period_returns)
      epo_g_period_history[j, id_g] <- compound_return(period_returns_g)
      anch_period_history[j, id_a] <- compound_return(period_returns_a)
      anch_g_period_history[j, id_ag] <- compound_return(period_returns_ag)
      epo_weight_history[j, id, ] <- weights
      epo_g_weight_history[j, id_g, ] <- weights_g
      anch_weight_history[j, id_a, ] <- weights_a
      anch_g_weight_history[j, id_ag, ] <- weights_ag
    }
  }
  
  for (j in seq_along(oos_decision_times)) {
    t_now <- oos_decision_times[j]
    end_day <- if (j < length(oos_decision_times)) {
      oos_decision_times[j + 1]
    } else {
      T_total
    }
    days <- (t_now + 1):end_day
    oos_idx <- days - warmup_days
    
    est <- get_est(t_now, "sample")
    
    weights_long_1overN <- rep(1 / n_assets, n_assets)
    weights_long_invvol_raw <- 1 / est$sd_period
    weights_long_invvol <- weights_long_invvol_raw / sum(weights_long_invvol_raw)
    weights_tsmom_1overN <- est$sign_mom / n_assets
    # Appendix A Eq. A2 omskrevet til maanedlig sigma:
    # (1/N) * 40% / sigma_ann = 40% / (N * sqrt(12) * sigma_m).
    # Med paper_gamma() er dette identisk med EPO(w=1).
    weights_tsmom_eqvol <- (signal_scale / gamma) *
      est$sign_mom / pmax(est$sd_period, 1e-12)
    
    R_days <- R[days, , drop = FALSE]
    
    ret_mat[oos_idx, "longonly__LongOnly_1overN"] <-
      drift_portfolio_returns(R_days, weights_long_1overN)
    ret_mat[oos_idx, "longonly__LongOnly_1overVol"] <-
      drift_portfolio_returns(R_days, weights_long_invvol)
    ret_mat[oos_idx, "benchmark__TSMOM_1overN"] <-
      drift_portfolio_returns(R_days, weights_tsmom_1overN)
    ret_mat[oos_idx, "benchmark__TSMOM_equal_vol"] <-
      drift_portfolio_returns(R_days, weights_tsmom_eqvol)

    weights_rebal[j, "longonly__LongOnly_1overN", ] <- weights_long_1overN
    weights_rebal[j, "longonly__LongOnly_1overVol", ] <- weights_long_invvol
    weights_rebal[j, "benchmark__TSMOM_1overN", ] <- weights_tsmom_1overN
    weights_rebal[j, "benchmark__TSMOM_equal_vol", ] <- weights_tsmom_eqvol
    
    jj_full <- match(t_now, all_decision_times)
    mvo_id <- paste(signal_type, "EPO_w0.00", sep = "__")
    mvo_g_id <- paste(signal_type, "EPO_G_w0.00", sep = "__")

    ret_mat[oos_idx, "optimized__MVO"] <- epo_history[days, mvo_id]
    ret_mat[oos_idx, "optimized__MVO_Gerber"] <- epo_g_history[days, mvo_g_id]
    weights_rebal[j, "optimized__MVO", ] <- epo_weight_history[jj_full, mvo_id, ]
    weights_rebal[j, "optimized__MVO_Gerber", ] <-
      epo_g_weight_history[jj_full, mvo_g_id, ]

    for (id in epo_cols) {
      ret_mat[oos_idx, id] <- epo_history[days, id]
      weights_rebal[j, id, ] <- epo_weight_history[jj_full, id, ]
    }
    
    hist_period_rows <- which(all_decision_times < t_now)
    srs <- apply(epo_period_history[hist_period_rows, epo_cols, drop = FALSE],
                 2, monthly_sharpe)
    if (all(!is.finite(srs))) {
      stop("EPO_OOS kan ikke vaelge w: ingen finite maanedlig Sharpe i historikken.")
    }
    idx_epo_oos <- which.max(replace(srs, !is.finite(srs), -Inf))
    epo_oos_w[j] <- w_grid[idx_epo_oos]
    
    ret_mat[oos_idx, paste(signal_type, "EPO_OOS", sep = "__")] <-
      epo_history[days, epo_cols[idx_epo_oos]]
    weights_rebal[j, paste(signal_type, "EPO_OOS", sep = "__"), ] <-
      epo_weight_history[jj_full, epo_cols[idx_epo_oos], ]

    srs_g <- apply(epo_g_period_history[hist_period_rows, epo_g_cols, drop = FALSE],
                   2, monthly_sharpe)
    idx_epo_g <- which.max(replace(srs_g, !is.finite(srs_g), -Inf))
    ret_mat[oos_idx, paste(signal_type, "EPO_Simple_G", sep = "__")] <-
      epo_g_history[days, epo_g_cols[idx_epo_g]]
    weights_rebal[j, paste(signal_type, "EPO_Simple_G", sep = "__"), ] <-
      epo_g_weight_history[jj_full, epo_g_cols[idx_epo_g], ]

    srs_a <- apply(anch_period_history[hist_period_rows, anch_cols, drop = FALSE],
                   2, monthly_sharpe)
    idx_anch <- which.max(replace(srs_a, !is.finite(srs_a), -Inf))
    ret_mat[oos_idx, paste(signal_type, "EPO_OOS_Anchored", sep = "__")] <-
      anch_history[days, anch_cols[idx_anch]]
    weights_rebal[j, paste(signal_type, "EPO_OOS_Anchored", sep = "__"), ] <-
      anch_weight_history[jj_full, anch_cols[idx_anch], ]

    srs_ag <- apply(anch_g_period_history[hist_period_rows, anch_g_cols, drop = FALSE],
                    2, monthly_sharpe)
    idx_anch_g <- which.max(replace(srs_ag, !is.finite(srs_ag), -Inf))
    ret_mat[oos_idx, paste(signal_type, "EPO_OOS_Anchored_G", sep = "__")] <-
      anch_g_history[days, anch_g_cols[idx_anch_g]]
    weights_rebal[j, paste(signal_type, "EPO_OOS_Anchored_G", sep = "__"), ] <-
      anch_g_weight_history[jj_full, anch_g_cols[idx_anch_g], ]
  }
  
  monthly_ret_mat <- compound_oos_period_returns(
    ret_mat = ret_mat,
    decision_times = oos_decision_times,
    warmup_days = warmup_days,
    T_total = T_total
  )
  benchmark <- monthly_ret_mat[, "benchmark__TSMOM_1overN"]
  avg_turnover <- compute_avg_turnover(
    weights_rebal = weights_rebal,
    daily_returns = R,
    decision_times = oos_decision_times,
    method_ids = method_ids,
    T_total = T_total
  )
  avg_gross_leverage <- compute_avg_gross_leverage(weights_rebal, method_ids)
  
  out <- do.call(rbind, lapply(colnames(monthly_ret_mat), function(id) {
    parts <- strsplit(id, "__", fixed = TRUE)[[1]]
    data.frame(
      Layer = layer,
      MC = mc,
      signal_type = parts[1],
      method = parts[2],
      ann_return = ann_return(monthly_ret_mat[, id]),
      ann_vol = ann_vol(monthly_ret_mat[, id]),
      sharpe_ann = ann_sharpe(monthly_ret_mat[, id]),
      avg_turnover = avg_turnover[id],
      ann_turnover = report_freq * avg_turnover[id],
      avg_gross_leverage = avg_gross_leverage[id],
      ir_vs_tsmom_1overN =
        if (id == "benchmark__TSMOM_1overN") 0 else ann_ir(monthly_ret_mat[, id], benchmark),
      stringsAsFactors = FALSE
    )
  }))
  
  list(metrics = out, epo_oos_w = epo_oos_w)
}


# 4. Monte Carlo
metrics_list <- vector("list", length(layers) * MC_M)
epo_oos_w_list <- vector("list", length(layers) * MC_M)
run_id <- 0L
t0 <- Sys.time()
for (lay in layers) {
  cat(sprintf("Koerer lag %s...\n", lay))
  
  for (mc in seq_len(MC_M)) {
    run_id <- run_id + 1L
    mc_result <- tryCatch(
      run_one_mc(mc, lay),
      error = function(e) {
        cat(sprintf("FEJL i %s MC=%d: %s\n", lay, mc, e$message))
        NULL
      }
    )
    if (!is.null(mc_result)) {
      metrics_list[[run_id]] <- mc_result$metrics
      epo_oos_w_list[[run_id]] <- data.frame(
        Layer = lay,
        MC = mc,
        OOS_month = seq_along(mc_result$epo_oos_w),
        w_chosen = mc_result$epo_oos_w,
        stringsAsFactors = FALSE
      )
    }
    
    if (mc %% progress_every == 0 || mc == MC_M) {
      layer_runs <- metrics_list[(run_id - mc + 1L):run_id]
      ok <- sum(!vapply(layer_runs, is.null, logical(1)))
      cat(sprintf("  %s faerdig: %d/%d (OK=%d)\n", lay, mc, MC_M, ok))
    }
  }
}
cat(sprintf("\nMC tid: %s\n", format(Sys.time() - t0)))

metrics_raw <- do.call(rbind, metrics_list[!vapply(metrics_list, is.null, logical(1))])
epo_oos_w_raw <- do.call(rbind, epo_oos_w_list[!vapply(epo_oos_w_list, is.null, logical(1))])


# 5. Output
finite_x <- function(x) {
  x <- x[is.finite(x)]
  x
}

mean_metric <- function(x) {
  x <- finite_x(x)
  if (length(x) == 0) NA_real_ else mean(x)
}

trimmed_mean_metric <- function(x, trim_tail = 0.025) {
  x <- finite_x(x)
  if (length(x) >= 3 && trim_tail > 0) {
    lo <- as.numeric(quantile(x, trim_tail, na.rm = TRUE, names = FALSE))
    hi <- as.numeric(quantile(x, 1 - trim_tail, na.rm = TRUE, names = FALSE))
    x <- x[x >= lo & x <= hi]
  }
  if (length(x) == 0) NA_real_ else mean(x)
}

tail_mean_metric <- function(x, prob = 0.05, side = c("lower", "upper")) {
  side <- match.arg(side)
  x <- finite_x(x)
  if (length(x) == 0) return(NA_real_)
  q <- if (side == "lower") {
    as.numeric(quantile(x, prob, na.rm = TRUE, names = FALSE))
  } else {
    as.numeric(quantile(x, 1 - prob, na.rm = TRUE, names = FALSE))
  }
  tail_x <- if (side == "lower") x[x <= q] else x[x >= q]
  if (length(tail_x) == 0) NA_real_ else mean(tail_x)
}

quantile_metric <- function(x, prob = 0.95) {
  x <- finite_x(x)
  if (length(x) == 0) NA_real_ else as.numeric(quantile(x, prob, names = FALSE))
}

summarise_mc <- function(df) {
  combos <- unique(df[, c("Layer", "signal_type", "method")])
  out <- lapply(seq_len(nrow(combos)), function(i) {
    sub <- df[
      df$Layer == combos$Layer[i] &
        df$signal_type == combos$signal_type[i] &
        df$method == combos$method[i],
    ]
    
    data.frame(
      Layer = combos$Layer[i],
      signal_type = combos$signal_type[i],
      method = combos$method[i],
      n_ok = nrow(sub),
      sharpe = mean_metric(sub$sharpe_ann),
      sharpe_es5 = tail_mean_metric(sub$sharpe_ann, 0.05, "lower"),
      ann_return_trim95 = trimmed_mean_metric(sub$ann_return, 0.025),
      ann_vol = mean_metric(sub$ann_vol),
      gross_lev_pct = 100 * mean_metric(sub$avg_gross_leverage),
      ann_turnover = mean_metric(sub$ann_turnover),
      turnover_p95 = quantile_metric(sub$ann_turnover, 0.95),
      ir_adj = mean_metric(sub$ir_vs_tsmom_1overN),
      stringsAsFactors = FALSE,
      row.names = NULL
    )
  })
  
  do.call(rbind, out)
}

metric_summary <- summarise_mc(metrics_raw)

write.csv(metrics_raw,
          file.path(output_dir, "sim5_epo_daily_metrics_raw.csv"),
          row.names = FALSE)
write.csv(metric_summary,
          file.path(output_dir, "sim5_epo_daily_metric_summary.csv"),
          row.names = FALSE)
write.csv(epo_oos_w_raw,
          file.path(output_dir, "sim5_epo_oos_w_chosen_raw.csv"),
          row.names = FALSE)

summarise_epo_oos_w <- function(df) {
  combos <- unique(df[, c("Layer", "OOS_month")])
  out <- lapply(seq_len(nrow(combos)), function(i) {
    x <- df$w_chosen[
      df$Layer == combos$Layer[i] &
        df$OOS_month == combos$OOS_month[i]
    ]
    x <- x[is.finite(x)]
    data.frame(
      Layer = combos$Layer[i],
      OOS_month = combos$OOS_month[i],
      mean_w = if (length(x) == 0) NA_real_ else mean(x),
      median_w = if (length(x) == 0) NA_real_ else median(x),
      p25_w = if (length(x) == 0) NA_real_ else as.numeric(quantile(x, 0.25)),
      p75_w = if (length(x) == 0) NA_real_ else as.numeric(quantile(x, 0.75)),
      p05_w = if (length(x) == 0) NA_real_ else as.numeric(quantile(x, 0.05)),
      p95_w = if (length(x) == 0) NA_real_ else as.numeric(quantile(x, 0.95)),
      n_ok = length(x),
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, out)
  out[order(out$Layer, out$OOS_month), ]
}

plot_epo_oos_w <- function(w_summary, lay, output_dir) {
  sub <- w_summary[w_summary$Layer == lay, ]
  if (nrow(sub) == 0) return(invisible(NULL))
  sub <- sub[order(sub$OOS_month), ]

  out_file <- file.path(output_dir, paste0("sim5_epo_oos_w_chosen_", lay, ".png"))
  png(out_file, width = 1200, height = 800, res = 150)
  on.exit(dev.off(), add = TRUE)

  plot(sub$OOS_month, sub$mean_w, type = "n", ylim = c(0, 1),
       xlab = "OOS-maaned",
       ylab = "Valgt shrinkage w",
       main = sprintf("%s: EPO_OOS valg af shrinkage over tid", lay))
  grid(col = "gray85")
  polygon(c(sub$OOS_month, rev(sub$OOS_month)),
          c(sub$p25_w, rev(sub$p75_w)),
          col = adjustcolor("steelblue", alpha.f = 0.20),
          border = NA)
  lines(sub$OOS_month, sub$mean_w, col = "steelblue", lwd = 2)
  lines(sub$OOS_month, sub$median_w, col = "firebrick", lwd = 2, lty = 2)
  points(sub$OOS_month, sub$mean_w, col = "steelblue", pch = 16, cex = 0.6)
  abline(h = table_w_grid, col = adjustcolor("gray60", alpha.f = 0.35), lty = 3)
  legend("bottomright",
         legend = c("Mean w", "Median w", "25-75% interval"),
         col = c("steelblue", "firebrick", adjustcolor("steelblue", alpha.f = 0.20)),
         lwd = c(2, 2, 8),
         lty = c(1, 2, 1),
         bty = "n")
  invisible(out_file)
}

epo_oos_w_summary <- summarise_epo_oos_w(epo_oos_w_raw)
write.csv(epo_oos_w_summary,
          file.path(output_dir, "sim5_epo_oos_w_chosen_summary.csv"),
          row.names = FALSE)
for (lay in layers) {
  plot_epo_oos_w(epo_oos_w_summary, lay, output_dir)
}

make_layer_output_table <- function(summary_df, lay) {
  table_methods <- c(
    "MVO",
    "MVO_Gerber",
    "EPO_OOS",
    "EPO_Simple_G",
    "LongOnly_1overN",
    "LongOnly_1overVol",
    "TSMOM_1overN",
    "TSMOM_equal_vol",
    paste0("EPO_w", sprintf("%.2f", table_w_grid)),
    "EPO_OOS_Anchored",
    "EPO_OOS_Anchored_G"
  )
  sub <- summary_df[
    summary_df$Layer == lay & summary_df$method %in% table_methods,
  ]
  sub$method <- factor(sub$method, levels = table_methods)
  sub <- sub[order(sub$method), ]
  sub$method <- as.character(sub$method)

  fmt_vec <- function(x, digits = 3) {
    vapply(x, fmt_num, character(1), digits = digits)
  }
  
  data.frame(
    Method = sub$method,
    Sharpe = fmt_vec(sub$sharpe),
    Sharpe_ES5 = fmt_vec(sub$sharpe_es5),
    AnnReturn_trim95 = fmt_vec(sub$ann_return_trim95),
    AnnVol = fmt_vec(sub$ann_vol),
    GrossLev_pct = fmt_vec(sub$gross_lev_pct, 1),
    AnnTurnover = fmt_vec(sub$ann_turnover),
    Turnover_P95 = fmt_vec(sub$turnover_p95),
    IR_adj = fmt_vec(sub$ir_adj),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
}

layer_table_list <- list()
for (lay in layers) {
  tab <- make_layer_output_table(metric_summary, lay)
  layer_table_list[[lay]] <- cbind(Layer = lay, tab)
  
  n_lay <- unique(metric_summary$n_ok[metric_summary$Layer == lay])
  n_lay <- if (length(n_lay) == 0) NA_integer_ else n_lay[1]
  
  cat(sprintf("\n========== %s | M=%s ==========\n", lay, n_lay))
  cat("AnnReturn_trim95 = trimmed mean: nederste og oevre 2.5% af MC-afkast fjernes.\n")
  cat("Sharpe_ES5 = Expected Shortfall: mean af de 5% paths med lavest Sharpe.\n")
  cat("Turnover_P95 = 95%-fraktilen for aarlig turnover paa tvaers af MC-simuleringer.\n")
  cat("AnnTurnover/Turnover_P95 = fraktion (1.00 = 100% aarlig turnover).\n")
  cat("GrossLev_pct = avg sum(abs(w))*100 over rebalances. 100% = ingen gross leverage.\n")
  cat(sprintf("AnnReturn, AnnVol, Sharpe og IR beregnes paa %d maanedligt compoundede OOS-afkast. IR sammenlignes mod TSMOM_1overN.\n\n",
              report_freq * 5))
  print(tab, row.names = FALSE)
}

layer_output_tables <- do.call(rbind, layer_table_list)
write.csv(layer_output_tables,
          file.path(output_dir, "sim5_epo_daily_layer_tables.csv"),
          row.names = FALSE)

cat("\nOutput gemt i: ", output_dir, "\n", sep = "")
