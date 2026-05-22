###############################################
# REALDATA_EPO_DAILY_COVARIANCE_DIAGNOSTICS.R #
###############################################

RUN_COV_DIAGNOSTICS_DEFAULT <- if (exists("RUN_COV_DIAGNOSTICS",
                                          inherits = TRUE)) {
  get("RUN_COV_DIAGNOSTICS", inherits = TRUE)
} else {
  TRUE
}

project_dir <- Sys.getenv("BACHELOR_PROJECT_DIR", unset = getwd())
real_data_script <- file.path(project_dir, "R", "RealData_EPO_Daily.R")

RUN_REAL_EPO <- FALSE
source(real_data_script)

output_dir_cov <- file.path(output_dir, "Covariance_Diagnostics")
dir.create(output_dir_cov, showWarnings = FALSE, recursive = TRUE)


# 1. Konstanter
INSAMPLE_MONTHS_COV <- 180L
OVERLAP_COV <- 3L
VOL_COM_COV <- com_vol
CORR_COM_COV <- com_corr
GERBER_C_COV <- gerber_threshold

# Rullende PCA-diagnose
ROLL_L <- 1000L       # estimeringsvindue paa overlap-obs, ca. 4 aar
ROLL_H <- 250L        # forward-vindue, ca. 1 aar
ROLL_STEP <- 63L      # skridt mellem rebalance-punkter, ca. 3 mdr
PCA_START_YEARS <- 10L

COM_LEVELS_PLOT <- c(60, 150, 400)
COM_COLS <- c("orange", "firebrick", "darkgreen")

prepare_covariance_data <- function(data = NULL) {
  prep <- prepare_daily_returns(
    data = data,
    path = input_file,
    sheet = input_sheet
  )
  daily_returns <- prep$returns_df
  R <- as.matrix(daily_returns[, setdiff(names(daily_returns), "Date")])
  storage.mode(R) <- "numeric"

  list(
    prep = prep,
    returns = R,
    dates = daily_returns$Date
  )
}

overlap_returns_cov <- function(X, overlap = OVERLAP_COV) {
  X <- as.matrix(X)
  Tn <- nrow(X)
  N <- ncol(X)

  if (overlap <= 1L) return(X)
  if (Tn < overlap) {
    return(matrix(NA_real_, nrow = 0, ncol = N,
                  dimnames = list(NULL, colnames(X))))
  }

  out <- matrix(0, nrow = Tn - overlap + 1L, ncol = N)
  for (k in seq_len(overlap)) {
    rows <- k:(Tn - overlap + k)
    out <- out + X[rows, , drop = FALSE]
  }
  colnames(out) <- colnames(X)
  out
}

build_covariance_context <- function(R, dates) {
  month_end_idx <- make_month_end_idx(dates)
  monthly_dates <- dates[month_end_idx]
  overlap_R <- overlap_returns_cov(R, OVERLAP_COV)
  overlap_dates <- if (nrow(overlap_R) > 0L) {
    dates[OVERLAP_COV:length(dates)]
  } else {
    as.Date(character(0))
  }

  elig_by_month <- lapply(month_end_idx, function(t0) {
    tryCatch(active_assets_at(R, t0), error = function(e) character(0))
  })

  list(
    R = R,
    dates = dates,
    month_end_idx = month_end_idx,
    monthly_dates = monthly_dates,
    overlap_returns = overlap_R,
    overlap_dates = overlap_dates,
    elig_by_month = elig_by_month
  )
}

sample_pearson_corr_cov <- function(X) {
  X <- as.matrix(X)
  if (ncol(X) == 1L) return(matrix(1, 1, 1))

  C <- suppressWarnings(cor(X, use = "pairwise.complete.obs"))
  C[!is.finite(C)] <- 0
  diag(C) <- 1
  C <- (C + t(C)) / 2
  colnames(C) <- colnames(X)
  rownames(C) <- colnames(X)
  C
}

sample_gerber_corr_cov <- function(X, threshold = GERBER_C_COV) {
  X <- as.matrix(X)
  Tn <- nrow(X)
  N <- ncol(X)
  if (N == 1L) return(matrix(1, 1, 1))
  if (Tn < 2L) return(diag(N))

  sigma_i <- apply(X, 2, sd, na.rm = TRUE)
  sigma_i[!is.finite(sigma_i) | sigma_i < 1e-12] <- 1e-12
  H <- matrix(rep(threshold * sigma_i, each = Tn), Tn, N)

  Xc <- X
  Xc[!is.finite(Xc)] <- 0
  zones <- matrix(0L, Tn, N)
  zones[Xc >= H] <- 1L
  zones[Xc <= -H] <- -1L

  U <- zones == 1L
  D <- zones == -1L
  N0 <- zones == 0L
  denom <- Tn - crossprod(N0)
  numer <- crossprod(U) + crossprod(D) - crossprod(U, D) - crossprod(D, U)

  G <- matrix(0, N, N)
  ok <- denom > 0
  G[ok] <- numer[ok] / denom[ok]
  G <- (G + t(G)) / 2
  diag(G) <- 1
  colnames(G) <- colnames(X)
  rownames(G) <- colnames(X)
  G
}

ewma_pearson_corr_cov <- function(X, com = CORR_COM_COV) {
  X <- as.matrix(X)
  Tn <- nrow(X)
  if (ncol(X) == 1L) return(matrix(1, 1, 1))
  if (Tn < 10L) return(NULL)

  lambda <- com / (com + 1)
  weights <- (1 - lambda) * lambda^((Tn - 1):0)
  R <- X
  R[!is.finite(R)] <- 0
  ewma_mean <- as.numeric(t(R) %*% weights)
  Rc <- sweep(R, 2, ewma_mean, "-")
  cov_t <- t(sweep(Rc, 1, weights, "*")) %*% Rc
  d <- sqrt(pmax(diag(cov_t), 1e-12))
  C <- cov_t / outer(d, d)
  C <- (C + t(C)) / 2
  diag(C) <- 1
  colnames(C) <- colnames(X)
  rownames(C) <- colnames(X)
  C
}

ewma_vol_daily_cov <- function(X, com = VOL_COM_COV) {
  X <- as.matrix(X)
  Tn <- nrow(X)
  lambda <- com / (com + 1)
  weights <- (1 - lambda) * lambda^((Tn - 1):0)
  R <- X
  R[!is.finite(R)] <- 0
  ewma_mean <- as.numeric(t(R) %*% weights)
  Rc <- sweep(R, 2, ewma_mean, "-")
  ewma_var <- as.numeric(t(Rc^2) %*% weights)
  sqrt(pmax(ewma_var, 1e-12))
}

ewma_gerber_corr_cov <- function(X, com = CORR_COM_COV,
                                 threshold = GERBER_C_COV) {
  X <- as.matrix(X)
  Tn <- nrow(X)
  N <- ncol(X)
  if (N == 1L) return(matrix(1, 1, 1))
  if (Tn < 10L) return(NULL)

  lambda <- com / (com + 1)
  weights <- (1 - lambda) * lambda^((Tn - 1):0)
  sigma_i <- ewma_vol_daily_cov(X, com = com)
  H <- matrix(rep(threshold * sigma_i, each = Tn), Tn, N)

  Xc <- X
  Xc[!is.finite(Xc)] <- 0
  zones <- matrix(0L, Tn, N)
  zones[Xc >= H] <- 1L
  zones[Xc <= -H] <- -1L

  sqrt_w <- sqrt(weights)
  Uw <- sweep((zones == 1L) * 1.0, 1, sqrt_w, "*")
  Dw <- sweep((zones == -1L) * 1.0, 1, sqrt_w, "*")
  NNw <- sweep((zones == 0L) * 1.0, 1, sqrt_w, "*")

  denom <- sum(weights) - crossprod(NNw)
  numer <- crossprod(Uw) + crossprod(Dw) - crossprod(Uw, Dw) -
    crossprod(Dw, Uw)

  G <- matrix(0, N, N)
  ok <- denom > 0
  G[ok] <- numer[ok] / denom[ok]
  G <- (G + t(G)) / 2
  diag(G) <- 1
  colnames(G) <- colnames(X)
  rownames(G) <- colnames(X)
  G
}

mean_abs_lower_corr <- function(C) {
  if (is.null(C) || any(!is.finite(C)) || ncol(C) < 2L) return(NA_real_)
  mean(abs(C[lower.tri(C)]), na.rm = TRUE)
}

expanding_mean_abs_corr <- function(ctx, method_fn, month_range,
                                    min_overlap_obs) {
  out <- data.frame(
    end_date = ctx$monthly_dates[month_range],
    mean_abs_corr = NA_real_,
    n_assets = NA_integer_,
    n_complete_overlap_obs = NA_integer_
  )

  for (k in seq_along(month_range)) {
    t <- month_range[k]
    elig <- ctx$elig_by_month[[t]]
    out$n_assets[k] <- length(elig)
    if (length(elig) < 2L) next

    ov_idx <- which(ctx$overlap_dates < ctx$monthly_dates[t])
    if (length(ov_idx) < min_overlap_obs) next

    O <- ctx$overlap_returns[ov_idx, elig, drop = FALSE]
    O <- O[complete.cases(O), , drop = FALSE]
    out$n_complete_overlap_obs[k] <- nrow(O)
    if (nrow(O) < min_overlap_obs) next

    C <- tryCatch(method_fn(O), error = function(e) NULL)
    out$mean_abs_corr[k] <- mean_abs_lower_corr(C)
  }

  tibble::as_tibble(out)
}

plot_expanding_corr <- function(sample_df, ewma_list, title, file_name,
                                sample_label, ewma_label) {
  out_file <- file.path(output_dir_cov, file_name)
  y_rng <- range(
    c(sample_df$mean_abs_corr,
      unlist(lapply(ewma_list, function(x) x$mean_abs_corr))),
    na.rm = TRUE
  )
  if (!all(is.finite(y_rng))) return(invisible(NULL))

  png(out_file, width = 1300, height = 850, res = 150)
  plot(sample_df$end_date, sample_df$mean_abs_corr,
       type = "l", col = "steelblue", lwd = 2, ylim = y_rng,
       xlab = "Slut-maaned (expanding window, tidsvarierende univers)",
       ylab = "Mean |korrelation|",
       main = title)
  grid(col = "gray85")
  for (k in seq_along(COM_LEVELS_PLOT)) {
    lines(ewma_list[[k]]$end_date, ewma_list[[k]]$mean_abs_corr,
          col = COM_COLS[k], lwd = 2)
  }
  legend("topleft",
         c(sample_label, paste0(ewma_label, " COM=", COM_LEVELS_PLOT)),
         col = c("steelblue", COM_COLS), lwd = 2, bty = "n")
  dev.off()

  invisible(out_file)
}

run_expanding_correlation_diagnostics <- function(ctx) {
  max_month <- min(INSAMPLE_MONTHS_COV, length(ctx$monthly_dates))
  if (max_month < 2L) return(list())
  insample_months <- 2L:max_month
  min_overlap_obs <- ceiling(2 * CORR_COM_COV / OVERLAP_COV)

  n_elig <- vapply(ctx$elig_by_month[insample_months], length, integer(1))
  cat(sprintf(
    "A2/A3-univers (tidsvarierende, in-sample): %d-%d aktiver per maaned\n",
    min(n_elig), max(n_elig)
  ))
  cat(sprintf(
    "A2/A3: maaned %d-%d | min complete overlap-obs = %d\n",
    min(insample_months), max(insample_months), min_overlap_obs
  ))
  cat("\nBeregner expanding-window korrelationsdiagnostik...\n")

  pearson_sample <- expanding_mean_abs_corr(
    ctx, sample_pearson_corr_cov, insample_months, min_overlap_obs
  )
  pearson_ewma <- lapply(COM_LEVELS_PLOT, function(com) {
    expanding_mean_abs_corr(
      ctx, function(x) ewma_pearson_corr_cov(x, com = com),
      insample_months, min_overlap_obs
    )
  })

  gerber_sample <- expanding_mean_abs_corr(
    ctx, function(x) sample_gerber_corr_cov(x, threshold = GERBER_C_COV),
    insample_months, min_overlap_obs
  )
  gerber_ewma <- lapply(COM_LEVELS_PLOT, function(com) {
    expanding_mean_abs_corr(
      ctx,
      function(x) ewma_gerber_corr_cov(x, com = com,
                                       threshold = GERBER_C_COV),
      insample_months, min_overlap_obs
    )
  })

  plot_expanding_corr(
    pearson_sample, pearson_ewma,
    title = "Pearson - Sample vs EWMA over forskellige COM",
    file_name = "cov_plot_a2_pearson_mean_abs_corr.png",
    sample_label = "Sample Pearson (equal weight)",
    ewma_label = "EWMA Pearson"
  )
  plot_expanding_corr(
    gerber_sample, gerber_ewma,
    title = "Gerber - Sample vs EWMA over forskellige COM",
    file_name = "cov_plot_a3_gerber_mean_abs_corr.png",
    sample_label = "Sample Gerber (equal weight)",
    ewma_label = "EWMA Gerber"
  )

  list(
    insample_start = min(ctx$monthly_dates[insample_months]),
    insample_end = max(ctx$monthly_dates[insample_months]),
    min_overlap_obs = min_overlap_obs,
    pearson_sample = pearson_sample,
    pearson_ewma = pearson_ewma,
    gerber_sample = gerber_sample,
    gerber_ewma = gerber_ewma
  )
}

constant_pca_universe <- function(ctx) {
  pca_start_month_idx <- min(
    length(ctx$monthly_dates),
    max(1L, 12L * PCA_START_YEARS)
  )

  nonempty <- which(vapply(ctx$elig_by_month, length, integer(1)) > 0L)
  candidates <- nonempty[nonempty >= pca_start_month_idx]
  if (length(candidates) == 0L) {
    candidates <- nonempty
  }
  if (length(candidates) == 0L) {
    return(list(
      pca_start_month_idx = pca_start_month_idx,
      pca_start_date = ctx$monthly_dates[pca_start_month_idx],
      assets = character(0)
    ))
  }

  assets <- sort(Reduce(intersect, ctx$elig_by_month[candidates]))
  list(
    pca_start_month_idx = pca_start_month_idx,
    pca_start_date = ctx$monthly_dates[pca_start_month_idx],
    assets = assets
  )
}

pca_rolling_fixed <- function(ov, in_fn, oos_fn,
                              L = ROLL_L, H = ROLL_H, step = ROLL_STEP) {
  Tn <- nrow(ov)
  N <- ncol(ov)
  if (N < 2L || Tn < L + H) {
    return(tibble::tibble(
      PC = integer(0),
      vol_exante = numeric(0),
      vol_real = numeric(0)
    ))
  }

  starts <- seq(1L, Tn - L - H + 1L, by = step)
  exante_mat <- matrix(NA_real_, length(starts), N)
  real_mat <- matrix(NA_real_, length(starts), N)

  for (k in seq_along(starts)) {
    a <- starts[k]
    est <- ov[a:(a + L - 1L), , drop = FALSE]
    fwd <- ov[(a + L):(a + L + H - 1L), , drop = FALSE]

    est <- est[complete.cases(est), , drop = FALSE]
    fwd <- fwd[complete.cases(fwd), , drop = FALSE]
    if (nrow(est) < 10L || nrow(fwd) < 2L) next

    C_in <- tryCatch(in_fn(est), error = function(e) NULL)
    C_oos <- tryCatch(oos_fn(fwd), error = function(e) NULL)
    if (is.null(C_in) || is.null(C_oos) ||
        any(!is.finite(C_in)) || any(!is.finite(C_oos))) {
      next
    }

    eig <- eigen(C_in, symmetric = TRUE)
    ord <- order(eig$values, decreasing = TRUE)
    P <- eig$vectors[, ord, drop = FALSE]
    lambda <- eig$values[ord]

    exante_mat[k, ] <- sqrt(pmax(lambda, 0))
    real_mat[k, ] <- sqrt(pmax(colSums((C_oos %*% P) * P), 0))
  }

  tibble::tibble(
    PC = seq_len(N),
    vol_exante = colMeans(exante_mat, na.rm = TRUE),
    vol_real = colMeans(real_mat, na.rm = TRUE)
  )
}

plot_pca_panel <- function(df, title, file_name) {
  if (nrow(df) == 0L) return(invisible(NULL))

  out_file <- file.path(output_dir_cov, file_name)
  y_rng <- range(c(df$vol_exante, df$vol_real), na.rm = TRUE)
  if (!all(is.finite(y_rng))) return(invisible(NULL))

  png(out_file, width = 1300, height = 850, res = 150)
  plot(df$PC, df$vol_exante, type = "l", col = "steelblue", lwd = 2,
       ylim = y_rng,
       xlab = "Principalkomponent",
       ylab = "Volatilitet per PC",
       main = paste("PCA: gns. ex-ante vs. realiseret volatilitet -", title))
  grid(col = "gray85")
  points(df$PC, df$vol_real, pch = 18, col = "firebrick")
  legend("topright", c("Ex-ante (gns.)", "Realiseret (gns.)"),
         col = c("steelblue", "firebrick"), pch = c(NA, 18),
         lty = c(1, NA), lwd = c(2, NA), bty = "n", cex = 0.85)
  dev.off()

  invisible(out_file)
}

pca_ratio_summary_one <- function(df, label, n_show = 10L) {
  if (nrow(df) == 0L) {
    return(tibble::tibble(
      estimator = label,
      n_tail_pc = NA_integer_,
      min_ratio = NA_real_,
      max_ratio = NA_real_
    ))
  }

  tail_df <- utils::tail(df, min(n_show, nrow(df)))
  ratio <- tail_df$vol_real / pmax(tail_df$vol_exante, 1e-12)

  tibble::tibble(
    estimator = label,
    n_tail_pc = length(ratio),
    min_ratio = min(ratio, na.rm = TRUE),
    max_ratio = max(ratio, na.rm = TRUE)
  )
}

pca_ratio_summary <- function(ewma_pearson, sample_pearson, sample_gerber) {
  dplyr::bind_rows(
    pca_ratio_summary_one(ewma_pearson, "EWMA Pearson"),
    pca_ratio_summary_one(sample_pearson, "Sample Pearson"),
    pca_ratio_summary_one(sample_gerber, "Sample Gerber")
  )
}

run_pca_diagnostics <- function(ctx) {
  cat("\nBeregner rullende PCA-diagnostik...\n")

  pca_universe <- constant_pca_universe(ctx)
  if (length(pca_universe$assets) < 3L) {
    stop("For faa aktiver i PCA-universet - flyt PCA-startpunktet eller ",
         "loesn eligibility-kriteriet.")
  }

  pca_ov_idx <- which(ctx$overlap_dates >= pca_universe$pca_start_date)
  pca_overlap <- ctx$overlap_returns[
    pca_ov_idx, pca_universe$assets, drop = FALSE
  ]

  cat(sprintf(
    "PCA-univers (eligible fra aar %d og frem): %d af %d aktiver\n",
    PCA_START_YEARS, length(pca_universe$assets), ncol(ctx$R)
  ))
  cat(sprintf(
    "PCA overlap-obs: %d (fra %s)\n",
    nrow(pca_overlap), format(pca_universe$pca_start_date, "%Y-%m")
  ))

  ewma_pearson <- pca_rolling_fixed(
    pca_overlap,
    in_fn = function(x) ewma_pearson_corr_cov(x, com = CORR_COM_COV),
    oos_fn = sample_pearson_corr_cov
  )
  sample_gerber <- pca_rolling_fixed(
    pca_overlap,
    in_fn = function(x) sample_gerber_corr_cov(x, threshold = GERBER_C_COV),
    oos_fn = function(x) sample_gerber_corr_cov(x, threshold = GERBER_C_COV)
  )
  sample_pearson <- pca_rolling_fixed(
    pca_overlap,
    in_fn = sample_pearson_corr_cov,
    oos_fn = sample_pearson_corr_cov
  )

  plot_pca_panel(ewma_pearson, "EWMA Pearson",
                 "cov_pca_ewma_pearson.png")
  plot_pca_panel(sample_gerber, "Sample Gerber",
                 "cov_pca_sample_gerber.png")
  plot_pca_panel(sample_pearson, "Sample Pearson",
                 "cov_pca_sample_pearson.png")

  ratio_summary <- pca_ratio_summary(
    ewma_pearson = ewma_pearson,
    sample_pearson = sample_pearson,
    sample_gerber = sample_gerber
  )

  list(
    ewma_pearson = ewma_pearson,
    sample_gerber = sample_gerber,
    sample_pearson = sample_pearson,
    ratio_summary = ratio_summary,
    pca_universe = pca_universe,
    pca_overlap_n = nrow(pca_overlap)
  )
}

run_covariance_diagnostics <- function(data = NULL) {
  cov_data <- prepare_covariance_data(data = data)
  R <- cov_data$returns
  dates <- cov_data$dates
  ctx <- build_covariance_context(R, dates)

  cat("=== Kovariansdiagnostik paa RealData_EPO_Daily datagrundlag ===\n")
  cat(sprintf("Daglige returns: %d dage x %d aktiver\n", nrow(R), ncol(R)))
  cat(sprintf("Periode: %s til %s\n", min(dates), max(dates)))

  expanding <- run_expanding_correlation_diagnostics(ctx)
  pca <- run_pca_diagnostics(ctx)

  cat("\nBund-PC ratio realiseret/ex-ante:\n")
  print(pca$ratio_summary, n = Inf)
  cat("\nPlots gemt i: ", output_dir_cov, "\n", sep = "")

  invisible(list(
    data = cov_data,
    context = ctx,
    expanding = expanding,
    pca = pca,
    output_dir = output_dir_cov,
    settings = list(
      insample_months = INSAMPLE_MONTHS_COV,
      overlap = OVERLAP_COV,
      vol_com = VOL_COM_COV,
      corr_com = CORR_COM_COV,
      gerber_threshold = GERBER_C_COV,
      roll_l = ROLL_L,
      roll_h = ROLL_H,
      roll_step = ROLL_STEP,
      pca_start_years = PCA_START_YEARS
    )
  ))
}

if (!exists("RUN_COV_DIAGNOSTICS")) {
  RUN_COV_DIAGNOSTICS <- RUN_COV_DIAGNOSTICS_DEFAULT
}
if (isTRUE(RUN_COV_DIAGNOSTICS)) {
  cov_results <- run_covariance_diagnostics()
}
