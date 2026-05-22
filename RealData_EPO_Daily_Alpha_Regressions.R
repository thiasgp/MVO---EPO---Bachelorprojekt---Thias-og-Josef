##########################################
# REALDATA_EPO_DAILY_ALPHA_REGRESSIONS.R #
##########################################

RUN_SPANNING_REGRESSIONS_DEFAULT <- if (exists("RUN_SPANNING_REGRESSIONS",
                                               inherits = TRUE)) {
  get("RUN_SPANNING_REGRESSIONS", inherits = TRUE)
} else {
  TRUE
}

project_dir <- Sys.getenv("BACHELOR_PROJECT_DIR", unset = getwd())
real_data_script <- file.path(project_dir, "R", "RealData_EPO_Daily.R")

RUN_REAL_EPO <- FALSE
source(real_data_script)

month_id <- function(dates) {
  format(as.Date(dates), "%Y-%m")
}

compound_by_month <- function(x, dates) {
  ok <- is.finite(x) & !is.na(dates)
  if (!any(ok)) {
    return(tibble::tibble(Month = character(0), ret = numeric(0)))
  }

  split_ret <- split(x[ok], month_id(dates[ok]))
  tibble::tibble(
    Month = names(split_ret),
    ret = as.numeric(vapply(split_ret, function(r) prod(1 + r) - 1,
                            numeric(1)))
  )
}

monthly_ann_vol <- function(x) {
  x <- x[is.finite(x)]
  if (length(x) < months_per_year || sd(x) < 1e-12) return(NA_real_)
  sd(x) * sqrt(months_per_year)
}

extract_monthly_portfolio <- function(results, sample_name, portfolio_col,
                                      start_date = NULL, end_date = NULL) {
  df <- results$returns[results$returns$sample == sample_name, , drop = FALSE]
  if (!portfolio_col %in% names(df)) {
    stop("Kolonnen findes ikke: ", portfolio_col, " for ", sample_name)
  }
  if (!is.null(start_date)) {
    df <- df[df$Date >= as.Date(start_date), , drop = FALSE]
  }
  if (!is.null(end_date)) {
    df <- df[df$Date <= as.Date(end_date), , drop = FALSE]
  }

  out <- compound_by_month(df[[portfolio_col]], df$Date)
  names(out)[names(out) == "ret"] <- "return"
  out
}

make_regression_data <- function(results,
                                 portfolio_sample,
                                 portfolio_col,
                                 benchmark_sample,
                                 benchmark_col,
                                 start_date = NULL,
                                 end_date = NULL) {
  p <- extract_monthly_portfolio(
    results, portfolio_sample, portfolio_col, start_date, end_date
  )
  b <- extract_monthly_portfolio(
    results, benchmark_sample, benchmark_col, start_date, end_date
  )

  names(p)[names(p) == "return"] <- "portfolio"
  names(b)[names(b) == "return"] <- "benchmark"

  out <- merge(p, b, by = "Month", all = FALSE)
  out <- out[is.finite(out$portfolio) & is.finite(out$benchmark), ]
  out
}

scale_regression_data_to_10pct <- function(reg_data,
                                           target_ann_vol = 0.10) {
  p_vol <- monthly_ann_vol(reg_data$portfolio)
  b_vol <- monthly_ann_vol(reg_data$benchmark)

  p_scale <- if (is.finite(p_vol) && p_vol > 1e-12) {
    target_ann_vol / p_vol
  } else {
    NA_real_
  }
  b_scale <- if (is.finite(b_vol) && b_vol > 1e-12) {
    target_ann_vol / b_vol
  } else {
    NA_real_
  }

  scaled <- reg_data
  if (is.finite(p_scale)) scaled$portfolio <- scaled$portfolio * p_scale
  if (is.finite(b_scale)) scaled$benchmark <- scaled$benchmark * b_scale

  list(
    data = scaled,
    portfolio_ann_vol_unscaled = p_vol,
    benchmark_ann_vol_unscaled = b_vol,
    portfolio_vol_scaler = p_scale,
    benchmark_vol_scaler = b_scale
  )
}

portfolio_leverage_adjustment <- function(results,
                                          portfolio_sample,
                                          portfolio_col,
                                          portfolio_vol_scaler,
                                          start_date = NULL,
                                          end_date = NULL) {
  avg_gross_i <- NA_real_
  if (!is.null(results$gross_leverage)) {
    gross_df <- results$gross_leverage[
      results$gross_leverage$sample == portfolio_sample, , drop = FALSE
    ]
    if (portfolio_col %in% names(gross_df)) {
      if (!is.null(start_date)) {
        gross_df <- gross_df[gross_df$Date >= as.Date(start_date), ,
                             drop = FALSE]
      }
      if (!is.null(end_date)) {
        gross_df <- gross_df[gross_df$Date <= as.Date(end_date), ,
                             drop = FALSE]
      }
      avg_gross_i <- mean(gross_df[[portfolio_col]], na.rm = TRUE)
    }
  }

  gross_10pct <- if (is.finite(avg_gross_i) &&
                     is.finite(portfolio_vol_scaler)) {
    avg_gross_i * portfolio_vol_scaler
  } else {
    NA_real_
  }

  tibble::tibble(
    avg_gross_leverage = avg_gross_i,
    gross_leverage_per_10pct_vol = gross_10pct
  )
}

wald_joint_alpha0_beta1 <- function(fit) {
  theta <- coef(fit)
  V <- vcov(fit)
  R <- rbind(c(1, 0), c(0, 1))
  q <- c(0, 1)
  diff <- as.numeric(R %*% theta - q)
  RVRT <- R %*% V %*% t(R)
  stat <- as.numeric(t(diff) %*% solve(RVRT, diff))
  df1 <- length(q)
  df2 <- df.residual(fit)
  f_stat <- stat / df1
  p_val <- 1 - pf(f_stat, df1, df2)

  c(f_stat = f_stat, df1 = df1, df2 = df2, p_val = p_val)
}

run_spanning_regression <- function(reg_data) {
  if (nrow(reg_data) < months_per_year) {
    return(list(model = NULL, summary = tibble::tibble(
      n_months = nrow(reg_data),
      alpha_monthly = NA_real_,
      alpha_ann = NA_real_,
      alpha_ann_leverage_adj = NA_real_,
      alpha_t_leverage_adj = NA_real_,
      alpha_t = NA_real_,
      alpha_p = NA_real_,
      beta = NA_real_,
      beta_eq1_t = NA_real_,
      beta_eq1_p = NA_real_,
      joint_f = NA_real_,
      joint_p = NA_real_,
      r_squared = NA_real_,
      corr = NA_real_
    )))
  }

  fit <- lm(portfolio ~ benchmark, data = reg_data)
  s <- summary(fit)
  coefs <- coef(s)

  alpha_monthly <- unname(coef(fit)[["(Intercept)"]])
  beta <- unname(coef(fit)[["benchmark"]])
  se_beta <- coefs["benchmark", "Std. Error"]
  beta_eq1_t <- (beta - 1) / se_beta
  beta_eq1_p <- 2 * pt(abs(beta_eq1_t), df = df.residual(fit),
                       lower.tail = FALSE)
  joint <- wald_joint_alpha0_beta1(fit)

  list(
    model = fit,
    summary = tibble::tibble(
      n_months = nrow(reg_data),
      alpha_monthly = alpha_monthly,
      alpha_ann = months_per_year * alpha_monthly,
      alpha_ann_leverage_adj = NA_real_,
      alpha_t_leverage_adj = coefs["(Intercept)", "t value"],
      alpha_t = coefs["(Intercept)", "t value"],
      alpha_p = coefs["(Intercept)", "Pr(>|t|)"],
      beta = beta,
      beta_eq1_t = beta_eq1_t,
      beta_eq1_p = beta_eq1_p,
      joint_f = joint[["f_stat"]],
      joint_p = joint[["p_val"]],
      r_squared = s$r.squared,
      corr = cor(reg_data$portfolio, reg_data$benchmark)
    )
  )
}

format_spanning_table <- function(tbl) {
  tbl |>
    dplyr::mutate(
      alpha_monthly = sprintf("%.3f%%", 100 * alpha_monthly),
      alpha_ann = sprintf("%.2f%%", 100 * alpha_ann),
      alpha_ann_leverage_adj = sprintf(
        "%.2f%%",
        100 * alpha_ann_leverage_adj
      ),
      alpha_t_leverage_adj = sprintf("%.2f", alpha_t_leverage_adj),
      portfolio_ann_vol_unscaled = sprintf(
        "%.2f%%",
        100 * portfolio_ann_vol_unscaled
      ),
      benchmark_ann_vol_unscaled = sprintf(
        "%.2f%%",
        100 * benchmark_ann_vol_unscaled
      ),
      portfolio_vol_scaler = sprintf("%.2f", portfolio_vol_scaler),
      benchmark_vol_scaler = sprintf("%.2f", benchmark_vol_scaler),
      avg_gross_leverage = sprintf("%.0f%%", 100 * avg_gross_leverage),
      gross_leverage_per_10pct_vol = sprintf(
        "%.0f%%",
        100 * gross_leverage_per_10pct_vol
      ),
      alpha_t = sprintf("%.2f", alpha_t),
      alpha_p = sprintf("%.3f", alpha_p),
      beta = sprintf("%.2f", beta),
      beta_eq1_t = sprintf("%.2f", beta_eq1_t),
      beta_eq1_p = sprintf("%.3f", beta_eq1_p),
      joint_f = sprintf("%.2f", joint_f),
      joint_p = sprintf("%.3f", joint_p),
      r_squared = sprintf("%.2f", r_squared),
      corr = sprintf("%.2f", corr)
    )
}

format_spanning_output <- function(tbl) {
  tbl_fmt <- format_spanning_table(tbl)

  defs <- data.frame(
    Nr = seq_len(nrow(tbl_fmt)),
    Test = tbl_fmt$Test,
    Equation = tbl_fmt$Equation,
    Portfolio = paste(tbl_fmt$PortfolioSample, tbl_fmt$Portfolio, sep = " | "),
    Benchmark = paste(tbl_fmt$BenchmarkSample, tbl_fmt$Benchmark, sep = " | "),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )

  coefficients <- data.frame(
    Nr = seq_len(nrow(tbl_fmt)),
    n_months = tbl_fmt$n_months,
    alpha_ann_lev_adj = tbl_fmt$alpha_ann_leverage_adj,
    gross_lev_10pct_vol = tbl_fmt$gross_leverage_per_10pct_vol,
    alpha_t = tbl_fmt$alpha_t_leverage_adj,
    alpha_p = tbl_fmt$alpha_p,
    beta = tbl_fmt$beta,
    r_squared = tbl_fmt$r_squared,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )

  spanning <- data.frame(
    Nr = seq_len(nrow(tbl_fmt)),
    joint_F_alpha0_beta1 = tbl_fmt$joint_f,
    joint_p_alpha0_beta1 = tbl_fmt$joint_p,
    r_squared = tbl_fmt$r_squared,
    corr = tbl_fmt$corr,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )

  list(
    definitions = defs,
    coefficients = coefficients,
    spanning = spanning
  )
}

print_spanning_table <- function(tbl) {
  formatted <- format_spanning_output(tbl)

  old_width <- getOption("width")
  on.exit(options(width = old_width), add = TRUE)
  options(width = 220)

  cat("Regressioner:\n")
  print(formatted$definitions, row.names = FALSE, right = FALSE)

  cat("\nAlpha og beta:\n")
  print(formatted$coefficients, row.names = FALSE, right = FALSE)

  cat("\nSpanning-test H0: alpha = 0 og beta = 1:\n")
  print(formatted$spanning, row.names = FALSE, right = FALSE)

  invisible(formatted)
}

default_oos_start <- function(results) {
  candidates <- results$chosen_w$Date[is.finite(results$chosen_w$chosen_w)]
  if (length(candidates) == 0L) {
    return(NA_Date_)
  }
  min(candidates)
}

spanning_regression_specs <- function() {
  tibble::tribble(
    ~Test, ~Equation, ~PortfolioSample, ~Portfolio, ~BenchmarkSample, ~Benchmark,
    "Gerber: Global 3 MVO vs Global 1 MVO",
    "R_G3_MVO = alpha + beta * R_G1_MVO + eps",
    "Global 3", "EPO fixed w = 0",
    "Global 1", "EPO fixed w = 0",
    "EPO shrinkage: Global 1 EPO OOS vs Global 1 MVO",
    "R_G1_EPO_OOS = alpha + beta * R_G1_MVO + eps",
    "Global 1", "EPO^s: out-of-sample (Table 2 grid)",
    "Global 1", "EPO fixed w = 0",
    "Anchored EPO: Global 3 Anchored EPO OOS vs Global 3 1/N",
    "R_G3_Anch_EPO_OOS = alpha + beta * R_1N + eps",
    "Global 3", "Anchored EPO^s: out-of-sample (Table 2 grid)",
    "Global 3", "Long only: 1/N"
  )
}

run_real_data_spanning_tests <- function(results = NULL,
                                         start_date = NULL,
                                         end_date = NULL) {
  if (is.null(results)) {
    if (exists("real_epo_results", inherits = TRUE)) {
      results <- get("real_epo_results", inherits = TRUE)
      cat("Bruger eksisterende real_epo_results fra R-sessionen.\n")
    } else {
      cat("real_epo_results findes ikke. Koerer RealData_EPO_Daily backtest foerst...\n")
      results <- run_real_data_epo()
    }
  }

  if (is.null(start_date)) {
    start_date <- default_oos_start(results)
  }
  if (is.null(end_date)) {
    end_date <- max(results$returns$Date, na.rm = TRUE)
  }

  specs <- spanning_regression_specs()
  reg_data <- vector("list", nrow(specs))
  models <- vector("list", nrow(specs))

  summary_tbl <- dplyr::bind_rows(lapply(seq_len(nrow(specs)), function(i) {
    d <- make_regression_data(
      results = results,
      portfolio_sample = specs$PortfolioSample[i],
      portfolio_col = specs$Portfolio[i],
      benchmark_sample = specs$BenchmarkSample[i],
      benchmark_col = specs$Benchmark[i],
      start_date = start_date,
      end_date = end_date
    )
    scaled <- scale_regression_data_to_10pct(d)
    reg <- run_spanning_regression(scaled$data)
    lev <- portfolio_leverage_adjustment(
      results = results,
      portfolio_sample = specs$PortfolioSample[i],
      portfolio_col = specs$Portfolio[i],
      portfolio_vol_scaler = scaled$portfolio_vol_scaler,
      start_date = start_date,
      end_date = end_date
    )
    scale_summary <- tibble::tibble(
      portfolio_ann_vol_unscaled = scaled$portfolio_ann_vol_unscaled,
      benchmark_ann_vol_unscaled = scaled$benchmark_ann_vol_unscaled,
      portfolio_vol_scaler = scaled$portfolio_vol_scaler,
      benchmark_vol_scaler = scaled$benchmark_vol_scaler
    )
    reg_summary <- dplyr::bind_cols(reg$summary, scale_summary, lev)
    reg_summary$alpha_ann_leverage_adj <-
      reg_summary$alpha_ann / reg_summary$gross_leverage_per_10pct_vol
    # Leverage-justering dividerer alpha og SE med samme positive konstant.
    # Derfor er t-statistikken identisk med t-statistikken for raa alpha.
    reg_summary$alpha_t_leverage_adj <- reg_summary$alpha_t

    reg_data[[i]] <<- scaled$data
    models[[i]] <<- reg$model

    dplyr::bind_cols(
      specs[i, ],
      reg_summary
    )
  }))

  names(reg_data) <- specs$Test
  names(models) <- specs$Test

  cat("\n========== Spanning-regressioner ==========\n")
  cat(sprintf("Frekvens: maanedligt compoundede afkast | Periode: %s til %s\n",
              as.character(as.Date(start_date)),
              as.character(as.Date(end_date))))
  cat("Model: portfolio_t = alpha + beta * benchmark_t + error_t\n")
  cat("Portfolio og benchmark skaleres til 10% annualiseret vol foer OLS.\n")
  cat("Rapporteret alpha = (12 x alpha_monthly) / gross leverage per 10% vol.\n")
  cat("Alpha-t-statistikken er den samme som for raa alpha, da alpha divideres med en konstant.\n\n")
  cat("Spanning H0 i et en-benchmark setup: alpha = 0 og beta = 1.\n\n")
  formatted_output <- print_spanning_table(summary_tbl)

  invisible(list(
    specs = specs,
    start_date = as.Date(start_date),
    end_date = as.Date(end_date),
    summary = summary_tbl,
    formatted_summary = format_spanning_table(summary_tbl),
    formatted_output = formatted_output,
    models = models,
    regression_data = reg_data
  ))
}

if (!exists("RUN_SPANNING_REGRESSIONS")) {
  RUN_SPANNING_REGRESSIONS <- RUN_SPANNING_REGRESSIONS_DEFAULT
}
if (isTRUE(RUN_SPANNING_REGRESSIONS)) {
  real_epo_spanning_tests <- run_real_data_spanning_tests()
}
