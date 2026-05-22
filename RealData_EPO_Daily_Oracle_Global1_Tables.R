##############################################
# REALDATA_EPO_DAILY_ORACLE_GLOBAL1_TABLES.R #
##############################################

project_dir <- Sys.getenv("BACHELOR_PROJECT_DIR", unset = getwd())
real_data_script <- file.path(project_dir, "R", "RealData_EPO_Daily.R")

RUN_REAL_EPO <- FALSE
source(real_data_script)

get_oracle_results <- function(results = NULL) {
  if (!is.null(results)) return(results)
  if (exists("real_epo_results", inherits = TRUE)) {
    cat("Bruger eksisterende real_epo_results fra R-sessionen.\n")
    return(get("real_epo_results", inherits = TRUE))
  }

  cat("real_epo_results findes ikke. Koerer kun Global 1 backtest...\n")
  run_real_data_epo(samples = "Global 1")
}

oracle_table2_columns <- function() {
  c(
    "Oracle MVO",
    paste0("Oracle EPO fixed w = ", report_w_grid),
    "Oracle EPO^s: out-of-sample (Table 2 grid)",
    paste0("Oracle Anchored EPO fixed w = ", report_w_grid),
    "Oracle Anchored EPO^s: out-of-sample (Table 2 grid)"
  )
}

oracle_table2_labels <- function(cols) {
  vapply(cols, function(col) {
    if (startsWith(col, "Oracle Anchored EPO fixed w = ")) {
      w_val <- as.numeric(sub("Oracle Anchored EPO fixed w = ", "", col))
      return(paste0("Oracle Anchored EPO(w): ", 100 * w_val, "%"))
    }
    if (startsWith(col, "Oracle EPO fixed w = ")) {
      w_val <- as.numeric(sub("Oracle EPO fixed w = ", "", col))
      return(paste0("Oracle EPO(w): ", 100 * w_val, "%"))
    }
    col
  }, character(1), USE.NAMES = FALSE)
}

summarise_oracle_table2_global1 <- function(results) {
  ret_tbl <- results$returns
  cols <- oracle_table2_columns()
  missing_cols <- setdiff(cols, names(ret_tbl))
  if (length(missing_cols) > 0L) {
    stop("Mangler Oracle-kolonner i returns: ",
         paste(missing_cols, collapse = ", "))
  }

  has_oos <- is.finite(ret_tbl$`Oracle EPO^s: out-of-sample (Table 2 grid)`) |
    is.finite(ret_tbl$`Oracle Anchored EPO^s: out-of-sample (Table 2 grid)`)
  tmp <- ret_tbl[ret_tbl$sample == "Global 1" & has_oos, ]
  if (nrow(tmp) == 0L) return(tibble::tibble())

  tibble::tibble(
    Portfolio = oracle_table2_labels(cols),
    `Global 1` = round(vapply(cols, function(col) {
      ann_sharpe_monthly(tmp[[col]], tmp$Date)
    }, numeric(1)), 2)
  )
}

summarise_oracle_table4_global1 <- function(results) {
  ret_tbl <- results$returns
  turnover_tbl <- results$turnover
  gross_tbl <- results$gross_leverage
  cols <- oracle_table2_columns()

  missing_ret_cols <- setdiff(cols, names(ret_tbl))
  missing_turn_cols <- setdiff(cols, names(turnover_tbl))
  missing_gross_cols <- setdiff(cols, names(gross_tbl))
  if (length(missing_ret_cols) > 0L ||
      length(missing_turn_cols) > 0L ||
      length(missing_gross_cols) > 0L) {
    stop(
      "Mangler Oracle-kolonner. Returns: ",
      paste(missing_ret_cols, collapse = ", "),
      " | Turnover: ",
      paste(missing_turn_cols, collapse = ", "),
      " | Gross leverage: ",
      paste(missing_gross_cols, collapse = ", ")
    )
  }

  has_oos <- is.finite(ret_tbl$`Oracle EPO^s: out-of-sample (Table 2 grid)`) |
    is.finite(ret_tbl$`Oracle Anchored EPO^s: out-of-sample (Table 2 grid)`)
  tmp <- ret_tbl[ret_tbl$sample == "Global 1" & has_oos, ]
  if (nrow(tmp) == 0L) return(tibble::tibble())

  turn_tmp <- turnover_tbl[
    turnover_tbl$sample == "Global 1" &
      turnover_tbl$Date >= min(tmp$Date) &
      turnover_tbl$Date <= max(tmp$Date),
  ]
  gross_tmp <- gross_tbl[
    gross_tbl$sample == "Global 1" &
      gross_tbl$Date >= min(tmp$Date) &
      gross_tbl$Date <= max(tmp$Date),
  ]
  benchmark_1n <- tmp[["Long only: 1/N"]]

  out <- dplyr::bind_rows(lapply(cols, function(col) {
    r <- tmp[[col]]
    turnover_col <- turn_tmp[[col]]
    gross_col <- gross_tmp[[col]]

    ann_ret_i <- ann_return(r, periods_per_year)
    ann_vol_i <- ann_vol(r, periods_per_year)
    ann_turnover_i <- months_per_year * mean(turnover_col, na.rm = TRUE)
    avg_gross_i <- mean(gross_col, na.rm = TRUE)
    vol_scaler_i <- if (is.finite(ann_vol_i) && ann_vol_i > 1e-12) {
      0.10 / ann_vol_i
    } else {
      NA_real_
    }

    tibble::tibble(
      Portfolio = oracle_table2_labels(col),
      AnnReturn = ann_ret_i,
      AnnVol = ann_vol_i,
      IR_vs_1N = ann_ir_monthly(r, benchmark_1n, tmp$Date),
      GrossLeverage_per_10pctVol = avg_gross_i * vol_scaler_i,
      AnnTurnover_pct_AvgGrossLeverage =
        100 * ann_turnover_i / avg_gross_i
    )
  }))

  format_table4(out)
}

run_oracle_global1_tables <- function(results = NULL) {
  results <- get_oracle_results(results)

  table2_oracle_global1 <- summarise_oracle_table2_global1(results)
  table4_oracle_global1 <- summarise_oracle_table4_global1(results)

  cat("\nTable 2-style Oracle portfolios for Global 1:\n")
  print_readable_table(table2_oracle_global1)

  cat("\nTable 4-style Oracle portfolios for Global 1:\n")
  print_readable_table(table4_oracle_global1)

  invisible(list(
    table2_oracle_global1 = table2_oracle_global1,
    table4_oracle_global1 = table4_oracle_global1
  ))
}

print_readable_table <- function(tbl) {
  old_width <- getOption("width")
  on.exit(options(width = old_width), add = TRUE)
  options(width = 220)
  print(as.data.frame(tbl), row.names = FALSE, right = FALSE)
}

oracle_global1_tables <- run_oracle_global1_tables()
