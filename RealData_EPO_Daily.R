########################
# REALDATA_EPO_DAILY.R #
########################

RUN_REAL_EPO_DEFAULT <- if (exists("RUN_REAL_EPO", inherits = TRUE)) {
  get("RUN_REAL_EPO", inherits = TRUE)
} else {
  TRUE
}

required_packages <- c("readxl", "dplyr", "purrr", "tibble", "lubridate")
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_packages) > 0) {
  stop("Manglende pakker: ", paste(missing_packages, collapse = ", "),
       ". Installer dem foer scriptet koeres.")
}

suppressPackageStartupMessages({
  library(readxl)
  library(dplyr)
  library(purrr)
  library(tibble)
  library(lubridate)
})


# 1. PARAMETRE
project_dir <- Sys.getenv("BACHELOR_PROJECT_DIR", unset = getwd())
input_file <- file.path(project_dir, "data", "Data_Prices_samlet.xlsx")
input_sheet <- "Master"
rf_file <- file.path(project_dir, "data", "F-F_Research_Data_Factors_daily.csv")
fx_rate_file <- file.path(project_dir, "data", "DATA FX.xlsx")
fx_rate_sheet <- "Sheet6"
excel_guess_max <- 20000
output_dir <- file.path(project_dir, "output", "RealData_Output")

analysis_start_date <- NULL

periods_per_year <- 261L
months_per_year <- 12L

mom_lookback_days <- periods_per_year
signal_scale <- 0.10

com_vol <- 60L
com_corr <- 150L

min_asset_history_days <- 300L
min_risk_complete_case_days <- 300L

min_asset_history_coverage <- 15 / 22
min_signal_coverage <- 15 / 22

min_oos_selection_days <- 15L * periods_per_year

rebalance_every_months <- 1L

gamma_target_ann_vol <- 0.40

paper_gamma <- function(n_assets) {
  signal_scale * sqrt(months_per_year) * n_assets / gamma_target_ann_vol
}


global2_corr_shrink <- 0.05

gerber_threshold <- 0.5

fill_missing_returns_after_start <- FALSE
use_bond_duration_scaling <- TRUE
use_fx_interest_rate_carry <- FALSE
use_local_rf_for_equity <- TRUE
carry_forward_us_rf <- TRUE
fx_term_premium_lookback_years <- 5L

# Valg af Leverage
max_gross_leverage <- suppressWarnings(
  as.numeric(Sys.getenv("MAX_GROSS_LEVERAGE", "NA"))
)
use_gross_leverage_cap <- is.finite(max_gross_leverage) &&
  max_gross_leverage > 0


w_grid_table2 <- c(0, 0.10, 0.25, 0.50, 0.75, 0.90, 0.99, 1.00)
w_grid_fine   <- seq(0, 1, by = 0.05)

w_grid_all <- sort(unique(c(w_grid_table2, w_grid_fine)))

report_w_grid <- w_grid_table2


# 2. Data
equities <- c(
  "SPXT_Close",
  "AS51T", "DAX", "FTSEMIBN", "TPXGDDVD", "TUKXG",
  "PX1GR", "AEXGR", "IBEXTR"
)

fx <- c(
  "AUDUSD", "CADUSD", "EURUSD", "JPYUSD", "NZDUSD",
  "NOKUSD", "SEKUSD", "CHFUSD", "GBPUSD"
)

equity_rf_currency_map <- c(
  SPXT_Close = "USD",
  AS51T      = "AUDUSD",
  DAX        = "EURUSD",
  FTSEMIBN   = "EURUSD",
  TPXGDDVD   = "JPYUSD",
  TUKXG      = "GBPUSD",
  PX1GR      = "EURUSD",
  AEXGR      = "EURUSD",
  IBEXTR     = "EURUSD"
)

futures_pairs <- list(
  TU = c("TU1", "TU2"),
  FV = c("FV1", "FV2"),
  TY = c("TY1", "TY2"),
  US = c("US1", "US2"),
  YM = c("YM1", "YM2"),
  XM = c("XM1", "XM2"),
  DU = c("DU1", "DU2"),
  OE = c("OE1", "OE2"),
  RX = c("RX1", "RX2"),
  UB = c("UB1", "UB2"),
  CN = c("CN1", "CN2"),
  JB = c("JB1", "JB2"),
  G  = c("G1",  "G2"),
  CL = c("CL1", "CL2"),
  CO = c("CO1", "CO2"),
  XB = c("XB1", "XB2"),
  HO = c("HO1", "HO2"),
  NG = c("NG1", "NG2"),
  GC = c("GC1", "GC2"),
  SI = c("SI1", "SI2"),
  PL = c("PL1", "PL2"),
  LA = c("LA1", "LA2"),
  LP = c("LP1", "LP2"),
  LN = c("LN1", "LN2"),
  LX = c("LX1", "LX2"),
  SB = c("SB1", "SB2"),
  LC = c("LC1", "LC2"),
  LH = c("LH1", "LH2"),
  C  = c("C1",  "C2"),
  BO = c("BO1", "BO2"),
  SM = c("SM1", "SM2"),
  S  = c("S1",  "S2"),
  W  = c("W1",  "W2"),
  CT = c("CT1", "CT2"),
  KC = c("KC1", "KC2"),
  CC = c("CC1", "CC2"),
  QS = c("QS1", "QS2")
)

bd_shift <- function(d, n) {
  d <- as.Date(d)
  if (n == 0) return(d)
  step <- sign(n)
  count <- 0
  while (count < abs(n)) {
    d <- d + step
    if (as.integer(format(d, "%u")) <= 5) count <- count + 1
  }
  d
}

last_bd_of_month <- function(y, m) {
  d <- as.Date(sprintf(
    "%d-%02d-01",
    if (m == 12) y + 1 else y,
    if (m == 12) 1 else m + 1
  )) - 1
  while (as.integer(format(d, "%u")) > 5) d <- d - 1
  d
}

nth_bd_of_month <- function(y, m, n) {
  d <- as.Date(sprintf("%d-%02d-01", y, m))
  count <- 0
  repeat {
    if (as.integer(format(d, "%u")) <= 5) count <- count + 1
    if (count >= n) return(d)
    d <- d + 1
  }
}

nth_weekday_of_month <- function(y, m, n, wd) {
  d <- as.Date(sprintf("%d-%02d-01", y, m))
  while (as.integer(format(d, "%u")) != wd) d <- d + 1
  d + 7 * (n - 1)
}

prev_month <- function(y, m) {
  list(
    y = if (m == 1) y - 1 else y,
    m = if (m == 1) 12 else m - 1
  )
}

build_roll_calendar <- function(category, date_range) {
  years <- unique(as.integer(format(date_range, "%Y")))
  out <- as.Date(character(0))

  for (y in years) {
    if (category == "B1") {
      for (m in c(2, 5, 8, 11)) out <- c(out, last_bd_of_month(y, m))
    } else if (category == "B2") {
      for (m in c(3, 6, 9, 12)) out <- c(out, nth_bd_of_month(y, m, 2))
    } else if (category == "B3") {
      for (m in c(3, 6, 9, 12)) {
        out <- c(out, bd_shift(nth_weekday_of_month(y, m, 3, 5), -1))
      }
    } else if (category == "B4") {
      for (m in c(3, 6, 9, 12)) out <- c(out, nth_bd_of_month(y, m, 3))
    } else if (category == "C1") {
      for (m in 1:12) {
        pm <- prev_month(y, m)
        d <- as.Date(sprintf("%d-%02d-20", pm$y, pm$m))
        while (as.integer(format(d, "%u")) > 5) d <- d - 1
        out <- c(out, d)
      }
    } else if (category == "C2") {
      for (m in 1:12) {
        ry <- y
        rm <- m - 2
        while (rm <= 0) {
          rm <- rm + 12
          ry <- ry - 1
        }
        out <- c(out, last_bd_of_month(ry, rm))
      }
    } else if (category == "C3") {
      for (m in 1:12) {
        pm <- prev_month(y, m)
        out <- c(out, last_bd_of_month(pm$y, pm$m))
      }
    } else if (category == "C4") {
      for (m in 1:12) {
        pm <- prev_month(y, m)
        out <- c(out, bd_shift(last_bd_of_month(pm$y, pm$m), -3))
      }
    } else if (category == "C5") {
      for (m in 1:12) {
        pm <- prev_month(y, m)
        out <- c(out, nth_bd_of_month(pm$y, pm$m, 7))
      }
    } else if (category == "D1") {
      for (m in c(3, 5, 7, 9, 12)) out <- c(out, nth_bd_of_month(y, m, 5))
    } else if (category == "D2") {
      for (m in c(1, 3, 5, 7, 8, 9, 11)) {
        out <- c(out, nth_bd_of_month(y, m, 5))
      }
    } else if (category == "D3") {
      for (m in c(2, 4, 6, 8, 10, 12)) {
        out <- c(out, bd_shift(last_bd_of_month(y, m), -3))
      }
    } else if (category == "D4") {
      for (m in c(3, 5, 7, 10, 12)) {
        pm <- prev_month(y, m)
        out <- c(out, last_bd_of_month(pm$y, pm$m))
      }
    } else if (category == "E1") {
      for (m in c(2, 4, 6, 8, 10, 12)) {
        out <- c(out, bd_shift(last_bd_of_month(y, m), -5))
      }
    } else if (category == "E2") {
      for (m in c(3, 5, 7, 9, 12)) {
        out <- c(out, bd_shift(last_bd_of_month(y, m), -5))
      }
    } else if (category == "E3") {
      for (m in c(1, 4, 7, 10)) {
        out <- c(out, bd_shift(last_bd_of_month(y, m), -5))
      }
    }
  }

  out <- sort(unique(out))
  out[out >= min(date_range) & out <= max(date_range)]
}

roll_category <- c(
  TU = "B1", FV = "B1", TY = "B1", US = "B1",
  DU = "B2", OE = "B2", RX = "B2", UB = "B2",
  YM = "B3", XM = "B3",
  CN = "B4", JB = "B4", G  = "B4",
  CL = "C1", CO = "C2", HO = "C3", XB = "C3",
  NG = "C4", QS = "C5",
  C  = "D1", W  = "D1",
  S  = "D2", SM = "D2", BO = "D2",
  LC = "D3", LH = "D3",
  SB = "D4", KC = "D4", CC = "D4", CT = "D4",
  GC = "E1", SI = "E2", PL = "E3",
  LA = "F",  LP = "F",  LN = "F",  LX = "F"
)

BOND_TARGET_DURATION <- c(
  YM = 2,  TU = 2,  DU = 2,
  FV = 4,  OE = 4,
  XM = 7,  TY = 7,  RX = 7,  CN = 7,  JB = 7,  G = 7,
  US = 20, UB = 20
)


BOND_PROXY_DURATION <- c(
  YM = 3.0, TU = 1.9, DU = 1.9,
  FV = 4.5, OE = 4.5,
  XM = 8.0, TY = 7.5, RX = 8.0, CN = 8.0, JB = 8.0, G = 8.0,
  US = 17.5, UB = 19.0
)

bond_target_duration_years <- BOND_TARGET_DURATION
bond_duration_proxy_years <- BOND_PROXY_DURATION[names(bond_target_duration_years)]

bond_duration_column_candidates <- function(asset) {
  c(
    paste0(asset, "_Duration"),
    paste0(asset, "_DURATION"),
    paste0(asset, "_DUR"),
    paste0(asset, "Duration"),
    paste0(asset, "DUR")
  )
}


fill_na_after_first <- function(x, fill = 0) {
  finite_idx <- which(is.finite(x))
  if (length(finite_idx) == 0) return(x)
  start <- finite_idx[1]
  idx <- start:length(x)
  x[idx][!is.finite(x[idx])] <- fill
  x
}

read_fama_french_rf <- function(path = rf_file) {
  lines <- readLines(path, warn = FALSE)
  header_idx <- grep("^\\s*,\\s*Mkt-RF\\s*,\\s*SMB\\s*,\\s*HML\\s*,\\s*RF\\s*$",
                     lines)[1]
  data_idx <- grep("^\\s*[0-9]{8}\\s*,", lines)

  if (!is.finite(header_idx) || length(data_idx) == 0) {
    stop("Kunne ikke finde Fama-French RF-data i: ", path)
  }

  ff <- read.csv(
    text = paste(c(lines[header_idx], lines[data_idx]), collapse = "\n"),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )

  tibble(
    Date = as.Date(as.character(ff[[1]]), format = "%Y%m%d"),
    RF_daily = as.numeric(ff$RF) / 100
  ) %>%
    filter(!is.na(Date)) %>%
    arrange(Date)
}

fx_rate_column_map <- list(
  AUDUSD = c("BBSW1M Index  (R1)"),
  CADUSD = c("CDOR01 Index  (R3)", "CAONREPO Index  (L2)"),
  EURUSD = c("EUR001M Index  (R2)", "DM0001M Index  (R1)"),
  JPYUSD = c("JY0001M Index  (R4)", "MUTKCALM Index  (R1)"),
  NZDUSD = c("NDBB1M CMPN Curncy  (L4)"),
  NOKUSD = c("NIBOR1M Index  (R1)"),
  SEKUSD = c("STIB1M Index  (R1)"),
  CHFUSD = c("SF0001M Index  (R1)", "SSARON Index  (L1)"),
  GBPUSD = c("BP0001M Index  (R1)", "SONIO/N Index  (L3)")
)

fx_discontinuation_dates <- c(
  CADUSD = "2024-06-28",
  JPYUSD = "2022-12-30",
  CHFUSD = "2021-12-31",
  GBPUSD = "2023-03-31"
)

summarise_fx_rate_columns <- function(raw_fx) {
  bind_rows(lapply(setdiff(names(raw_fx), "Date"), function(nm) {
    x <- suppressWarnings(as.numeric(raw_fx[[nm]]))
    ok <- is.finite(x)
    tibble(
      rate_column = nm,
      n_observations = sum(ok),
      first_date = if (any(ok)) as.character(min(raw_fx$Date[ok])) else NA_character_,
      last_date = if (any(ok)) as.character(max(raw_fx$Date[ok])) else NA_character_,
      min_rate_pct = if (any(ok)) min(x[ok]) else NA_real_,
      max_rate_pct = if (any(ok)) max(x[ok]) else NA_real_
    )
  }))
}

locf_numeric <- function(x) {
  last <- NA_real_
  for (i in seq_along(x)) {
    if (is.finite(x[i])) {
      last <- x[i]
    } else if (is.finite(last)) {
      x[i] <- last
    }
  }
  x
}

splice_fx_rate_columns <- function(raw_fx, currency, cols) {
  cols <- cols[cols %in% names(raw_fx)]
  if (length(cols) == 0L) {
    return(list(
      values = rep(NA_real_, nrow(raw_fx)),
      diagnostics = tibble(
        currency = currency,
        rate_column = NA_character_,
        role = "missing",
        lookback_start = NA_character_,
        lookback_end = NA_character_,
        overlap_days = 0L,
        term_premium_adjustment_pct = NA_real_,
        n_days_used = 0L,
        n_locf_filled = 0L
      )
    ))
  }

  ref_col <- cols[1]
  ref <- suppressWarnings(as.numeric(raw_fx[[ref_col]]))
  out <- ref
  out_before_locf <- out

  diagnostics <- list(tibble(
    currency = currency,
    rate_column = ref_col,
    role = "primary",
    lookback_start = NA_character_,
    lookback_end = NA_character_,
    overlap_days = NA_integer_,
    term_premium_adjustment_pct = 0,
    n_days_used = sum(is.finite(ref)),
    n_locf_filled = NA_integer_
  ))

  if (length(cols) > 1L) {
    for (nm in cols[-1]) {
      candidate <- suppressWarnings(as.numeric(raw_fx[[nm]]))

      if (currency %in% names(fx_discontinuation_dates)) {
        disc_date <- as.Date(fx_discontinuation_dates[[currency]])
        lookback_start <- disc_date %m-% years(fx_term_premium_lookback_years)
        overlap <- raw_fx$Date >= lookback_start &
          raw_fx$Date <= disc_date &
          is.finite(ref) &
          is.finite(candidate)
        role <- "overnight_fallback_option_b_5y_pre_discontinuation"
      } else {
        disc_date <- NA
        lookback_start <- NA
        overlap <- is.finite(ref) & is.finite(candidate)
        role <- "term_rate_fallback_no_adjustment"
      }

      overlap_days <- sum(overlap)
      adj <- if (currency %in% names(fx_discontinuation_dates) && overlap_days > 0L) {
        mean(ref[overlap] - candidate[overlap], na.rm = TRUE)
      } else {
        0
      }
      adjusted_candidate <- candidate + adj
      use <- !is.finite(out) & is.finite(adjusted_candidate)
      out[use] <- adjusted_candidate[use]

      diagnostics[[length(diagnostics) + 1L]] <- tibble(
        currency = currency,
        rate_column = nm,
        role = role,
        lookback_start = if (is.na(lookback_start)) NA_character_ else as.character(lookback_start),
        lookback_end = if (is.na(disc_date)) NA_character_ else as.character(disc_date),
        overlap_days = overlap_days,
        term_premium_adjustment_pct = adj,
        n_days_used = sum(use),
        n_locf_filled = NA_integer_
      )
    }
  }

  out_before_locf <- out
  out <- locf_numeric(out)
  n_locf <- sum(!is.finite(out_before_locf) & is.finite(out))
  diagnostics <- bind_rows(diagnostics)
  diagnostics$n_locf_filled[1] <- n_locf

  list(values = out, diagnostics = bind_rows(diagnostics))
}

read_fx_interest_rates <- function(path = fx_rate_file,
                                   sheet = fx_rate_sheet) {
  if (!use_fx_interest_rate_carry && !use_local_rf_for_equity) {
    return(list(
      rates = tibble(Date = as.Date(character(0))),
      splice_diagnostics = tibble(),
      column_coverage = tibble()
    ))
  }
  if (!file.exists(path)) {
    warning("DATA FX-filen findes ikke: ", path,
            ". FX beregnes derfor som rene spotafkast.")
    return(list(
      rates = tibble(Date = as.Date(character(0))),
      splice_diagnostics = tibble(),
      column_coverage = tibble()
    ))
  }

  raw_fx <- read_excel(path, sheet = sheet, guess_max = excel_guess_max) %>%
    mutate(Date = as.Date(Date)) %>%
    arrange(Date)

  # DATA FX ligger med nyeste dato foerst i Excel. arrange(Date) vender den
  # til stigende tid, saa laggede renter ikke bruger fremtidig information.
  column_coverage <- summarise_fx_rate_columns(raw_fx)
  out <- tibble(Date = raw_fx$Date)
  splice_diagnostics <- list()
  for (ccy in names(fx_rate_column_map)) {
    spliced <- splice_fx_rate_columns(raw_fx, ccy, fx_rate_column_map[[ccy]])
    out[[ccy]] <- spliced$values
    splice_diagnostics[[ccy]] <- spliced$diagnostics
  }

  splice_diagnostics <- bind_rows(splice_diagnostics)
  term_premiums <- splice_diagnostics %>%
    filter(grepl("option_b", role)) %>%
    select(currency, term_premium_adjustment_pct)
  attr(out, "term_premium_adjustments") <- list(
    adjustments_pct = setNames(term_premiums$term_premium_adjustment_pct,
                               term_premiums$currency),
    lookback_years = fx_term_premium_lookback_years,
    discontinuation_dates = as.list(as.Date(fx_discontinuation_dates))
  )

  list(
    rates = out,
    splice_diagnostics = splice_diagnostics,
    column_coverage = column_coverage
  )
}

align_rf_to_dates <- function(dates, rf_daily,
                              carry_beyond_end = carry_forward_us_rf) {
  rf_daily <- rf_daily %>% arrange(Date)
  idx <- findInterval(dates, rf_daily$Date)
  rf_end <- max(rf_daily$Date, na.rm = TRUE)

  rf_used <- rep(NA_real_, length(dates))
  use_idx <- idx > 0 & (carry_beyond_end | dates <= rf_end)
  rf_used[use_idx] <- rf_daily$RF_daily[idx[use_idx]]

  tibble(
    Date = dates,
    RF_daily = rf_used,
    has_RF = is.finite(rf_used),
    RF_exact_date = dates %in% rf_daily$Date,
    RF_carried_forward = is.finite(rf_used) & !(dates %in% rf_daily$Date),
    RF_carried_beyond_end = is.finite(rf_used) & dates > rf_end
  )
}

align_fx_rates_to_dates <- function(dates, fx_rates) {
  out <- tibble(Date = dates)
  if (nrow(fx_rates) == 0L) {
    for (nm in fx) out[[nm]] <- NA_real_
    return(out)
  }

  fx_rates <- fx_rates %>% arrange(Date)
  for (nm in fx) {
    vals <- if (nm %in% names(fx_rates)) fx_rates[[nm]] else rep(NA_real_, nrow(fx_rates))
    ok <- is.finite(vals) & !is.na(fx_rates$Date)
    aligned <- rep(NA_real_, length(dates))
    if (any(ok)) {
      rate_dates <- fx_rates$Date[ok]
      rate_vals <- vals[ok]
      idx <- findInterval(dates, rate_dates)
      use <- idx > 0
      aligned[use] <- rate_vals[idx[use]]
    }
    out[[nm]] <- aligned
  }
  out
}

compute_fx_excess_returns <- function(raw,
                                      rf_aligned,
                                      fx_rates,
                                      ppy = periods_per_year) {
  spot_ret <- raw %>%
    select(Date, all_of(fx)) %>%
    mutate(across(-Date, ~ as.numeric(.x) / dplyr::lag(as.numeric(.x)) - 1))

  aligned_rates <- align_fx_rates_to_dates(spot_ret$Date, fx_rates)
  out <- spot_ret
  diagnostics <- lapply(fx, function(nm) {
    foreign_rate_pct <- aligned_rates[[nm]]
    foreign_daily_lag <- dplyr::lag(foreign_rate_pct / 100 / ppy)
    usd_daily_lag <- dplyr::lag(rf_aligned$RF_daily)
    spot <- spot_ret[[nm]]

    if (use_fx_interest_rate_carry && nrow(fx_rates) > 0L) {
      out[[nm]] <<- spot + foreign_daily_lag - usd_daily_lag
      out[[nm]][!is.finite(out[[nm]])] <<- NA_real_
    }

    ok_rate <- is.finite(foreign_rate_pct)
    ok_ret <- is.finite(out[[nm]])
    tibble(
      currency = nm,
      rate_columns = paste(fx_rate_column_map[[nm]], collapse = " | "),
      first_rate_date = if (any(ok_rate)) as.character(min(aligned_rates$Date[ok_rate])) else NA_character_,
      last_rate_date = if (any(ok_rate)) as.character(max(aligned_rates$Date[ok_rate])) else NA_character_,
      n_fx_returns = sum(ok_ret),
      first_fx_return_date = if (any(ok_ret)) as.character(min(out$Date[ok_ret])) else NA_character_,
      last_fx_return_date = if (any(ok_ret)) as.character(max(out$Date[ok_ret])) else NA_character_,
      method = if (use_fx_interest_rate_carry && nrow(fx_rates) > 0L) {
        paste0("spot return + lagged Option B IBOR differential vs USD RF, /", ppy)
      } else {
        "spot return only"
      }
    )
  })

  list(
    returns = out,
    diagnostics = bind_rows(diagnostics),
    aligned_rates = aligned_rates
  )
}

apply_equity_cip_hedged_adjustment <- function(raw,
                                               rf_aligned,
                                               fx_rates,
                                               ppy = periods_per_year) {
  out <- tibble(Date = raw$Date)
  local_rates <- align_fx_rates_to_dates(raw$Date, fx_rates)

  diagnostics <- lapply(equities[equities %in% names(raw)], function(asset) {
    rf_key <- unname(equity_rf_currency_map[[asset]])
    if (length(rf_key) == 0L || is.na(rf_key)) rf_key <- NA_character_

    px <- as.numeric(raw[[asset]])
    local_ret <- px / dplyr::lag(px) - 1

    if (identical(rf_key, "USD")) {
      rf_vec <- rf_aligned$RF_daily
      rf_source <- "US RF (Fama-French daily)"
      local_rate_pct <- rep(NA_real_, length(local_ret))
    } else if (!is.na(rf_key) && rf_key %in% names(local_rates)) {
      local_rate_pct <- local_rates[[rf_key]]
      rf_vec <- dplyr::lag(local_rate_pct / 100 / ppy)
      rf_source <- paste0("local RF from DATA FX: ", rf_key)
    } else {
      rf_vec <- rep(NA_real_, length(local_ret))
      rf_source <- paste0("missing local RF mapping: ", rf_key)
      local_rate_pct <- rep(NA_real_, length(local_ret))
    }

    out[[asset]] <<- ifelse(
      is.finite(local_ret) & is.finite(rf_vec),
      local_ret - rf_vec,
      NA_real_
    )

    missing_rf <- is.finite(local_ret) & !is.finite(rf_vec)
    rf_start <- if (any(is.finite(rf_vec))) {
      min(raw$Date[is.finite(rf_vec)], na.rm = TRUE)
    } else {
      as.Date(NA)
    }
    missing_after_rf_start <- if (is.na(rf_start)) {
      missing_rf
    } else {
      missing_rf & raw$Date > rf_start
    }

    tibble(
      asset = asset,
      rf_key = rf_key,
      rf_source = rf_source,
      n_local_returns = sum(is.finite(local_ret)),
      n_local_rf_observations = sum(is.finite(local_rate_pct)),
      n_missing_rf_on_return_days = sum(missing_rf),
      n_missing_rf_after_rf_start = sum(missing_after_rf_start),
      n_returns_after_rf = sum(is.finite(out[[asset]]))
    )
  })

  diagnostics <- bind_rows(diagnostics)
  n_missing_rf <- sum(diagnostics$n_missing_rf_after_rf_start, na.rm = TRUE)
  if (n_missing_rf > 0L) {
    warning(
      "Equity CIP-hedge RF mangler efter RF-seriestart for ", n_missing_rf,
      " equity return-observationer. De saettes til NA."
    )
  }

  list(
    returns = out,
    diagnostics = diagnostics
  )
}

compute_futures_returns <- function(df, name, col1, col2,
                                    category = roll_category[[name]]) {
  p1 <- if (col1 %in% names(df)) {
    as.numeric(df[[col1]])
  } else {
    rep(NA_real_, nrow(df))
  }
  p2 <- if (col2 %in% names(df)) {
    as.numeric(df[[col2]])
  } else {
    rep(NA_real_, nrow(df))
  }
  p1_lag <- dplyr::lag(p1)
  p2_lag <- dplyr::lag(p2)

  raw_ret <- p1 / p1_lag - 1
  roll_ret <- p1 / p2_lag - 1

  roll_dates <- if (is.null(category) || is.na(category) || category == "F") {
    as.Date(character(0))
  } else {
    build_roll_calendar(category, df$Date)
  }
  is_roll_calendar <- df$Date %in% roll_dates
  is_roll <- is_roll_calendar & is.finite(roll_ret)
  is_roll[!is.finite(is_roll)] <- FALSE

  ret <- ifelse(is_roll, roll_ret, raw_ret)
  ret[!is.finite(ret)] <- NA_real_

  tibble(
    Date = df$Date,
    !!name := ret,
    !!paste0(name, "_roll") := is_roll
  )
}

apply_bond_duration_scaling <- function(futures_ret, raw) {
  diagnostics <- lapply(names(bond_target_duration_years), function(asset) {
    target <- unname(bond_target_duration_years[[asset]])
    proxy <- unname(bond_duration_proxy_years[[asset]])
    candidates <- bond_duration_column_candidates(asset)
    dur_col <- candidates[candidates %in% names(raw)][1]

    if (!use_bond_duration_scaling || !(asset %in% names(futures_ret))) {
      return(tibble(
        asset = asset,
        target_duration = target,
        scaling_mode = "not applied",
        duration_column = NA_character_,
        proxy_duration = proxy,
        static_scale = NA_real_,
        n_scaled_days = 0L
      ))
    }

    if (!is.na(dur_col)) {
      dur <- as.numeric(raw[[dur_col]])
      scale_vec <- target / dplyr::lag(dur)
      scale_vec[!is.finite(scale_vec) | scale_vec <= 0] <- NA_real_
      ok <- is.finite(futures_ret[[asset]]) & is.finite(scale_vec)
      futures_ret[[asset]][ok] <- futures_ret[[asset]][ok] * scale_vec[ok]
      futures_ret[[asset]][is.finite(futures_ret[[asset]]) & !is.finite(scale_vec)] <- NA_real_

      return(tibble(
        asset = asset,
        target_duration = target,
        scaling_mode = "daily duration column",
        duration_column = dur_col,
        proxy_duration = NA_real_,
        static_scale = NA_real_,
        n_scaled_days = sum(ok)
      ))
    }

    if (!is.finite(proxy) || proxy <= 0) {
      return(tibble(
        asset = asset,
        target_duration = target,
        scaling_mode = "missing duration input",
        duration_column = NA_character_,
        proxy_duration = proxy,
        static_scale = NA_real_,
        n_scaled_days = 0L
      ))
    }

    scale <- target / proxy
    ok <- is.finite(futures_ret[[asset]])
    futures_ret[[asset]][ok] <- futures_ret[[asset]][ok] * scale

    tibble(
      asset = asset,
      target_duration = target,
      scaling_mode = "static proxy duration",
      duration_column = NA_character_,
      proxy_duration = proxy,
      static_scale = scale,
      n_scaled_days = sum(ok)
    )
  })

  list(
    returns = futures_ret,
    diagnostics = bind_rows(diagnostics)
  )
}

prepare_daily_returns <- function(data = NULL,
                                  path = input_file,
                                  sheet = input_sheet,
                                  rf_path = rf_file,
                                  sample_start_date = analysis_start_date,
                                  fill_missing_after_start =
                                    fill_missing_returns_after_start) {
  raw_prices <- get0("raw_prices",
                     envir = .GlobalEnv,
                     inherits = TRUE,
                     ifnotfound = NULL)
  imported_data <- get0("Data_Prices_samlet",
                        envir = .GlobalEnv,
                        inherits = TRUE,
                        ifnotfound = NULL)
  raw <- if (!is.null(data)) {
    message("Bruger datasaet givet til prepare_daily_returns(data = ...).")
    data
  } else if (!is.null(raw_prices)) {
    message("Bruger importeret R-objekt: raw_prices.")
    raw_prices
  } else if (!is.null(imported_data)) {
    message("Bruger importeret R-objekt: Data_Prices_samlet.")
    imported_data
  } else {
    message("Data_Prices_samlet/raw_prices findes ikke i R. Laeser Excel-fil: ",
            path)
    read_excel(path, sheet = sheet, guess_max = excel_guess_max)
  }

  expected_price_cols <- unique(c(unlist(futures_pairs), equities, fx))
  logical_price_cols <- intersect(
    expected_price_cols,
    names(raw)[vapply(raw, is.logical, logical(1))]
  )
  if (length(logical_price_cols) > 0 && file.exists(path)) {
    message("Importerede data har logical TRUE/FALSE i priskolonner: ",
            paste(head(logical_price_cols, 8), collapse = ", "),
            if (length(logical_price_cols) > 8) ", ..." else "",
            ". Genindlaeser Excel med guess_max = ", excel_guess_max, ".")
    raw <- read_excel(path, sheet = sheet, guess_max = excel_guess_max)
  }

  raw <- raw %>%
    mutate(Date = as.Date(Date)) %>%
    arrange(Date)

  if (!is.null(sample_start_date)) {
    sample_start_date <- as.Date(sample_start_date)
    raw <- raw %>% filter(Date >= sample_start_date)
  }

  rf_daily <- read_fama_french_rf(rf_path)
  rf_aligned_raw_dates <- align_rf_to_dates(raw$Date, rf_daily)
  fx_rate_obj <- read_fx_interest_rates()
  fx_rates <- fx_rate_obj$rates

  futures_returns <- imap(
    futures_pairs,
    ~ compute_futures_returns(raw, .y, .x[1], .x[2],
                              category = roll_category[[.y]])
  ) %>%
    reduce(full_join, by = "Date")

  roll_flags <- futures_returns %>%
    select(Date, ends_with("_roll"))

  futures_ret <- futures_returns %>%
    select(Date, !ends_with("_roll"))

  bond_duration_scaled <- apply_bond_duration_scaling(futures_ret, raw)
  futures_ret <- bond_duration_scaled$returns

  equity_cip_hedged <- apply_equity_cip_hedged_adjustment(
    raw = raw,
    rf_aligned = rf_aligned_raw_dates,
    fx_rates = fx_rates
  )
  equity_ret <- equity_cip_hedged$returns

  fx_ret_obj <- compute_fx_excess_returns(
    raw = raw,
    rf_aligned = rf_aligned_raw_dates,
    fx_rates = fx_rates
  )
  fx_ret <- fx_ret_obj$returns

  daily_returns <- futures_ret %>%
    full_join(equity_ret, by = "Date") %>%
    full_join(fx_ret, by = "Date") %>%
    arrange(Date)

  ret_cols <- setdiff(names(daily_returns), "Date")
  daily_returns <- daily_returns %>%
    mutate(across(all_of(ret_cols), ~ ifelse(is.finite(.x), .x, NA_real_)))

  rf_aligned <- align_rf_to_dates(daily_returns$Date, rf_daily)

  if (fill_missing_after_start) {
    daily_returns <- daily_returns %>%
      mutate(across(all_of(ret_cols), fill_na_after_first))
  }

  asset_availability <- tibble(
    asset = ret_cols,
    first_return_date = map_chr(ret_cols, function(nm) {
      idx <- which(is.finite(daily_returns[[nm]]))
      if (length(idx) == 0) NA_character_ else as.character(daily_returns$Date[idx[1]])
    }),
    n_returns = map_int(ret_cols, ~ sum(is.finite(daily_returns[[.x]])))
  )

  list(
    returns_df = daily_returns,
    rf_daily = rf_daily,
    rf_aligned = rf_aligned,
    rf_adjusted_assets = intersect(equities, ret_cols),
    equity_cip_hedge = equity_cip_hedged$diagnostics,
    equity_rf_adjustment = equity_cip_hedged$diagnostics,
    fx_interest_rate_coverage = fx_ret_obj$diagnostics,
    fx_interest_rate_splice = fx_rate_obj$splice_diagnostics,
    fx_interest_rate_column_coverage = fx_rate_obj$column_coverage,
    fx_interest_rates_aligned = fx_ret_obj$aligned_rates,
    bond_duration_scaling = bond_duration_scaled$diagnostics,
    roll_flags = roll_flags,
    analysis_start_date = if (is.null(sample_start_date)) NA_Date_ else sample_start_date,
    asset_availability = asset_availability
  )
}


# 3. Funktioner
monthly_compound_returns <- function(x, dates) {
  ok <- is.finite(x) & !is.na(dates)
  if (!any(ok)) return(numeric(0))

  month_key <- format(as.Date(dates[ok]), "%Y-%m")
  as.numeric(tapply(x[ok], month_key, function(r) prod(1 + r) - 1))
}

ann_sharpe_monthly <- function(x, dates) {
  r_monthly <- monthly_compound_returns(x, dates)
  r_monthly <- r_monthly[is.finite(r_monthly)]
  if (length(r_monthly) < months_per_year || sd(r_monthly) < 1e-12) {
    return(NA_real_)
  }
  sqrt(months_per_year) * mean(r_monthly) / sd(r_monthly)
}

ann_return <- function(x, periods_per_year = 252L) {
  x <- x[is.finite(x)]
  if (length(x) == 0L) return(NA_real_)
  prod(1 + x)^(periods_per_year / length(x)) - 1
}

ann_vol <- function(x, periods_per_year = 252L) {
  x <- x[is.finite(x)]
  if (length(x) < 2L || sd(x) < 1e-12) return(NA_real_)
  sd(x) * sqrt(periods_per_year)
}

ann_ir_monthly <- function(x, benchmark, dates) {
  ok <- is.finite(x) & is.finite(benchmark) & !is.na(dates)
  if (!any(ok)) return(NA_real_)

  month_key <- format(as.Date(dates[ok]), "%Y-%m")
  x_monthly <- as.numeric(tapply(x[ok], month_key, function(r) prod(1 + r) - 1))
  b_monthly <- as.numeric(tapply(benchmark[ok], month_key, function(r) prod(1 + r) - 1))

  ok_monthly <- is.finite(x_monthly) & is.finite(b_monthly)
  if (sum(ok_monthly) < months_per_year) return(NA_real_)

  active <- x_monthly[ok_monthly] - b_monthly[ok_monthly]
  if (sd(active) < 1e-12) return(NA_real_)
  sqrt(months_per_year) * mean(active) / sd(active)
}

make_psd <- function(M, eps = 1e-8) {
  M <- (M + t(M)) / 2
  if (nrow(M) == 1L) return(matrix(max(M[1, 1], eps), 1, 1))
  e <- eigen(M, symmetric = TRUE)
  vals <- pmax(e$values, eps)
  out <- e$vectors %*% diag(vals, nrow = length(vals)) %*% t(e$vectors)
  (out + t(out)) / 2
}

cov_to_corr <- function(Sigma) {
  s <- sqrt(pmax(diag(Sigma), 1e-12))
  C <- Sigma / tcrossprod(s)
  C[!is.finite(C)] <- 0
  diag(C) <- 1
  (C + t(C)) / 2
}

make_corr_psd <- function(C, eps = 1e-8) {
  cov_to_corr(make_psd(cov_to_corr(C), eps = eps))
}

cov_from_sd_corr <- function(sd_vec, C) {
  C * tcrossprod(sd_vec)
}

safe_solve <- function(A, b, ridge = 1e-7) {
  A <- (A + t(A)) / 2

  chol_ok <- tryCatch({
    chol(A)
    TRUE
  }, error = function(e) FALSE)
  if (chol_ok) {
    out <- tryCatch(solve(A, b), error = function(e) NULL)
    if (!is.null(out) && all(is.finite(out))) return(as.numeric(out))
  }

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

shrink_corr <- function(C, w) {
  out <- (1 - w) * C
  diag(out) <- 1
  (out + t(out)) / 2
}

ewma_weights <- function(n, com) {
  lambda <- com / (com + 1)
  (1 - lambda) * lambda^((n - 1):0)
}

ewma_vol_daily <- function(R_window, com = com_vol) {
  R_window <- as.matrix(R_window)
  n <- nrow(R_window)
  w <- ewma_weights(n, com)

  mu <- colSums(sweep(R_window, 1, w, "*"))
  R_centered <- sweep(R_window, 2, mu, "-")
  ewma_var <- colSums(sweep(R_centered^2, 1, w, "*"))
  sqrt(pmax(ewma_var, 1e-12))
}

overlapping_3day_returns <- function(R_window) {
  if (nrow(R_window) < 3L) {
    return(matrix(NA_real_, 0, ncol(R_window),
                  dimnames = list(NULL, colnames(R_window))))
  }
  out <- R_window[3:nrow(R_window), , drop = FALSE] +
    R_window[2:(nrow(R_window) - 1L), , drop = FALSE] +
    R_window[1:(nrow(R_window) - 2L), , drop = FALSE]
  colnames(out) <- colnames(R_window)
  out
}

ewma_corr_3day <- function(R_window, com = com_corr) {
  if (ncol(R_window) == 1L) return(matrix(1, 1, 1))
  R3 <- overlapping_3day_returns(R_window)
  R3 <- R3[complete.cases(R3), , drop = FALSE]
  if (nrow(R3) < 10L) return(diag(ncol(R_window)))
  n <- nrow(R3)
  w <- ewma_weights(n, com)

  mu <- colSums(sweep(R3, 1, w, "*"))
  R3_centered <- sweep(R3, 2, mu, "-")
  Sigma3 <- crossprod(sweep(R3_centered, 1, sqrt(w), "*"))
  make_corr_psd(Sigma3)
}

gerber_corr <- function(R_window, threshold = gerber_threshold) {
  R_window <- as.matrix(R_window)
  if (ncol(R_window) == 1L) return(matrix(1, 1, 1))
  R_window <- R_window[complete.cases(R_window), , drop = FALSE]
  if (nrow(R_window) < min_risk_complete_case_days) {
    return(diag(ncol(R_window)))
  }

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
  colnames(G) <- colnames(R_window)
  rownames(G) <- colnames(R_window)
  make_corr_psd(G)
}

make_month_end_idx <- function(dates) {
  ym <- format(dates, "%Y-%m")
  as.integer(tapply(seq_along(dates), ym, max))
}

sign_signal <- function(x) ifelse(x >= 0, 1, -1)

apply_gross_leverage_cap <- function(w,
                                     cap = max_gross_leverage,
                                     enabled = use_gross_leverage_cap) {
  w <- as.numeric(w)
  if (!enabled || !is.finite(cap) || cap <= 0 || any(!is.finite(w))) {
    return(w)
  }

  gross <- sum(abs(w))
  if (is.finite(gross) && gross > cap && gross > 1e-12) {
    w <- w * (cap / gross)
  }
  w
}

active_assets_at <- function(R, t0,
                             min_history_days = min_asset_history_days,
                             signal_lookback_days = mom_lookback_days,
                             history_coverage = min_asset_history_coverage,
                             signal_coverage = min_signal_coverage) {
  if (t0 < max(min_history_days, signal_lookback_days)) return(character(0))

  hist_start <- t0 - min_history_days + 1L
  mom_start <- t0 - signal_lookback_days + 1L

  n_hist <- colSums(is.finite(R[hist_start:t0, , drop = FALSE]))
  n_mom <- colSums(is.finite(R[mom_start:t0, , drop = FALSE]))
  min_hist_obs <- ceiling(min_history_days * history_coverage)
  min_mom_obs <- ceiling(signal_lookback_days * signal_coverage)

  names(which(n_hist >= min_hist_obs & n_mom >= min_mom_obs))
}

risk_model_inputs <- function(R_hist,
                              model = c("Global 1", "Global 2", "Global 3")) {
  model <- match.arg(model)
  R_risk <- R_hist
  R_risk <- R_risk[complete.cases(R_risk), , drop = FALSE]

  if (nrow(R_risk) < min_risk_complete_case_days) {
    stop("For lidt komplet historik til risikomodel.")
  }

  if (identical(model, "Global 3")) {
    sd_hat <- ewma_vol_daily(R_risk, com = com_vol) *
      sqrt(periods_per_year / months_per_year)
    R3 <- overlapping_3day_returns(R_risk)
    C_model <- gerber_corr(R3, threshold = gerber_threshold)

    return(list(sd = pmax(sd_hat, 1e-8), Corr = C_model))
  }

  sd_hat <- ewma_vol_daily(R_risk, com = com_vol) *
    sqrt(periods_per_year / months_per_year)
  C_raw <- ewma_corr_3day(R_risk, com = com_corr)

  C_model <- switch(
    model,
    "Global 1" = C_raw,
    "Global 2" = shrink_corr(C_raw, global2_corr_shrink)
  )

  list(sd = pmax(sd_hat, 1e-8), Corr = C_model)
}

epo_weights <- function(sd_hat, Corr_base, signal, w, gamma) {
  C_w <- shrink_corr(Corr_base, w)
  Sigma_w <- cov_from_sd_corr(sd_hat, C_w)
  as.numeric((1 / gamma) * safe_solve(Sigma_w, signal))
}

anchored_epo_weights <- function(sd_hat, Corr_base, signal, w) {
  n <- length(sd_hat)
  anchor <- rep(1 / n, n)

  C_w <- shrink_corr(Corr_base, w)
  Sigma_w <- cov_from_sd_corr(sd_hat, C_w)
  Sigma_base <- cov_from_sd_corr(sd_hat, Corr_base)
  V <- diag(sd_hat^2, nrow = n)

  solved <- safe_solve(Sigma_w, signal)
  anchor_vol <- sqrt(as.numeric(t(anchor) %*% Sigma_base %*% anchor))
  solved_vol <- sqrt(as.numeric(t(solved) %*% Sigma_base %*% solved))
  scale <- if (is.finite(solved_vol) && solved_vol > 1e-12) {
    anchor_vol / solved_vol
  } else {
    1
  }

  inner <- as.numeric((1 - w) * scale * signal + w * (V %*% anchor))
  as.numeric(safe_solve(Sigma_w, inner))
}

portfolio_weights_one_date <- function(R, t0, active_assets,
                                       sample_name,
                                       w_epo = NULL,
                                       signal_returns = NULL) {
  R_hist <- R[1:t0, active_assets, drop = FALSE]
  n <- length(active_assets)
  gamma_t <- paper_gamma(n)

  risk_standard <- risk_model_inputs(R_hist, "Global 1")
  sd_standard <- risk_standard$sd

  risk_epo <- risk_model_inputs(R_hist, sample_name)
  sd_hat <- risk_epo$sd
  Corr_base <- risk_epo$Corr

  trailing <- if (is.null(signal_returns)) {
    apply(
      R[(t0 - mom_lookback_days + 1L):t0, active_assets, drop = FALSE],
      2,
      function(r) {
        r <- r[is.finite(r)]
        if (length(r) == 0L) return(NA_real_)
        prod(1 + r) - 1
      }
    )
  } else {
    as.numeric(signal_returns[active_assets])
  }
  sgn <- sign_signal(trailing)
  signal <- signal_scale * sd_hat * sgn

  w_1n <- rep(1 / n, n)
  w_1sig <- (1 / sd_standard) / sum(1 / sd_standard)
  w_tsmom_notional <- sgn / n
  w_tsmom_vol <- (signal_scale / gamma_t) * sgn / sd_standard

  out <- list(
    `Long only: 1/N` = w_1n,
    `Long only: 1/sigma` = w_1sig,
    `TSMOM: equal notional weight` = w_tsmom_notional,
    `TSMOM: equal volatility weight` = w_tsmom_vol
  )

  if (!is.null(w_epo)) {
    out[["Optimized"]] <- epo_weights(sd_hat, Corr_base, signal, w_epo, gamma_t)
    out[["Anchored Optimized"]] <- anchored_epo_weights(
      sd_hat, Corr_base, signal, w_epo
    )
  }

  out
}

oracle_signal_returns_at <- function(R, rebal_dates, k, active_assets,
                                     t0, hold_end) {
  if (k <= 11L || hold_end <= t0) {
    return(setNames(rep(NA_real_, length(active_assets)), active_assets))
  }

  past_idx <- (rebal_dates[k - 11L] + 1L):t0
  future_idx <- (t0 + 1L):hold_end
  signal_idx <- c(past_idx, future_idx)

  out <- apply(R[signal_idx, active_assets, drop = FALSE], 2, function(r) {
    r <- r[is.finite(r)]
    if (length(r) == 0L) return(NA_real_)
    prod(1 + r) - 1
  })
  setNames(as.numeric(out), active_assets)
}

# 4. Backtest
backtest_fixed_w_daily <- function(R, dates,
                                   sample_name = c("Global 1", "Global 2",
                                                   "Global 3")) {
  sample_name <- match.arg(sample_name)
  Tn <- nrow(R)
  month_end_idx <- make_month_end_idx(dates)
  rebal_dates <- month_end_idx[month_end_idx < Tn]
  rebal_dates <- rebal_dates[seq(1, length(rebal_dates),
                                 by = rebalance_every_months)]

  strat_names <- c(
    "Long only: 1/N",
    "Long only: 1/sigma",
    "TSMOM: equal notional weight",
    "TSMOM: equal volatility weight",
    paste0("EPO fixed w = ", w_grid_all),
    paste0("Anchored EPO fixed w = ", w_grid_all),
    "Oracle MVO",
    paste0("Oracle EPO fixed w = ", w_grid_all),
    paste0("Oracle Anchored EPO fixed w = ", w_grid_all)
  )

  ret_mat <- matrix(NA_real_, nrow = Tn, ncol = length(strat_names),
                    dimnames = list(NULL, strat_names))
  turnover_mat <- matrix(NA_real_, nrow = Tn, ncol = length(strat_names),
                         dimnames = list(NULL, strat_names))
  gross_leverage_mat <- matrix(NA_real_, nrow = Tn, ncol = length(strat_names),
                               dimnames = list(NULL, strat_names))
  active_log <- list()
  weight_history <- vector("list", length(rebal_dates))
  prev_drifted_weights <- setNames(vector("list", length(strat_names)),
                                   strat_names)

  for (k in seq_along(rebal_dates)) {
    t0 <- rebal_dates[k]
    hold_end <- if (k < length(rebal_dates)) rebal_dates[k + 1L] else Tn
    active_assets <- active_assets_at(R, t0)

    if (length(active_assets) < 2L) next

    bench_weights <- tryCatch(
      portfolio_weights_one_date(
        R = R,
        t0 = t0,
        active_assets = active_assets,
        sample_name = sample_name,
        w_epo = NULL
      ),
      error = function(e) NULL
    )
    if (is.null(bench_weights)) next

    active_log[[length(active_log) + 1L]] <- tibble(
      Date = dates[t0],
      sample = sample_name,
      n_assets = length(active_assets),
      assets = paste(active_assets, collapse = ",")
    )

    fixed_w_weight_pairs <- lapply(w_grid_all, function(w) {
      weights_w <- portfolio_weights_one_date(
        R = R,
        t0 = t0,
        active_assets = active_assets,
        sample_name = sample_name,
        w_epo = w
      )
      list(
        simple = weights_w[["Optimized"]],
        anchored = weights_w[["Anchored Optimized"]]
      )
    })

    fixed_w_weights <- c(
      setNames(
        lapply(fixed_w_weight_pairs, `[[`, "simple"),
        paste0("EPO fixed w = ", w_grid_all)
      ),
      setNames(
        lapply(fixed_w_weight_pairs, `[[`, "anchored"),
        paste0("Anchored EPO fixed w = ", w_grid_all)
      )
    )

    oracle_signal_returns <- oracle_signal_returns_at(
      R = R,
      rebal_dates = rebal_dates,
      k = k,
      active_assets = active_assets,
      t0 = t0,
      hold_end = hold_end
    )

    oracle_weight_pairs <- lapply(w_grid_all, function(w) {
      weights_w <- portfolio_weights_one_date(
        R = R,
        t0 = t0,
        active_assets = active_assets,
        sample_name = sample_name,
        w_epo = w,
        signal_returns = oracle_signal_returns
      )
      list(
        simple = weights_w[["Optimized"]],
        anchored = weights_w[["Anchored Optimized"]]
      )
    })

    oracle_weights_w0 <- portfolio_weights_one_date(
      R = R,
      t0 = t0,
      active_assets = active_assets,
      sample_name = sample_name,
      w_epo = 0,
      signal_returns = oracle_signal_returns
    )

    oracle_weights <- c(
      list(`Oracle MVO` = oracle_weights_w0[["Optimized"]]),
      setNames(
        lapply(oracle_weight_pairs, `[[`, "simple"),
        paste0("Oracle EPO fixed w = ", w_grid_all)
      ),
      setNames(
        lapply(oracle_weight_pairs, `[[`, "anchored"),
        paste0("Oracle Anchored EPO fixed w = ", w_grid_all)
      )
    )

    all_weights <- c(bench_weights, fixed_w_weights, oracle_weights)
    all_weights <- lapply(all_weights, function(w_active) {
      w_full <- setNames(rep(0, ncol(R)), colnames(R))
      w_full[active_assets] <- as.numeric(w_active)
      w_full <- apply_gross_leverage_cap(w_full)
      names(w_full) <- colnames(R)
      w_full
    })

    for (nm in names(all_weights)) {
      gross_leverage_mat[t0, nm] <- sum(abs(all_weights[[nm]]))
      prev_w <- prev_drifted_weights[[nm]]
      if (!is.null(prev_w) && all(is.finite(prev_w))) {
        turnover_mat[t0, nm] <- 0.5 * sum(abs(all_weights[[nm]] - prev_w))
      }
    }

    current_weights <- all_weights

    for (tt in (t0 + 1L):hold_end) {
      r_next <- R[tt, ]
      r_next[!is.finite(r_next)] <- 0
      for (nm in names(current_weights)) {
        port_ret <- sum(current_weights[[nm]] * r_next)
        ret_mat[tt, nm] <- port_ret

        denom <- 1 + port_ret
        if (is.finite(denom) && abs(denom) > 1e-12) {
          current_weights[[nm]] <- current_weights[[nm]] * (1 + r_next) / denom
        } else {
          current_weights[[nm]][] <- NA_real_
        }
      }
    }

    prev_drifted_weights <- current_weights
    weight_history[[k]] <- list(
      t0 = t0,
      Date = dates[t0],
      target_weights = all_weights,
      drifted_end_weights = current_weights
    )
  }

  list(
    returns = ret_mat,
    turnover = turnover_mat,
    gross_leverage = gross_leverage_mat,
    rebal_dates = rebal_dates,
    weight_history = weight_history,
    active_log = bind_rows(active_log)
  )
}

oos_epo_from_fixed_daily <- function(backtest_obj, dates, w_grid,
                                     prefix = "EPO fixed w = ") {
  colnames_needed <- paste0(prefix, w_grid)
  X <- backtest_obj$returns[, colnames_needed, drop = FALSE]
  Tn <- nrow(X)

  oos <- rep(NA_real_, Tn)
  chosen_w <- rep(NA_real_, Tn)
  turnover <- rep(NA_real_, Tn)
  gross_leverage <- rep(NA_real_, Tn)
  prev_drifted <- NULL

  rebal_dates <- backtest_obj$rebal_dates
  rebal_dates <- rebal_dates[
    rebal_dates >= min_oos_selection_days & rebal_dates < Tn
  ]

  for (k in seq_along(rebal_dates)) {
    t0 <- rebal_dates[k]
    hold_end <- if (k < length(rebal_dates)) rebal_dates[k + 1L] else Tn

    history <- X[seq_len(t0), , drop = FALSE]
    history_dates <- dates[seq_len(t0)]
    srs <- apply(history, 2, ann_sharpe_monthly, dates = history_dates)

    if (all(!is.finite(srs))) {
      best_col <- which.min(abs(w_grid - 1))
    } else {
      srs[!is.finite(srs)] <- -Inf
      best_col <- which.max(srs)
    }

    oos[(t0 + 1L):hold_end] <- X[(t0 + 1L):hold_end, best_col]
    chosen_w[(t0 + 1L):hold_end] <- w_grid[best_col]

    hist_idx <- match(t0, backtest_obj$rebal_dates)
    wh <- if (is.finite(hist_idx)) backtest_obj$weight_history[[hist_idx]] else NULL
    chosen_name <- colnames_needed[best_col]
    if (!is.null(wh) && !is.null(wh$target_weights[[chosen_name]])) {
      target_w <- wh$target_weights[[chosen_name]]
      gross_leverage[t0] <- sum(abs(target_w))
      if (!is.null(prev_drifted) && all(is.finite(prev_drifted))) {
        turnover[t0] <- 0.5 * sum(abs(target_w - prev_drifted))
      }
      prev_drifted <- wh$drifted_end_weights[[chosen_name]]
    } else {
      prev_drifted <- NULL
    }
  }

  list(returns = oos, chosen_w = chosen_w, turnover = turnover,
       gross_leverage = gross_leverage)
}


# 6. Rapportering
summarise_table2_style <- function(ret_tbl) {
  rows <- c(
    "Long only: 1/N",
    "Long only: 1/sigma",
    "TSMOM: equal notional weight",
    "TSMOM: equal volatility weight",
    "EPO^s: out-of-sample (Table 2 grid)",
    "EPO^s: out-of-sample (fine grid)",
    paste0("EPO(w): ", 100 * report_w_grid, "%"),
    "---------------- Anchored EPO ----------------",
    "Anchored EPO^s: out-of-sample (Table 2 grid)",
    "Anchored EPO^s: out-of-sample (fine grid)",
    paste0("Anchored EPO(w): ", 100 * report_w_grid, "%"),
    "---------------- Oracle ----------------",
    "Oracle MVO",
    "Oracle EPO^s: out-of-sample (Table 2 grid)",
    "Oracle Anchored EPO^s: out-of-sample (Table 2 grid)"
  )

  out <- tibble(Portfolio = rows)

  for (s in unique(ret_tbl$sample)) {
    has_oos <- is.finite(ret_tbl$`EPO^s: out-of-sample (Table 2 grid)`) |
      is.finite(ret_tbl$`EPO^s: out-of-sample (fine grid)`)
    tmp <- ret_tbl[ret_tbl$sample == s & has_oos, ]

    vals <- c(
      ann_sharpe_monthly(tmp[["Long only: 1/N"]], tmp$Date),
      ann_sharpe_monthly(tmp[["Long only: 1/sigma"]], tmp$Date),
      ann_sharpe_monthly(tmp[["TSMOM: equal notional weight"]], tmp$Date),
      ann_sharpe_monthly(tmp[["TSMOM: equal volatility weight"]], tmp$Date),
      ann_sharpe_monthly(tmp[["EPO^s: out-of-sample (Table 2 grid)"]], tmp$Date),
      ann_sharpe_monthly(tmp[["EPO^s: out-of-sample (fine grid)"]], tmp$Date),
      vapply(paste0("EPO fixed w = ", report_w_grid), function(nm) {
        ann_sharpe_monthly(tmp[[nm]], tmp$Date)
      }, numeric(1)),
      NA_real_,
      ann_sharpe_monthly(
        tmp[["Anchored EPO^s: out-of-sample (Table 2 grid)"]], tmp$Date
      ),
      ann_sharpe_monthly(
        tmp[["Anchored EPO^s: out-of-sample (fine grid)"]], tmp$Date
      ),
      vapply(paste0("Anchored EPO fixed w = ", report_w_grid), function(nm) {
        ann_sharpe_monthly(tmp[[nm]], tmp$Date)
      }, numeric(1)),
      NA_real_,
      ann_sharpe_monthly(tmp[["Oracle MVO"]], tmp$Date),
      ann_sharpe_monthly(
        tmp[["Oracle EPO^s: out-of-sample (Table 2 grid)"]], tmp$Date
      ),
      ann_sharpe_monthly(
        tmp[["Oracle Anchored EPO^s: out-of-sample (Table 2 grid)"]],
        tmp$Date
      )
    )

    out[[s]] <- round(vals, 2)
  }

  out
}

table4_portfolio_columns <- function() {
  c(
    "Long only: 1/N",
    "Long only: 1/sigma",
    "TSMOM: equal notional weight",
    "TSMOM: equal volatility weight",
    "EPO^s: out-of-sample (Table 2 grid)",
    "EPO^s: out-of-sample (fine grid)",
    paste0("EPO fixed w = ", report_w_grid),
    "Anchored EPO^s: out-of-sample (Table 2 grid)",
    "Anchored EPO^s: out-of-sample (fine grid)",
    paste0("Anchored EPO fixed w = ", report_w_grid)
  )
}

table4_portfolio_label <- function(col) {
  if (startsWith(col, "Anchored EPO fixed w = ")) {
    w_val <- as.numeric(sub("Anchored EPO fixed w = ", "", col))
    paste0("Anchored EPO(w): ", 100 * w_val, "%")
  } else if (startsWith(col, "EPO fixed w = ")) {
    w_val <- as.numeric(sub("EPO fixed w = ", "", col))
    paste0("EPO(w): ", 100 * w_val, "%")
  } else {
    col
  }
}

summarise_table4_for_sample <- function(ret_tbl, turnover_tbl, gross_tbl,
                                        sample_name) {
  cols <- table4_portfolio_columns()

  has_oos <- is.finite(ret_tbl$`EPO^s: out-of-sample (Table 2 grid)`) |
    is.finite(ret_tbl$`EPO^s: out-of-sample (fine grid)`)
  tmp <- ret_tbl[ret_tbl$sample == sample_name & has_oos, ]
  if (nrow(tmp) == 0L) return(tibble())

  turn_tmp <- turnover_tbl[
    turnover_tbl$sample == sample_name &
      turnover_tbl$Date >= min(tmp$Date) &
      turnover_tbl$Date <= max(tmp$Date),
  ]
  gross_tmp <- gross_tbl[
    gross_tbl$sample == sample_name &
      gross_tbl$Date >= min(tmp$Date) &
      gross_tbl$Date <= max(tmp$Date),
  ]
  benchmark_1n <- tmp[["Long only: 1/N"]]

  bind_rows(lapply(cols, function(col) {
    r <- tmp[[col]]
    turnover_col <- if (col %in% names(turn_tmp)) {
      turn_tmp[[col]]
    } else {
      rep(NA_real_, nrow(turn_tmp))
    }
    gross_col <- if (col %in% names(gross_tmp)) {
      gross_tmp[[col]]
    } else {
      rep(NA_real_, nrow(gross_tmp))
    }

    ann_ret_i <- ann_return(r, periods_per_year)
    ann_vol_i <- ann_vol(r, periods_per_year)
    ann_turnover_i <- months_per_year * mean(turnover_col, na.rm = TRUE)
    avg_gross_i <- mean(gross_col, na.rm = TRUE)

    vol_scaler_i <- if (is.finite(ann_vol_i) && ann_vol_i > 1e-12) {
      0.10 / ann_vol_i
    } else {
      NA_real_
    }

    tibble(
      Portfolio = table4_portfolio_label(col),
      AnnReturn = ann_ret_i,
      AnnVol = ann_vol_i,
      IR_vs_1N = if (identical(col, "Long only: 1/N")) {
        0
      } else {
        ann_ir_monthly(r, benchmark_1n, tmp$Date)
      },
      GrossLeverage_per_10pctVol = avg_gross_i * vol_scaler_i,
      AnnTurnover_pct_AvgGrossLeverage =
        100 * ann_turnover_i / avg_gross_i
    )
  }))
}

format_table4 <- function(tbl) {
  tbl %>%
    mutate(
      AnnReturn = sprintf("%.2f%%", 100 * AnnReturn),
      AnnVol = sprintf("%.2f%%", 100 * AnnVol),
      IR_vs_1N = sprintf("%.2f", IR_vs_1N),
      GrossLeverage_per_10pctVol = sprintf(
        "%.0f%%",
        100 * GrossLeverage_per_10pctVol
      ),
      AnnTurnover_pct_AvgGrossLeverage = sprintf(
        "%.0f%%",
        AnnTurnover_pct_AvgGrossLeverage
      )
    )
}

rebalance_chosen_w <- function(chosen_w_tbl, oos_variant) {
  sub <- chosen_w_tbl %>%
    filter(.data$oos_variant == .env$oos_variant, is.finite(chosen_w)) %>%
    arrange(sample, Date)
  if (nrow(sub) == 0L) return(sub)

  sub %>%
    group_by(sample) %>%
    mutate(prev_w = lag(chosen_w)) %>%
    filter(row_number() == 1L | chosen_w != prev_w) %>%
    select(-prev_w) %>%
    ungroup()
}

plot_chosen_w_path <- function(chosen_w_tbl, output_dir, w_grid,
                               oos_variant = "Simple Fine grid (21w)",
                               file_suffix = "simple",
                               title = "Simple EPO OOS: valgt shrinkage over tid") {
  sub <- rebalance_chosen_w(chosen_w_tbl, oos_variant)
  if (nrow(sub) == 0L) return(invisible(NULL))

  out_file <- file.path(
    output_dir,
    paste0("real_data_epo_chosen_w_path_", file_suffix, "_all_globals.png")
  )
  samples <- unique(sub$sample)
  pal <- c("steelblue", "firebrick", "darkgreen")
  pal <- rep(pal, length.out = length(samples))

  png(out_file, width = 1300, height = 800, res = 150)
  plot(range(sub$Date), c(0, 1), type = "n",
       xlab = "Dato", ylab = "Valgt shrinkage w",
       main = title)
  grid(col = "gray85")
  abline(h = w_grid, col = adjustcolor("gray60", alpha.f = 0.25), lty = 3)
  for (i in seq_along(samples)) {
    ss <- sub[sub$sample == samples[i], ]
    lines(ss$Date, ss$chosen_w, type = "s", col = pal[i], lwd = 1)
    points(ss$Date, ss$chosen_w, col = pal[i], pch = 16, cex = 0.45)
  }
  legend("topright", legend = samples, col = pal, lwd = 1,
         bty = "n", cex = 0.85)
  dev.off()

  invisible(out_file)
}

plot_simple_epo_sharpe_by_w <- function(ret_tbl, output_dir,
                                        w_grid = w_grid_all,
                                        turnover_tbl = NULL,
                                        gross_tbl = NULL) {
  samples <- unique(ret_tbl$sample)
  rows <- bind_rows(lapply(samples, function(s) {
    has_oos <- is.finite(ret_tbl$`EPO^s: out-of-sample (Table 2 grid)`)
    tmp <- ret_tbl[ret_tbl$sample == s & has_oos, ]
    if (nrow(tmp) == 0L) return(tibble())

    gross_tmp <- if (!is.null(gross_tbl)) {
      gross_tbl[
        gross_tbl$sample == s &
          gross_tbl$Date >= min(tmp$Date) &
          gross_tbl$Date <= max(tmp$Date),
      ]
    } else {
      NULL
    }
    turnover_tmp <- if (!is.null(turnover_tbl)) {
      turnover_tbl[
        turnover_tbl$sample == s &
          turnover_tbl$Date >= min(tmp$Date) &
          turnover_tbl$Date <= max(tmp$Date),
      ]
    } else {
      NULL
    }

    tibble(
      sample = s,
      w = w_grid,
      sharpe = vapply(paste0("EPO fixed w = ", w_grid), function(nm) {
        ann_sharpe_monthly(tmp[[nm]], tmp$Date)
      }, numeric(1)),
      turnover_pct_avg_gross = vapply(
        paste0("EPO fixed w = ", w_grid),
        function(nm) {
          if (is.null(turnover_tmp) || is.null(gross_tmp) ||
              !(nm %in% names(turnover_tmp)) || !(nm %in% names(gross_tmp))) {
            return(NA_real_)
          }
          ann_turnover <- months_per_year * mean(turnover_tmp[[nm]],
                                                 na.rm = TRUE)
          avg_gross <- mean(gross_tmp[[nm]], na.rm = TRUE)
          if (!is.finite(avg_gross) || avg_gross < 1e-12) {
            return(NA_real_)
          }
          100 * ann_turnover / avg_gross
        },
        numeric(1)
      )
    )
  }))
  if (nrow(rows) == 0L) return(invisible(NULL))

  y_rng <- range(rows$sharpe, na.rm = TRUE)
  if (!all(is.finite(y_rng))) return(invisible(NULL))
  y_pad <- 0.08 * diff(y_rng)
  if (!is.finite(y_pad) || y_pad == 0) y_pad <- 0.05
  y_left <- c(y_rng[1] - y_pad, y_rng[2] + y_pad)

  turn_rng <- range(rows$turnover_pct_avg_gross, na.rm = TRUE)
  has_turn <- all(is.finite(turn_rng)) && diff(turn_rng) > 1e-12
  if (has_turn) {
    turn_pad <- 0.08 * diff(turn_rng)
    turn_right <- c(max(0, turn_rng[1] - turn_pad), turn_rng[2] + turn_pad)
    turn_to_left <- function(x) {
      y_left[1] + (x - turn_right[1]) / diff(turn_right) * diff(y_left)
    }
    left_to_turn <- function(y) {
      turn_right[1] + (y - y_left[1]) / diff(y_left) * diff(turn_right)
    }
  }

  out_file <- file.path(
    output_dir,
    "real_data_epo_simple_sharpe_by_w_all_globals.png"
  )
  samples <- unique(rows$sample)
  pal <- c("steelblue", "firebrick", "darkgreen")
  pal <- rep(pal, length.out = length(samples))

  png(out_file, width = 1300, height = 850, res = 150)
  par(mar = c(5, 5, 4, 5))
  plot(c(0, 1), y_left, type = "n",
       xlab = "Shrinkage w",
       ylab = "Annualiseret Sharpe ratio",
       main = "Simple EPO: Sharpe og turnover/leverage ved faste shrinkage-valg")
  grid(col = "gray85")
  for (i in seq_along(samples)) {
    ss <- rows[rows$sample == samples[i], ]
    lines(ss$w, ss$sharpe, col = pal[i], lwd = 1.5)
    points(ss$w, ss$sharpe, col = pal[i], pch = 16, cex = 0.7)

    if (has_turn) {
      ok <- is.finite(ss$turnover_pct_avg_gross)
      lines(ss$w[ok], turn_to_left(ss$turnover_pct_avg_gross[ok]),
            col = pal[i], lwd = 1.5, lty = 2)
    }
  }
  if (has_turn) {
    axis(
      side = 4,
      at = pretty(y_left),
      labels = sprintf("%.0f%%", left_to_turn(pretty(y_left)))
    )
    mtext("Annualiseret turnover som % af avg. gross leverage",
          side = 4, line = 3)
  }
  legend(
    "bottomright",
    legend = c(samples, "Sharpe", "Turnover / avg gross leverage"),
    col = c(pal, "gray35", "gray35"),
    lty = c(rep(1, length(samples)), 1, 2),
    lwd = c(rep(1.5, length(samples)), 1.5, 1.5),
    pch = c(rep(16, length(samples)), 16, NA),
    bty = "n",
    cex = 0.85
  )
  dev.off()

  invisible(out_file)
}

clean_real_data_file_outputs <- function(output_dir) {
  dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
}

summarise_chosen_w <- function(chosen_w_tbl) {
  chosen_w_tbl %>%
    filter(is.finite(chosen_w)) %>%
    group_by(sample, oos_variant) %>%
    summarise(
      n_days = n(),
      mean_w = mean(chosen_w),
      sd_w = sd(chosen_w),
      p05_w = as.numeric(quantile(chosen_w, 0.05)),
      p95_w = as.numeric(quantile(chosen_w, 0.95)),
      .groups = "drop"
    )
}

summarise_return_coverage_by_year <- function(returns_df) {
  ret_cols <- setdiff(names(returns_df), "Date")
  years <- sort(unique(year(returns_df$Date)))

  bind_rows(lapply(years, function(yr) {
    sub <- returns_df[year(returns_df$Date) == yr, ret_cols, drop = FALSE]
    coverage <- colMeans(is.finite(as.matrix(sub)))

    tibble(
      Year = yr,
      n_days = nrow(sub),
      n_assets_any_data = sum(coverage > 0),
      n_assets_75pct_coverage = sum(coverage >= 0.75),
      n_assets_90pct_coverage = sum(coverage >= 0.90),
      mean_asset_coverage = mean(coverage),
      min_asset_coverage = min(coverage),
      max_asset_coverage = max(coverage)
    )
  }))
}

summarise_rf_alignment <- function(returns_df, rf_aligned, rf_daily) {
  ret_cols <- setdiff(names(returns_df), "Date")
  rows_with_excess_returns <- rowSums(is.finite(as.matrix(
    returns_df[, ret_cols, drop = FALSE]
  ))) > 0

  tibble(
    data_start = min(returns_df$Date, na.rm = TRUE),
    data_end = max(returns_df$Date, na.rm = TRUE),
    rf_start = min(rf_daily$Date, na.rm = TRUE),
    rf_end = max(rf_daily$Date, na.rm = TRUE),
    n_data_dates = nrow(returns_df),
    n_rf_dates_exact_match = sum(rf_aligned$RF_exact_date),
    n_rf_dates_carried_forward = sum(rf_aligned$RF_carried_forward),
    n_rf_dates_usable = sum(rf_aligned$has_RF),
    n_data_dates_missing_rf = sum(!rf_aligned$has_RF),
    n_dates_with_excess_returns = sum(rows_with_excess_returns),
    min_rf_daily = min(rf_aligned$RF_daily, na.rm = TRUE),
    max_rf_daily = max(rf_aligned$RF_daily, na.rm = TRUE),
    mean_rf_daily = mean(rf_aligned$RF_daily, na.rm = TRUE)
  )
}

summarise_roll_flags <- function(roll_flags) {
  roll_cols <- setdiff(names(roll_flags), "Date")
  assets <- sub("_roll$", "", roll_cols)
  categories <- unname(roll_category[assets])
  tibble(
    asset = assets,
    roll_category = categories,
    roll_rule = ifelse(
      categories == "F",
      "LME/front-serie: ingen kalender-roll",
      "Kalender-roll mod second-month"
    ),
    n_roll_days = as.integer(colSums(roll_flags[, roll_cols, drop = FALSE],
                                     na.rm = TRUE)),
    first_roll_date = vapply(roll_cols, function(nm) {
      idx <- which(roll_flags[[nm]])
      if (length(idx) == 0L) NA_character_ else as.character(roll_flags$Date[idx[1]])
    }, character(1)),
    last_roll_date = vapply(roll_cols, function(nm) {
      idx <- which(roll_flags[[nm]])
      if (length(idx) == 0L) NA_character_ else as.character(roll_flags$Date[idx[length(idx)]])
    }, character(1))
  ) %>%
    arrange(desc(n_roll_days), asset)
}

diagnose_rebalance_universe <- function(R, dates) {
  rebal_dates <- make_month_end_idx(dates)
  rebal_dates <- rebal_dates[rebal_dates < nrow(R)]

  bind_rows(lapply(rebal_dates, function(t0) {
    active_assets <- active_assets_at(R, t0)

    complete_case_days <- NA_integer_
    if (length(active_assets) >= 2L) {
      R_risk <- R[1:t0, active_assets, drop = FALSE]
      complete_case_days <- sum(complete.cases(R_risk))
    }

    tibble(
      Date = dates[t0],
      Year = year(dates[t0]),
      n_assets = length(active_assets),
      complete_case_days = complete_case_days,
      passes_complete_case_rule =
        is.finite(complete_case_days) &
        complete_case_days >= min_risk_complete_case_days
    )
  }))
}

summarise_active_universe_by_year <- function(active_tbl) {
  if (nrow(active_tbl) == 0L) return(tibble())

  active_tbl %>%
    mutate(Year = year(Date)) %>%
    group_by(sample, Year) %>%
    arrange(Date, .by_group = TRUE) %>%
    summarise(
      n_rebalances = n(),
      mean_n_assets = mean(n_assets),
      min_n_assets = min(n_assets),
      max_n_assets = max(n_assets),
      end_year_n_assets = dplyr::last(n_assets),
      .groups = "drop"
    )
}

run_real_data_epo <- function(data = NULL,
                              samples = c("Global 1", "Global 2",
                                          "Global 3")) {
  dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
  clean_real_data_file_outputs(output_dir)

  cat("Laeser og klargoer Data_Prices_samlet...\n")
  prep <- prepare_daily_returns(data = data, path = input_file, sheet = input_sheet)
  daily_returns <- prep$returns_df

  R <- as.matrix(daily_returns[, setdiff(names(daily_returns), "Date")])
  storage.mode(R) <- "numeric"
  dates <- daily_returns$Date

  cat(sprintf("Daglige returns: %d dage x %d aktiver\n", nrow(R), ncol(R)))
  cat(sprintf("Periode: %s til %s\n", min(dates), max(dates)))
  if (use_gross_leverage_cap) {
    cat(sprintf("Gross leverage constraint: sum(abs(w)) <= %.2f\n",
                max_gross_leverage))
  } else {
    cat("Gross leverage constraint: deaktiveret\n")
  }

  return_coverage_by_year <- summarise_return_coverage_by_year(daily_returns)
  rf_alignment <- summarise_rf_alignment(daily_returns, prep$rf_aligned,
                                         prep$rf_daily)
  roll_summary <- summarise_roll_flags(prep$roll_flags)
  rebalance_diagnostics <- diagnose_rebalance_universe(R, dates)

  ret_list <- list()
  turnover_list <- list()
  gross_leverage_list <- list()
  w_list <- list()
  active_list <- list()

  for (s in samples) {
    cat(sprintf("\nKoerer %s...\n", s))
    fixed_obj <- backtest_fixed_w_daily(R, dates, sample_name = s)
    oos_table2 <- oos_epo_from_fixed_daily(fixed_obj, dates, w_grid_table2)
    oos_fine   <- oos_epo_from_fixed_daily(fixed_obj, dates, w_grid_fine)
    anchored_oos_table2 <- oos_epo_from_fixed_daily(
      fixed_obj, dates, w_grid_table2, prefix = "Anchored EPO fixed w = "
    )
    anchored_oos_fine <- oos_epo_from_fixed_daily(
      fixed_obj, dates, w_grid_fine, prefix = "Anchored EPO fixed w = "
    )
    oracle_oos_table2 <- oos_epo_from_fixed_daily(
      fixed_obj, dates, w_grid_table2, prefix = "Oracle EPO fixed w = "
    )
    oracle_anchored_oos_table2 <- oos_epo_from_fixed_daily(
      fixed_obj, dates, w_grid_table2,
      prefix = "Oracle Anchored EPO fixed w = "
    )

    ret_tbl <- as_tibble(fixed_obj$returns)
    ret_tbl$Date <- dates
    ret_tbl$sample <- s
    ret_tbl[["EPO^s: out-of-sample (Table 2 grid)"]] <- oos_table2$returns
    ret_tbl[["EPO^s: out-of-sample (fine grid)"]]    <- oos_fine$returns
    ret_tbl[["Anchored EPO^s: out-of-sample (Table 2 grid)"]] <-
      anchored_oos_table2$returns
    ret_tbl[["Anchored EPO^s: out-of-sample (fine grid)"]] <-
      anchored_oos_fine$returns
    ret_tbl[["Oracle EPO^s: out-of-sample (Table 2 grid)"]] <-
      oracle_oos_table2$returns
    ret_tbl[["Oracle Anchored EPO^s: out-of-sample (Table 2 grid)"]] <-
      oracle_anchored_oos_table2$returns

    turnover_tbl <- as_tibble(fixed_obj$turnover)
    turnover_tbl$Date <- dates
    turnover_tbl$sample <- s
    turnover_tbl[["EPO^s: out-of-sample (Table 2 grid)"]] <- oos_table2$turnover
    turnover_tbl[["EPO^s: out-of-sample (fine grid)"]]    <- oos_fine$turnover
    turnover_tbl[["Anchored EPO^s: out-of-sample (Table 2 grid)"]] <-
      anchored_oos_table2$turnover
    turnover_tbl[["Anchored EPO^s: out-of-sample (fine grid)"]] <-
      anchored_oos_fine$turnover
    turnover_tbl[["Oracle EPO^s: out-of-sample (Table 2 grid)"]] <-
      oracle_oos_table2$turnover
    turnover_tbl[["Oracle Anchored EPO^s: out-of-sample (Table 2 grid)"]] <-
      oracle_anchored_oos_table2$turnover

    gross_tbl <- as_tibble(fixed_obj$gross_leverage)
    gross_tbl$Date <- dates
    gross_tbl$sample <- s
    gross_tbl[["EPO^s: out-of-sample (Table 2 grid)"]] <- oos_table2$gross_leverage
    gross_tbl[["EPO^s: out-of-sample (fine grid)"]]    <- oos_fine$gross_leverage
    gross_tbl[["Anchored EPO^s: out-of-sample (Table 2 grid)"]] <-
      anchored_oos_table2$gross_leverage
    gross_tbl[["Anchored EPO^s: out-of-sample (fine grid)"]] <-
      anchored_oos_fine$gross_leverage
    gross_tbl[["Oracle EPO^s: out-of-sample (Table 2 grid)"]] <-
      oracle_oos_table2$gross_leverage
    gross_tbl[["Oracle Anchored EPO^s: out-of-sample (Table 2 grid)"]] <-
      oracle_anchored_oos_table2$gross_leverage

    ret_list[[s]] <- ret_tbl
    turnover_list[[s]] <- turnover_tbl
    gross_leverage_list[[s]] <- gross_tbl
    w_list[[s]] <- bind_rows(
      tibble(Date = dates, sample = s,
             oos_variant = "Simple Table 2 grid (8w)",
             chosen_w = oos_table2$chosen_w),
      tibble(Date = dates, sample = s,
             oos_variant = "Simple Fine grid (21w)",
             chosen_w = oos_fine$chosen_w),
      tibble(Date = dates, sample = s,
             oos_variant = "Anchored Table 2 grid (8w)",
             chosen_w = anchored_oos_table2$chosen_w),
      tibble(Date = dates, sample = s,
             oos_variant = "Anchored Fine grid (21w)",
             chosen_w = anchored_oos_fine$chosen_w)
    )
    active_list[[s]] <- fixed_obj$active_log
  }

  ret_tbl_all <- bind_rows(ret_list)
  turnover_tbl_all <- bind_rows(turnover_list)
  gross_leverage_tbl_all <- bind_rows(gross_leverage_list)
  chosen_w_tbl <- bind_rows(w_list)
  active_tbl <- bind_rows(active_list)

  table2 <- summarise_table2_style(ret_tbl_all)

  table4_by_sample <- setNames(
    lapply(samples, function(s) {
      summarise_table4_for_sample(
        ret_tbl_all, turnover_tbl_all, gross_leverage_tbl_all, s
      )
    }),
    samples
  )

  chosen_w_summary <- summarise_chosen_w(chosen_w_tbl)
  active_universe_yearly <- summarise_active_universe_by_year(active_tbl)
  oos_dates <- chosen_w_tbl %>%
    filter(is.finite(chosen_w)) %>%
    group_by(sample, oos_variant) %>%
    summarise(
      first_oos_return_date = min(Date),
      last_oos_return_date = max(Date),
      n_oos_days = n(),
      .groups = "drop"
    )

  plot_chosen_w_path(
    chosen_w_tbl, output_dir, w_grid_fine,
    oos_variant = "Simple Fine grid (21w)",
    file_suffix = "simple",
    title = "Simple EPO OOS: valgt shrinkage ved rebalancering"
  )
  plot_chosen_w_path(
    chosen_w_tbl, output_dir, w_grid_fine,
    oos_variant = "Anchored Fine grid (21w)",
    file_suffix = "anchored",
    title = "Anchored EPO OOS: valgt shrinkage ved rebalancering"
  )
  plot_simple_epo_sharpe_by_w(
    ret_tbl_all, output_dir, w_grid_all,
    turnover_tbl = turnover_tbl_all,
    gross_tbl = gross_leverage_tbl_all
  )

  cat("\nTable 2-style gross Sharpe ratios (med begge OOS-varianter):\n")
  print(table2, n = Inf)

  for (s in samples) {
    cat(sprintf(
      "\nTable 4-style for %s (AnnReturn/AnnVol uskaleret, leverage/turnover ex-post skaleret til 10%% ann vol):\n",
      s
    ))
    print(format_table4(table4_by_sample[[s]]), n = Inf)
  }

  cat("\nIS/OOS-datoer:\n")
  cat(sprintf(
    "IS/warmup til OOS-valg kraever mindst %d handelsdage (~15 aar) foer EPO OOS maa vaelge w.\n",
    min_oos_selection_days
  ))
  print(oos_dates, n = Inf)

  cat("\nOOS-valgt w:\n")
  print(chosen_w_summary, n = Inf)

  cat("\nKun Simple EPO OOS/Sharpe-vs-w plots gemt i: ",
      output_dir, "\n", sep = "")

  list(
    table2 = table2,
    table4_by_sample = table4_by_sample,
    table4_global1 = table4_by_sample[["Global 1"]],
    table4_global2 = table4_by_sample[["Global 2"]],
    table4_global3 = table4_by_sample[["Global 3"]],
    returns = ret_tbl_all,
    turnover = turnover_tbl_all,
    gross_leverage = gross_leverage_tbl_all,
    chosen_w = chosen_w_tbl,
    chosen_w_summary = chosen_w_summary,
    is_oos_dates = oos_dates,
    active_universe = active_tbl,
    active_universe_yearly = active_universe_yearly,
    return_coverage_by_year = return_coverage_by_year,
    rf_alignment = rf_alignment,
    rf_daily = prep$rf_daily,
    equity_cip_hedge = prep$equity_cip_hedge,
    equity_rf_adjustment = prep$equity_rf_adjustment,
    roll_summary = roll_summary,
    bond_duration_scaling = prep$bond_duration_scaling,
    fx_interest_rate_coverage = prep$fx_interest_rate_coverage,
    fx_interest_rate_splice = prep$fx_interest_rate_splice,
    fx_interest_rate_column_coverage = prep$fx_interest_rate_column_coverage,
    fx_interest_rates_aligned = prep$fx_interest_rates_aligned,
    rebalance_diagnostics = rebalance_diagnostics,
    asset_availability = prep$asset_availability,
    roll_flags = prep$roll_flags,
    use_gross_leverage_cap = use_gross_leverage_cap,
    max_gross_leverage = max_gross_leverage
  )
}

if (!exists("RUN_REAL_EPO")) RUN_REAL_EPO <- RUN_REAL_EPO_DEFAULT
if (isTRUE(RUN_REAL_EPO)) {
  real_epo_results <- run_real_data_epo()
}
