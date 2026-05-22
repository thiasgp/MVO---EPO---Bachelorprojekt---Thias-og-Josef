###############################
# REALDATA_MOSKOWITZ_TABLE1.R #
###############################

options(width = 150)

project_dir <- Sys.getenv("BACHELOR_PROJECT_DIR", unset = getwd())
realdata_script <- file.path(project_dir, "R", "RealData_EPO_Daily.R")

RUN_REAL_EPO <- FALSE
source(realdata_script)

dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)


asset_class <- function(asset) {
  if (asset %in% names(futures_pairs)) {
    if (asset %in% names(bond_target_duration_years)) return("Bond futures")
    if (asset %in% c("LA", "LP", "LN", "LX", "CL", "CO", "XB", "HO", "NG",
                     "GC", "SI", "PL", "SB", "LC", "LH", "C", "BO", "SM",
                     "S", "W", "CT", "KC", "CC", "QS")) {
      return("Commodity futures")
    }
    return("Futures")
  }
  if (asset %in% equities) return("Equity indexes")
  if (asset %in% fx) return("Currency spot")
  "Other"
}

asset_label <- function(asset) {
  labels <- c(
    SPXT_Close = "S&P 500",
    AS51T = "SPI 200 / Australia equity",
    DAX = "DAX / Germany equity",
    FTSEMIBN = "FTSE MIB / Italy equity",
    TPXGDDVD = "TOPIX / Japan equity",
    TUKXG = "FTSE 100 / UK equity",
    PX1GR = "CAC 40 / France equity",
    AEXGR = "AEX / Netherlands equity",
    IBEXTR = "IBEX 35 / Spain equity",
    TU = "US 2-year Note",
    FV = "US 5-year Note",
    TY = "US 10-year Note",
    US = "US Long Bond",
    YM = "Australia 3-year Bond",
    XM = "Australia 10-year Bond",
    DU = "Euro Schatz",
    OE = "Euro Bobl",
    RX = "Euro Bund",
    UB = "Euro Buxl",
    CN = "Canada 10-year Bond",
    JB = "Japan 10-year Bond",
    G = "Long Gilt",
    AUDUSD = "AUD/USD",
    CADUSD = "CAD/USD",
    EURUSD = "EUR/USD",
    JPYUSD = "JPY/USD",
    NZDUSD = "NZD/USD",
    NOKUSD = "NOK/USD",
    SEKUSD = "SEK/USD",
    CHFUSD = "CHF/USD",
    GBPUSD = "GBP/USD",
    LA = "Aluminum",
    LP = "Copper",
    LN = "Nickel",
    LX = "Zinc",
    CL = "WTI Crude",
    CO = "Brent Crude",
    XB = "RBOB Gasoline",
    HO = "Heating Oil",
    NG = "Natural Gas",
    GC = "Gold",
    SI = "Silver",
    PL = "Platinum",
    SB = "Sugar",
    LC = "Live Cattle",
    LH = "Lean Hogs",
    C = "Corn",
    BO = "Soy Oil",
    SM = "Soy Meal",
    S = "Soybeans",
    W = "Wheat",
    CT = "Cotton",
    KC = "Coffee",
    CC = "Cocoa",
    QS = "Gas Oil"
  )

  out <- unname(labels[asset])
  ifelse(is.na(out), asset, out)
}

asset_sort_key <- function(asset) {
  class_order <- c(
    "Commodity futures" = 1,
    "Equity indexes" = 2,
    "Bond futures" = 3,
    "Currency spot" = 4,
    "Futures" = 5,
    "Other" = 6
  )
  order_in_class <- c(
    LA = 1, CO = 2, LC = 3, CC = 4, LP = 5, C = 6, CT = 7, CL = 8,
    QS = 9, GC = 10, HO = 11, LH = 12, LN = 13, PL = 14, SI = 15,
    SM = 16, BO = 17, S = 18, SB = 19, XB = 20, W = 21, LX = 22,
    NG = 23, KC = 24,
    AS51T = 1, DAX = 2, IBEXTR = 3, PX1GR = 4, FTSEMIBN = 5,
    TPXGDDVD = 6, AEXGR = 7, TUKXG = 8, SPXT_Close = 9,
    YM = 1, XM = 2, DU = 3, OE = 4, RX = 5, UB = 6, CN = 7,
    JB = 8, G = 9, TU = 10, FV = 11, TY = 12, US = 13,
    AUDUSD = 1, EURUSD = 2, CADUSD = 3, JPYUSD = 4, NOKUSD = 5,
    NZDUSD = 6, SEKUSD = 7, CHFUSD = 8, GBPUSD = 9
  )
  cls <- asset_class(asset)
  sprintf("%02d_%02d_%s",
          unname(class_order[cls]),
          unname(order_in_class[asset] %||% 99),
          asset)
}

summarise_asset_table1 <- function(returns_df,
                                   ppy = periods_per_year) {
  ret_cols <- setdiff(names(returns_df), "Date")

  rows <- lapply(ret_cols, function(asset) {
    r <- returns_df[[asset]]
    ok <- is.finite(r)
    dates_ok <- returns_df$Date[ok]

    ann_mean <- if (sum(ok) == 0L) {
      NA_real_
    } else {
      ppy * mean(r[ok])
    }
    ann_sd <- if (sum(ok) < 2L) {
      NA_real_
    } else {
      sqrt(ppy) * sd(r[ok])
    }

    tibble(
      Asset_Class = asset_class(asset),
      Instrument = asset_label(asset),
      Ticker = asset,
      Data_Start_Date = if (length(dates_ok) == 0L) as.Date(NA) else min(dates_ok),
      Annualized_Mean = ann_mean,
      Annualized_Volatility = ann_sd,
      Average_Net_Speculator_Long_Position = NA_real_,
      Std_Dev_Net_Speculator_Long_Position = NA_real_,
      n_daily_returns = sum(ok),
      Data_End_Date = if (length(dates_ok) == 0L) as.Date(NA) else max(dates_ok),
      pct_missing_between_start_end = if (length(dates_ok) == 0L) {
        NA_real_
      } else {
        idx <- returns_df$Date >= min(dates_ok) & returns_df$Date <= max(dates_ok)
        mean(!is.finite(r[idx]))
      },
      rf_adjusted = asset %in% prep$rf_adjusted_assets,
      sort_key = asset_sort_key(asset)
    )
  })

  bind_rows(rows) %>%
    arrange(sort_key) %>%
    select(-sort_key)
}

cat("Klargoer daglige afkast med samme pipeline som RealData_EPO_Daily.R...\n")
prep <- prepare_daily_returns(path = input_file, sheet = input_sheet)
daily_returns <- prep$returns_df

table1_extended <- summarise_asset_table1(daily_returns)
table1_paper_style <- table1_extended %>%
  mutate(
    Annualized_Mean = 100 * Annualized_Mean,
    Annualized_Volatility = 100 * Annualized_Volatility,
    Average_Net_Speculator_Long_Position =
      100 * Average_Net_Speculator_Long_Position,
    Std_Dev_Net_Speculator_Long_Position =
      100 * Std_Dev_Net_Speculator_Long_Position
  ) %>%
  select(
    Asset_Class,
    Instrument,
    Ticker,
    Data_Start_Date,
    Annualized_Mean,
    Annualized_Volatility,
    Average_Net_Speculator_Long_Position,
    Std_Dev_Net_Speculator_Long_Position
  )

write.csv(
  table1_paper_style,
  file.path(output_dir, "real_data_moskowitz_table1.csv"),
  row.names = FALSE
)
write.csv(
  table1_extended,
  file.path(output_dir, "real_data_moskowitz_table1_extended.csv"),
  row.names = FALSE
)

cat("\nMoskowitz Table 1-style summary for vores aktiver:\n")
print(table1_paper_style, n = Inf)

cat("\nNote: CFTC net speculator position columns er NA, fordi de data ikke findes i vores prisark.\n")
cat("Annualized_Mean og Annualized_Volatility i paper-style output er rapporteret i procent.\n")
cat("Extended output er stadig i decimaler, saa det kan bruges direkte i beregninger.\n")
cat("\nOutput gemt i:\n")
cat(" - ", file.path(output_dir, "real_data_moskowitz_table1.csv"), "\n", sep = "")
cat(" - ", file.path(output_dir, "real_data_moskowitz_table1_extended.csv"), "\n", sep = "")
