# Enhanced Portfolio Optimization & Gerber Statistik

Bachelorprojekt, Copenhagen Business School, foråret 2026.

## Problemformulering

Hvordan kan mean-variance optimering forbedres i praksis, og i hvilken grad kan
Enhanced Portfolio Optimization (EPO) og Gerber-statistikken begrænse effekten
af de fundamentale udfordringer ved estimering af input i porteføljeoptimering?

### Underspørgsmål

1. Hvordan fungerer mean-variance optimering, og hvilke udfordringer opstår i praksis?
2. Hvordan forklarer EPO at fejl i forventet afkast og kovarians skaber problemer
   i MVO, og hvorledes forsøger teorien at håndtere disse problemer og skabe en
   mere robust optimering?
3. Hvordan forklarer Gerber problemer i estimering af input, og kan en
   Gerber-baseret kovariansmatrix give en mere robust model end standard MVO?
4. Fører en kombination af EPO og Gerber til systematiske forbedringer i
   out-of-sample performance relativt til standard EPO, klassisk MVO og
   Gerber-baseret MVO, og kan tilsvarende robusthed opnås med lavere
   shrinkage-parameter?

## Repository-struktur

```
bachelor-epo-gerber/
├── bachelor-epo-gerber.Rproj                          # Åbn denne i RStudio
├── R/                                                 # Al R-kode
│   ├── Sim5.R                                         # Monte Carlo simulering
│   ├── RealData_EPO_Daily.R                           # Hovedscript: OOS backtest på reel data
│   ├── RealData_EPO_Daily_Alpha_Regressions.R        # Spanning-regressioner
│   ├── RealData_EPO_Daily_Covariance_Diagnostics.R   # Kovarians/PCA-diagnostik
│   ├── RealData_EPO_Daily_Oracle_Global1_Tables.R    # Oracle / Global 1 tabeller
│   └── RealData_Moskowitz_Table1.R                    # Summary statistik over aktiv-universet
├── data/                                              # Input-data
│   ├── Data_Prices_samlet.xlsx                        # Pris-data for 55 aktiver (37 futures, 9 equity, 9 FX)
│   ├── DATA FX.xlsx                                   # FX-renter og lokal RF
│   └── F-F_Research_Data_Factors_daily.csv            # Fama-French daglige faktorer (RF til US risikofri rente)
├── output/                                            # Output-mappe (auto-genereret ved kørsel)
└── docs/                                              # Projektnoter og litteratur-noter
```

> **Bemærk:** Fama-French-data er hentet fra
> [Kenneth French's Data Library](https://mba.tuck.dartmouth.edu/pages/faculty/ken.french/data_library.html)
> og bruges udelukkende til den daglige risikofri rente (`RF`-kolonnen).
> Filen er underlagt French's licens-betingelser.

## Sådan kører du koden

### 1. Forudsætninger

- R version 4.0+
- Nødvendige pakker:
  ```r
  install.packages(c("readxl", "dplyr", "purrr", "tibble", "lubridate"))
  ```

### 2. Setup

**Letteste vej (anbefales):** Dobbeltklik på `bachelor-epo-gerber.Rproj` for at
åbne projektet i RStudio. Det sætter automatisk working directory til repo-roden,
og alle scripts virker out-of-the-box.

**Uden RStudio:** Sæt working directory til repo-roden før du sourcer:

```r
setwd("~/sti/til/bachelor-epo-gerber")
source("R/RealData_EPO_Daily.R")
```

**Avanceret:** Hvis I vil køre scriptene uden at skifte working directory, kan I
sætte miljøvariablen `BACHELOR_PROJECT_DIR` i `~/.Renviron`:

```
BACHELOR_PROJECT_DIR=/Users/dit-navn/projects/bachelor-epo-gerber
```

### 3. Simulering (kan køres uafhængigt)

```r
source("R/Sim5.R")
```

Monte Carlo-simulering på 4 datagenererende lag (L1–L4) med EPO's daglige
risikomodel. Output gemmes i `output/Simuleringer/EPO_Daily_Risk_Model_Output/`.

Default-parametre kan overstyres via miljøvariabler:

```r
Sys.setenv(MC_M = "1000", N_ASSETS = "14", TRADING_DAYS = "252")
source("R/Sim5.R")
```

### 4. Reel data: OOS-backtest (kør først)

```r
source("R/RealData_EPO_Daily.R")
```

Producerer Table 2 og Table 4 svarende til Pedersen, Babu & Levine (2021).
Resultatet ligger i objektet `real_epo_results` i workspacet og bruges af de
følgende scripts. Output (plots, csv'er) gemmes i `output/RealData_Output/`.

### 5. Aktiv-summary (Moskowitz Table 1)

```r
source("R/RealData_Moskowitz_Table1.R")
```

Genererer summary statistik over hele aktiv-universet i Moskowitz, Ooi &
Pedersen (2012) Table 1-stil. Kan køres uafhængigt — scriptet sourcer selv
hovedscriptet med `RUN_REAL_EPO <- FALSE`. Output gemmes i `output/RealData_Output/`.

### 6. Alpha-regressioner (kør efter hovedscriptet)

```r
source("R/RealData_EPO_Daily_Alpha_Regressions.R")
```

Spanning-regressioner på månedligt compoundede OOS-afkast:
- Global 3 MVO vs Global 1 MVO (Gerber-effekten)
- Global 1 EPO OOS vs Global 1 MVO (EPO-effekten)
- Global 3 Anchored EPO OOS vs 1/N

Rapporterer alpha, beta = 1-test og joint F-test (Huberman-Kandel).

### 7. Oracle / Global 1 tabeller (kør efter hovedscriptet)

```r
source("R/RealData_EPO_Daily_Oracle_Global1_Tables.R")
```

Producerer tabeller for Oracle EPO og Global 1 specifikationen.

### 8. Kovarians-diagnostik (kør efter hovedscriptet)

```r
source("R/RealData_EPO_Daily_Covariance_Diagnostics.R")
```

- Expanding-window mean |corr| for Sample vs EWMA-korrelation (Plot A2/A3)
- Rullende ex-ante vs realiseret vol per principalkomponent for EWMA Pearson,
  Sample Gerber og Sample Pearson

## Metode kort

### Hovedscript (RealData_EPO_Daily.R)

- **Aktivunivers:** 55 aktiver (37 futures, 9 equity total return-indeks, 9 FX-serier)
- **Afkast:** Daglige simple excess returns
- **Futures:** Front-month return med kalenderbaseret roll-korrektion
- **Equity:** CIP-hedged USD excess returns
- **Volatilitet:** EWMA, center-of-mass = 60 dage
- **Korrelation:** EWMA på 3-dages overlappende returns, center-of-mass = 150
- **Tre globale specifikationer:**
  - Global 1: rå EWMA-korrelation
  - Global 2: 5% shrinkage af korrelation mod identitet
  - Global 3: EWMA-vol kombineret med Gerber-korrelation på 3-dages overlap
- **Signal:** TSMOM med 12M lookback, Sharpe-skalering 0.10
- **Rebalancering:** Månedlig
- **IS-warmup:** 15 år før OOS-w-valg
- **EPO-shrinkagegrid:**
  - Table 2 grid: `w ∈ {0, 0.10, 0.25, 0.50, 0.75, 0.90, 0.99, 1.00}`
  - Fint grid: `w ∈ {0.00, 0.05, ..., 1.00}`

### Simulering (Sim5.R)

10 år daglige afkast pr. MC-replikation, 5 år warmup + 5 år OOS:

- **L1:** fast μ, fast vol, nul korrelation
- **L2:** fast μ, stokastisk vol, nul korrelation
- **L3:** fast μ, stokastisk vol, stokastisk korrelation
- **L4:** stokastisk μ, stokastisk vol, stokastisk korrelation

Samme risikomodel og signal som hovedscriptet.

## Litteratur

Centrale referencer:

- Markowitz, H. (1952). *Portfolio Selection.* Journal of Finance.
- Pedersen, L. H., Babu, A. & Levine, A. (2021). *Enhanced Portfolio Optimization.* Financial Analysts Journal.
- Gerber, S. et al. (2022). *The Gerber Statistic: A Robust Co-Movement Measure for Portfolio Optimization.* Journal of Portfolio Management.
- Moskowitz, T., Ooi, Y. H. & Pedersen, L. H. (2012). *Time Series Momentum.* Journal of Financial Economics.
- Chopra, V. K. & Ziemba, W. T. (1993). *The Effect of Errors in Means, Variances, and Covariances on Optimal Portfolio Choice.* JPM.

## Forfattere

Bachelorprojekt, CBS — foråret 2026.

## Licens

Se [LICENSE](LICENSE). Data i `data/` er underlagt de respektive dataleverandørers
betingelser og må ikke videredistribueres uden tilladelse.
