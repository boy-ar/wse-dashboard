# =============================================================================
# Polish Banking Sector Analysis — KNF Data
# Source: Komisja Nadzoru Finansowego (knf.gov.pl)
# =============================================================================

library(tidyverse)
library(readxl)
library(lubridate)
library(scales)
library(ggplot2)
library(patchwork)
library(janitor)
library(httr)
library(glue)

# =============================================================================
# 1. CONFIGURATION
# =============================================================================

KNF_BASE_URL  <- "https://www.knf.gov.pl"
OUTPUT_DIR    <- "output"
DATA_DIR      <- "data"

dir.create(OUTPUT_DIR, showWarnings = FALSE)
dir.create(DATA_DIR,   showWarnings = FALSE)

# KNF publishes monthly banking sector data (Dane miesięczne sektora bankowego)
# Available at: https://www.knf.gov.pl/opracowania_i_analizy/banki/dane_o_rynku
# The files below are the typical sheet/column naming used in KNF Excel reports.
# Update `KNF_FILE` to the path of the downloaded .xlsx from knf.gov.pl.

KNF_FILE <- file.path(DATA_DIR, "knf_banking_data.xlsx")

# =============================================================================
# 2. DATA LOADING
# =============================================================================

# --- 2a. Load from local KNF Excel file (primary path) ----------------------

load_knf_excel <- function(path) {
  if (!file.exists(path)) {
    message("KNF Excel file not found at '", path, "'.")
    message("Download the monthly data file from:")
    message("  https://www.knf.gov.pl/opracowania_i_analizy/banki/dane_o_rynku")
    message("Save it as: ", path)
    message("\nFalling back to synthetic demo data.\n")
    return(NULL)
  }

  sheets <- excel_sheets(path)
  message("Found sheets: ", paste(sheets, collapse = ", "))

  raw <- map(sheets, ~ read_excel(path, sheet = .x, skip = 1)) |>
    set_names(sheets)
  raw
}

# --- 2b. Synthetic demo data (used when no Excel file is present) -----------

generate_demo_data <- function(n_months = 60) {
  set.seed(42)
  dates <- seq(as.Date("2020-01-01"), by = "month", length.out = n_months)

  tibble(
    date                  = dates,
    # Balance sheet (PLN mln)
    total_assets          = 1_800_000 * cumprod(1 + rnorm(n_months, 0.004, 0.003)),
    loans_to_customers    = 1_100_000 * cumprod(1 + rnorm(n_months, 0.003, 0.004)),
    deposits_from_clients =   900_000 * cumprod(1 + rnorm(n_months, 0.004, 0.003)),
    equity                =   200_000 * cumprod(1 + rnorm(n_months, 0.002, 0.002)),
    # P&L (PLN mln, annualised)
    net_interest_income   =    35_000 + cumsum(rnorm(n_months, 100,  500)),
    net_fee_income        =    12_000 + cumsum(rnorm(n_months,  50,  200)),
    operating_costs       =    22_000 + cumsum(rnorm(n_months,  60,  300)),
    net_profit            =    15_000 + cumsum(rnorm(n_months,  80,  400)),
    # Quality & capital (%)
    npl_ratio             = pmax(0.01, 0.055 + cumsum(rnorm(n_months, -0.0003, 0.001))),
    coverage_ratio        = pmin(0.99, 0.65  + cumsum(rnorm(n_months,  0.0002, 0.003))),
    car_ratio             = pmax(0.10, 0.185 + cumsum(rnorm(n_months,  0.0001, 0.002))),
    tier1_ratio           = pmax(0.08, 0.160 + cumsum(rnorm(n_months,  0.0001, 0.002))),
    # Liquidity (%)
    lcr                   = pmax(1.00, 1.80  + cumsum(rnorm(n_months,  0.001,  0.02))),
    loan_to_deposit       = loans_to_customers / deposits_from_clients,
    # Profitability (%)
    roa                   = net_profit / total_assets,
    roe                   = net_profit / equity,
    nim                   = net_interest_income / total_assets,
    cost_to_income        = operating_costs / (net_interest_income + net_fee_income)
  )
}

# =============================================================================
# 3. DATA PREPARATION
# =============================================================================

raw_sheets <- load_knf_excel(KNF_FILE)

if (is.null(raw_sheets)) {
  banking <- generate_demo_data()
  data_source <- "Synthetic demo data (replace with KNF .xlsx)"
} else {
  # ---- Adapt this block to the actual KNF column names ----
  # KNF monthly aggregate report typically has a sheet named something like
  # "Dane miesięczne" with Polish column headers. Example mapping:
  #
  # "Aktywa ogółem"                -> total_assets
  # "Kredyty dla sektora niefinans."-> loans_to_customers
  # "Depozyty sektora niefinans."  -> deposits_from_clients
  # "Wynik z tytułu odsetek"       -> net_interest_income
  # "Wynik finansowy netto"        -> net_profit
  # "Współczynnik wypłacalności"   -> car_ratio
  # "NPL"                          -> npl_ratio

  main_sheet <- raw_sheets[[1]] |> clean_names()

  banking <- main_sheet |>
    rename_with(~ case_when(
      str_detect(.x, "aktywa")          ~ "total_assets",
      str_detect(.x, "kredyt")          ~ "loans_to_customers",
      str_detect(.x, "depozyt")         ~ "deposits_from_clients",
      str_detect(.x, "kapital|equity")  ~ "equity",
      str_detect(.x, "odset")           ~ "net_interest_income",
      str_detect(.x, "prowizj|oplat")   ~ "net_fee_income",
      str_detect(.x, "koszty")          ~ "operating_costs",
      str_detect(.x, "wynik.*netto")    ~ "net_profit",
      str_detect(.x, "npl")             ~ "npl_ratio",
      str_detect(.x, "pokrycie")        ~ "coverage_ratio",
      str_detect(.x, "wyplacalnosci")   ~ "car_ratio",
      str_detect(.x, "tier1|kapital_1") ~ "tier1_ratio",
      str_detect(.x, "lcr")             ~ "lcr",
      str_detect(.x, "data|period|rok") ~ "date",
      TRUE                               ~ .x
    )) |>
    mutate(date = as_date(date)) |>
    arrange(date) |>
    mutate(
      loan_to_deposit = loans_to_customers / deposits_from_clients,
      roa             = net_profit / total_assets,
      roe             = net_profit / equity,
      nim             = net_interest_income / total_assets,
      cost_to_income  = operating_costs / (net_interest_income + net_fee_income)
    )

  data_source <- glue("KNF file: {basename(KNF_FILE)}")
}

message("Data source: ", data_source)
message("Period covered: ", min(banking$date), " to ", max(banking$date))
message("Observations: ", nrow(banking))

# =============================================================================
# 4. KEY METRICS SUMMARY
# =============================================================================

latest        <- tail(banking, 1)
year_ago      <- banking |> filter(date == max(date) %m-% months(12)) |> slice(1)
five_year_ago <- banking |> filter(date == max(date) %m-% months(60)) |> slice(1)

summarise_metric <- function(current, prior, label, unit = "PLN mln", pct = FALSE) {
  change_yoy <- (current - prior) / abs(prior) * 100
  fmt_val    <- if (pct) scales::percent(current, 0.01) else scales::number(current, big.mark = " ", accuracy = 1)
  tibble(
    metric    = label,
    unit      = unit,
    current   = fmt_val,
    yoy_change = glue("{round(change_yoy, 1)}%")
  )
}

metrics_snapshot <- bind_rows(
  summarise_metric(latest$total_assets,       year_ago$total_assets,       "Total Assets"),
  summarise_metric(latest$loans_to_customers, year_ago$loans_to_customers, "Loans to Customers"),
  summarise_metric(latest$deposits_from_clients, year_ago$deposits_from_clients, "Customer Deposits"),
  summarise_metric(latest$equity,             year_ago$equity,             "Equity"),
  summarise_metric(latest$net_profit,         year_ago$net_profit,         "Net Profit"),
  summarise_metric(latest$npl_ratio,          year_ago$npl_ratio,          "NPL Ratio",        unit = "%", pct = TRUE),
  summarise_metric(latest$car_ratio,          year_ago$car_ratio,          "CAR",              unit = "%", pct = TRUE),
  summarise_metric(latest$lcr,               year_ago$lcr,                "LCR",              unit = "x"),
  summarise_metric(latest$roa,               year_ago$roa,                "RoA",              unit = "%", pct = TRUE),
  summarise_metric(latest$roe,               year_ago$roe,                "RoE",              unit = "%", pct = TRUE),
  summarise_metric(latest$cost_to_income,    year_ago$cost_to_income,     "Cost-to-Income",   unit = "%", pct = TRUE),
)

cat("\n========== POLISH BANKING SECTOR — SNAPSHOT (", format(latest$date, "%b %Y"), ") ==========\n")
print(metrics_snapshot, n = Inf)

# =============================================================================
# 5. VISUALISATIONS
# =============================================================================

theme_knf <- function() {
  theme_minimal(base_size = 11) +
    theme(
      plot.title       = element_text(face = "bold", size = 12),
      plot.subtitle    = element_text(colour = "grey50", size = 9),
      axis.title.x     = element_blank(),
      panel.grid.minor = element_blank(),
      strip.text       = element_text(face = "bold"),
      legend.position  = "bottom"
    )
}

PLN_B <- 1e3   # divide PLN mln by this to get PLN mld (billions)

# ---- 5a. Balance sheet growth -----------------------------------------------

p_balance <- banking |>
  select(date, total_assets, loans_to_customers, deposits_from_clients) |>
  pivot_longer(-date, names_to = "item", values_to = "value") |>
  mutate(
    value = value / PLN_B,
    item  = recode(item,
      total_assets           = "Total Assets",
      loans_to_customers     = "Loans",
      deposits_from_clients  = "Deposits"
    )
  ) |>
  ggplot(aes(date, value, colour = item)) +
  geom_line(linewidth = 1) +
  scale_y_continuous(labels = label_number(suffix = " B", big.mark = " ")) +
  scale_colour_manual(values = c("#003087", "#c8102e", "#009639"), name = NULL) +
  labs(
    title    = "Balance Sheet (PLN)",
    subtitle = "Total assets, loans, and deposits"
  ) +
  theme_knf()

# ---- 5b. Asset quality -------------------------------------------------------

p_quality <- banking |>
  select(date, npl_ratio, coverage_ratio) |>
  pivot_longer(-date) |>
  mutate(name = recode(name,
    npl_ratio      = "NPL Ratio",
    coverage_ratio = "Coverage Ratio"
  )) |>
  ggplot(aes(date, value, colour = name)) +
  geom_line(linewidth = 1) +
  scale_y_continuous(labels = percent_format(1)) +
  scale_colour_manual(values = c("#f4a81d", "#c8102e"), name = NULL) +
  labs(
    title    = "Asset Quality",
    subtitle = "NPL ratio and provision coverage"
  ) +
  theme_knf()

# ---- 5c. Capital adequacy ---------------------------------------------------

p_capital <- banking |>
  select(date, car_ratio, tier1_ratio) |>
  pivot_longer(-date) |>
  mutate(name = recode(name,
    car_ratio   = "Total CAR",
    tier1_ratio = "Tier 1 Ratio"
  )) |>
  ggplot(aes(date, value, colour = name)) +
  geom_line(linewidth = 1) +
  geom_hline(yintercept = 0.08, linetype = "dashed", colour = "grey60", linewidth = 0.5) +
  annotate("text", x = min(banking$date), y = 0.082, label = "Min. 8%",
           hjust = 0, size = 3, colour = "grey50") +
  scale_y_continuous(labels = percent_format(1)) +
  scale_colour_manual(values = c("#003087", "#009639"), name = NULL) +
  labs(
    title    = "Capital Adequacy",
    subtitle = "CAR and Tier 1 ratio vs. regulatory minimum"
  ) +
  theme_knf()

# ---- 5d. Profitability -------------------------------------------------------

p_profitability <- banking |>
  select(date, roa, roe) |>
  pivot_longer(-date) |>
  mutate(name = recode(name, roa = "RoA", roe = "RoE")) |>
  ggplot(aes(date, value, colour = name)) +
  geom_line(linewidth = 1) +
  scale_y_continuous(labels = percent_format(0.1)) +
  scale_colour_manual(values = c("#003087", "#c8102e"), name = NULL) +
  labs(
    title    = "Profitability",
    subtitle = "Return on assets and return on equity"
  ) +
  theme_knf()

# ---- 5e. Net profit (bar) ---------------------------------------------------

p_profit_bar <- banking |>
  mutate(year = year(date)) |>
  group_by(year) |>
  summarise(net_profit = sum(net_profit, na.rm = TRUE) / PLN_B, .groups = "drop") |>
  ggplot(aes(year, net_profit, fill = net_profit > 0)) +
  geom_col(show.legend = FALSE) +
  scale_fill_manual(values = c("TRUE" = "#009639", "FALSE" = "#c8102e")) +
  scale_y_continuous(labels = label_number(suffix = " B PLN")) +
  scale_x_continuous(breaks = scales::breaks_pretty()) +
  labs(
    title    = "Annual Net Profit",
    subtitle = "PLN billions"
  ) +
  theme_knf()

# ---- 5f. Loan-to-deposit & NIM ----------------------------------------------

p_ratios <- banking |>
  select(date, loan_to_deposit, nim) |>
  pivot_longer(-date) |>
  mutate(name = recode(name,
    loan_to_deposit = "Loan-to-Deposit",
    nim             = "NIM"
  )) |>
  ggplot(aes(date, value, colour = name)) +
  geom_line(linewidth = 1) +
  scale_y_continuous(labels = percent_format(1)) +
  scale_colour_manual(values = c("#003087", "#f4a81d"), name = NULL) +
  labs(
    title    = "Loan-to-Deposit & Net Interest Margin",
    subtitle = "Liquidity and margin trends"
  ) +
  theme_knf()

# ---- 5g. Cost-to-income -----------------------------------------------------

p_cir <- banking |>
  ggplot(aes(date, cost_to_income)) +
  geom_line(colour = "#003087", linewidth = 1) +
  geom_hline(yintercept = 0.60, linetype = "dashed", colour = "grey60") +
  annotate("text", x = min(banking$date), y = 0.615, label = "60% benchmark",
           hjust = 0, size = 3, colour = "grey50") +
  scale_y_continuous(labels = percent_format(1)) +
  labs(
    title    = "Cost-to-Income Ratio",
    subtitle = "Operational efficiency"
  ) +
  theme_knf()

# ---- Combine into dashboard -------------------------------------------------

dashboard <- (p_balance | p_quality) /
             (p_capital | p_profitability) /
             (p_profit_bar | p_ratios | p_cir) +
  plot_annotation(
    title    = "Polish Banking Sector — KNF Dashboard",
    subtitle = glue("Source: {data_source} | As of {format(latest$date, '%B %Y')}"),
    theme    = theme(
      plot.title    = element_text(size = 16, face = "bold"),
      plot.subtitle = element_text(size = 10, colour = "grey50")
    )
  )

ggsave(
  filename = file.path(OUTPUT_DIR, "knf_banking_dashboard.png"),
  plot     = dashboard,
  width    = 18, height = 14, dpi = 150
)

message("Dashboard saved to: ", file.path(OUTPUT_DIR, "knf_banking_dashboard.png"))

# =============================================================================
# 6. TREND ANALYSIS
# =============================================================================

# Year-over-year changes for key indicators
yoy_trends <- banking |>
  arrange(date) |>
  mutate(
    across(
      c(total_assets, loans_to_customers, deposits_from_clients,
        net_profit, npl_ratio, car_ratio),
      ~ (.x - lag(.x, 12)) / abs(lag(.x, 12)),
      .names = "{.col}_yoy"
    )
  ) |>
  filter(!is.na(total_assets_yoy))

cat("\n--- YoY Change (latest 12 months) ---\n")
yoy_trends |>
  tail(1) |>
  select(date, ends_with("_yoy")) |>
  pivot_longer(-date) |>
  mutate(
    name  = str_remove(name, "_yoy"),
    value = percent(value, 0.1)
  ) |>
  print(n = Inf)

# =============================================================================
# 7. STRESS INDICATORS
# =============================================================================

stress_flags <- banking |>
  tail(1) |>
  transmute(
    date,
    npl_elevated    = npl_ratio > 0.05,
    car_thin        = car_ratio < 0.12,
    lcr_low         = lcr < 1.10,
    roe_weak        = roe < 0.05,
    cir_high        = cost_to_income > 0.65,
    ltd_elevated    = loan_to_deposit > 1.00
  ) |>
  pivot_longer(-date, names_to = "indicator", values_to = "flag") |>
  mutate(status = if_else(flag, "WARNING", "OK"))

cat("\n--- Stress Indicator Flags ---\n")
print(stress_flags |> select(indicator, status), n = Inf)

# =============================================================================
# 8. EXPORT SUMMARY TABLE
# =============================================================================

summary_export <- banking |>
  select(
    date, total_assets, loans_to_customers, deposits_from_clients, equity,
    net_profit, npl_ratio, coverage_ratio, car_ratio, tier1_ratio,
    lcr, roa, roe, nim, cost_to_income, loan_to_deposit
  )

write_csv(summary_export, file.path(OUTPUT_DIR, "knf_banking_summary.csv"))
message("Summary CSV saved to: ", file.path(OUTPUT_DIR, "knf_banking_summary.csv"))

message("\nAnalysis complete.")
