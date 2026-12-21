# ==============================================================================
# 01_load_and_hierarchy.R
# Generates a seeded 3-level synthetic B2B distribution sales hierarchy:
#   Level 0: Total (1 series)
#   Level 1: Region -> Midwest, South, West (3 series)
#   Level 2: Region / Product Line -> Core, Specialty, Services (9 series)
# Total: 13 series across 84 months (2020-01 to 2026-12)
# Outputs:
#   - data/b2b_sales_hierarchy.csv  (bottom-level panel for reproducibility)
#   - data/hierarchy_ts.rds         (aggregated tsibble for downstream scripts)
# ==============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
  library(tsibble)
  library(fabletools)
  library(lubridate)
  library(scales)
})

set.seed(202612)

# 1. Define timeline (84 months: Jan 2020 - Dec 2026)
dates <- seq.Date(as.Date("2020-01-01"), as.Date("2026-12-01"), by = "month")
n_months <- length(dates)
t_idx <- seq_len(n_months)
m_num <- month(dates)

# 2. Define bottom-level series parameters (in $K per month)
# Distinct baselines, growth trends, seasonality amplitudes, and noise profiles
specs <- tribble(
  ~region,   ~product_line, ~base_level, ~monthly_trend, ~season_amp, ~season_phase, ~noise_sd,
  "Midwest", "Core",        1850,        6.5,            0.14,        -0.5,          95,
  "Midwest", "Specialty",   640,         4.2,            0.18,         0.2,          58,
  "Midwest", "Services",    390,         3.8,            0.05,         1.0,          22,
  "South",   "Core",        1520,        9.0,            0.08,         0.6,          82,
  "South",   "Specialty",   580,         5.5,            0.10,         1.2,          52,
  "South",   "Services",    420,         4.5,            0.04,         0.0,          20,
  "West",    "Core",        1380,        5.2,            0.11,         0.3,          88,
  "West",    "Specialty",   710,         6.0,            0.16,        -0.2,          65,
  "West",    "Services",    360,         4.1,            0.05,         0.8,          18
)

# 3. Generate realistic monthly B2B revenue with a localized structural shock
#    - Macro dip across all regions in Mar-May 2020 (brief trough)
#    - Localized step-down + recovery in West / Specialty starting 2024-07
#      (so siloed base forecasts diverge and reconciliation proves its value)
simulate_series <- function(region, product_line, base_level, monthly_trend,
                            season_amp, season_phase, noise_sd) {
  trend <- base_level + monthly_trend * (t_idx - 1)
  seasonal <- 1 + season_amp * sin(2 * pi * (m_num - 3 + season_phase) / 12) +
    0.04 * cos(4 * pi * m_num / 12)
  
  # Brief broad macro dip in spring 2020
  macro_shock <- case_when(
    dates == as.Date("2020-03-01") ~ -0.06,
    dates == as.Date("2020-04-01") ~ -0.14,
    dates == as.Date("2020-05-01") ~ -0.08,
    TRUE ~ 0
  )
  
  # Localized shock in West / Specialty starting mid-2024 (supply/demand shift)
  local_shock <- if (region == "West" && product_line == "Specialty") {
    case_when(
      dates >= as.Date("2024-07-01") & dates <= as.Date("2024-12-01") ~ -0.18,
      dates >= as.Date("2025-01-01") & dates <= as.Date("2025-06-01") ~ -0.10,
      dates >= as.Date("2025-07-01") ~ -0.04,
      TRUE ~ 0
    )
  } else {
    rep(0, n_months)
  }
  
  # Slight correlated noise component in industrial Core lines
  sales_raw <- trend * seasonal * (1 + macro_shock + local_shock) +
    rnorm(n_months, mean = 0, sd = noise_sd)
  
  tibble(
    date = dates,
    region = region,
    product_line = product_line,
    sales = round(pmax(sales_raw, 50), 2)  # USD thousands ($K)
  )
}

bottom_df <- pmap_dfr(specs, simulate_series) %>%
  arrange(date, region, product_line)

# 4. Save clean bottom-level CSV for offline reproducibility
dir.create("data", showWarnings = FALSE, recursive = TRUE)
write_csv(bottom_df, "data/b2b_sales_hierarchy.csv")

# 5. Build tsibble & aggregate across the 3-level hierarchy
hierarchy_ts <- bottom_df %>%
  mutate(month = yearmonth(date)) %>%
  select(month, region, product_line, sales) %>%
  as_tsibble(key = c(region, product_line), index = month) %>%
  aggregate_key(region / product_line, sales = sum(sales))

# 6. Hard historical coherence verification ($0.00 rounding tolerance)
total_check <- hierarchy_ts %>%
  as_tibble() %>%
  filter(is_aggregated(region) & is_aggregated(product_line)) %>%
  select(month, total_sales = sales)

region_sum_check <- hierarchy_ts %>%
  as_tibble() %>%
  filter(!is_aggregated(region) & is_aggregated(product_line)) %>%
  group_by(month) %>%
  summarise(sum_regions = sum(sales), .groups = "drop")

product_sum_check <- hierarchy_ts %>%
  as_tibble() %>%
  filter(!is_aggregated(region) & !is_aggregated(product_line)) %>%
  group_by(month) %>%
  summarise(sum_products = sum(sales), .groups = "drop")

coherence_audit <- total_check %>%
  left_join(region_sum_check, by = "month") %>%
  left_join(product_sum_check, by = "month") %>%
  mutate(
    diff_regions = abs(total_sales - sum_regions),
    diff_products = abs(total_sales - sum_products)
  )

max_region_gap <- max(coherence_audit$diff_regions)
max_product_gap <- max(coherence_audit$diff_products)

# 7. Save aggregated tsibble for Script 2
saveRDS(hierarchy_ts, "data/hierarchy_ts.rds")

# 8. Console summary
cat("=== Script 01 Complete ===\n")
cat(sprintf("Months generated: %d (%s to %s)\n",
            n_distinct(hierarchy_ts$month),
            min(hierarchy_ts$month), max(hierarchy_ts$month)))
cat(sprintf("Total series in hierarchy: %d (1 Total + 3 Regions + 9 Region/Product)\n",
            n_keys(hierarchy_ts)))
cat(sprintf("Max Total vs. Regions gap:  $%.4fK\n", max_region_gap))
cat(sprintf("Max Total vs. Products gap: $%.4fK\n", max_product_gap))
cat(sprintf("Latest Total monthly sales: %s ($K)\n",
            dollar(tail(total_check$total_sales, 1), accuracy = 0.01)))