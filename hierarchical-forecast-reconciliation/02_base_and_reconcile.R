# ==============================================================================
# 02_base_and_reconcile.R
# Strictly causal walk-forward backtest (36 origins: 2023 Dec - 2026 Nov)
# Models:
#   - base : Independent un-reconciled ETS(sales)
#   - bu   : Bottom-Up reconciliation
#   - td   : Top-Down reconciliation (average historical proportions)
#   - ols  : Ordinary Least Squares reconciliation
#   - mint : Minimum Trace (MinT) optimal reconciliation with covariance shrinkage
# Outputs:
#   - data/backtest_forecasts.rds  (out-of-sample forecasts + actuals)
#   - data/forward_12m_fc.rds      (2027 Jan - 2027 Dec coherent budget roll-up)
# ==============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
  library(tsibble)
  library(fable)
  library(fabletools)
})

t0 <- Sys.time()

# 1. Load aggregated hierarchy tsibble
hierarchy_ts <- readRDS("data/hierarchy_ts.rds")

all_months <- sort(unique(hierarchy_ts$month))
# First 48 months (2020 Jan - 2023 Dec) = initial training window
# Origins: index 48 (2023 Dec) through index 83 (2026 Nov) -> 36 origins
origin_months <- all_months[48:83]

# Helper to tag hierarchy levels cleanly while agg_vec class is still intact
tag_levels <- function(df) {
  df %>%
    mutate(
      level = case_when(
        is_aggregated(region) & is_aggregated(product_line)  ~ "Total",
        !is_aggregated(region) & is_aggregated(product_line) ~ "Region",
        TRUE                                                 ~ "Product"
      ),
      region_lbl  = as.character(region),
      product_lbl = as.character(product_line)
    )
}

# Actuals lookup table for joining out-of-sample realizations
actuals_tbl <- hierarchy_ts %>%
  tag_levels() %>%
  as_tibble() %>%
  select(month, level, region_lbl, product_lbl, actual = sales)

# 2. Causal walk-forward loop
cat(sprintf("Running walk-forward backtest across %d origins...\n", length(origin_months)))

fc_list <- vector("list", length(origin_months))

for (i in seq_along(origin_months)) {
  orig <- origin_months[i]
  train_ts <- hierarchy_ts %>% filter(month <= orig)
  
  fit <- train_ts %>%
    model(base = ETS(sales)) %>%
    reconcile(
      bu   = bottom_up(base),
      td   = top_down(base, method = "average_proportions"),
      ols  = min_trace(base, method = "ols"),
      mint = min_trace(base, method = "mint_shrink")
    )
  
  fc_raw <- fit %>%
    forecast(h = 12) %>%
    tag_levels() %>%
    as_tibble() %>%
    transmute(
      origin      = orig,
      target_month = month,
      h           = as.integer(month - orig),
      method      = .model,
      level,
      region_lbl,
      product_lbl,
      fc          = .mean
    )
  
  fc_list[[i]] <- fc_raw
  
  if (i %% 6 == 0 || i == length(origin_months)) {
    cat(sprintf("  Completed %d / %d origins (last origin: %s)\n",
                i, length(origin_months), as.character(orig)))
  }
}

# Combine and join realized actuals (drops horizons beyond 2026 Dec)
backtest_df <- bind_rows(fc_list) %>%
  inner_join(
    actuals_tbl,
    by = c("target_month" = "month", "level", "region_lbl", "product_lbl")
  ) %>%
  mutate(
    error     = actual - fc,
    abs_error = abs(error),
    pct_error = (actual - fc) / actual,
    ape       = abs(pct_error)
  )

# 3. Fit full-history model (all 84 months) for 2027 12-month forward budget
cat("Fitting full-history model for 2027 12-month forward budget roll-up...\n")
full_fit <- hierarchy_ts %>%
  model(base = ETS(sales)) %>%
  reconcile(
    bu   = bottom_up(base),
    td   = top_down(base, method = "average_proportions"),
    ols  = min_trace(base, method = "ols"),
    mint = min_trace(base, method = "mint_shrink")
  )

forward_12m_df <- full_fit %>%
  forecast(h = 12) %>%
  tag_levels() %>%
  as_tibble() %>%
  transmute(
    target_month = month,
    h            = as.integer(month - max(all_months)),
    method       = .model,
    level,
    region_lbl,
    product_lbl,
    fc           = .mean
  )

# 4. Save outputs for Script 3
saveRDS(backtest_df, "data/backtest_forecasts.rds")
saveRDS(forward_12m_df, "data/forward_12m_fc.rds")

# 5. Quick console preview (MAPE at h = 1, 3, 6, 12 by level & method)
elapsed <- round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1)
cat(sprintf("\n=== Script 02 Complete in %.1f sec ===\n", elapsed))
cat(sprintf("Total out-of-sample forecast rows scored: %s\n\n",
            format(nrow(backtest_df), big.mark = ",")))

preview <- backtest_df %>%
  filter(h %in% c(1, 3, 6, 12)) %>%
  group_by(level, method) %>%
  summarise(
    mape = mean(ape) * 100,
    rmse = sqrt(mean(error^2)),
    mpe  = mean(pct_error) * 100,
    .groups = "drop"
  ) %>%
  arrange(factor(level, levels = c("Total", "Region", "Product")), mape)

print(preview, n = 20)