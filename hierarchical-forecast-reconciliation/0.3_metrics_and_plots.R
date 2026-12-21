# ==============================================================================
# 03_metrics_and_plots.R
# Evaluates walk-forward accuracy & exact aggregation coherence ($0.00 check)
# Exports:
#   - artifacts/level_accuracy_summary.csv
#   - artifacts/coherence_check.csv
#   - artifacts/fig1_hierarchy_overview.png
#   - artifacts/fig2_mape_by_level.png
#   - artifacts/fig3_reconciliation_gap.png
#   - artifacts/fig4_12m_budget_rollup.png
# ==============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
  library(tsibble)
  library(scales)
  library(lubridate)
})

dir.create("artifacts", showWarnings = FALSE, recursive = TRUE)

# 1. Load data
hierarchy_ts   <- readRDS("data/hierarchy_ts.rds")
backtest_df    <- readRDS("data/backtest_forecasts.rds")
forward_12m_df <- readRDS("data/forward_12m_fc.rds")

method_labels <- c(
  "base" = "Base (Siloed)",
  "bu"   = "Bottom-Up",
  "td"   = "Top-Down",
  "ols"  = "OLS",
  "mint" = "MinT (Shrinkage)"
)

method_palette <- c(
  "Base (Siloed)"    = "#7F8C8D",
  "Bottom-Up"        = "#E67E22",
  "Top-Down"         = "#C0392B",
  "OLS"              = "#2980B9",
  "MinT (Shrinkage)" = "#1E8449"
)

theme_fpa <- theme_minimal(base_size = 11) +
  theme(
    plot.title       = element_text(face = "bold", size = 13, color = "#1C2833"),
    plot.subtitle    = element_text(size = 10, color = "#566573", margin = margin(b = 8)),
    plot.caption     = element_text(size = 8.5, color = "#7F8C8D"),
    strip.text       = element_text(face = "bold", size = 10),
    legend.position  = "bottom",
    legend.title     = element_blank(),
    panel.grid.minor = element_blank()
  )

# 2. Export accuracy summary table (horizons h = 1, 3, 6, 12 + combined)
acc_by_h <- backtest_df %>%
  filter(h %in% c(1, 3, 6, 12)) %>%
  group_by(level, method, h) %>%
  summarise(
    n_forecasts = n(),
    mape        = round(mean(ape) * 100, 2),
    rmse        = round(sqrt(mean(error^2)), 2),
    mpe         = round(mean(pct_error) * 100, 2),
    cum_abs_err = round(sum(abs_error), 1),
    .groups     = "drop"
  ) %>%
  mutate(h = as.character(h))

acc_all <- backtest_df %>%
  filter(h %in% c(1, 3, 6, 12)) %>%
  group_by(level, method) %>%
  summarise(
    n_forecasts = n(),
    mape        = round(mean(ape) * 100, 2),
    rmse        = round(sqrt(mean(error^2)), 2),
    mpe         = round(mean(pct_error) * 100, 2),
    cum_abs_err = round(sum(abs_error), 1),
    .groups     = "drop"
  ) %>%
  mutate(h = "All (1,3,6,12)")

accuracy_summary <- bind_rows(acc_all, acc_by_h) %>%
  mutate(
    method_label = recode(method, !!!method_labels),
    level        = factor(level, levels = c("Total", "Region", "Product"))
  ) %>%
  arrange(level, h, mape)

write_csv(accuracy_summary, "artifacts/level_accuracy_summary.csv")

# 3. Hard coherence check: |Total - sum(Regions)| and |Region - sum(Products)|
tot_fc <- backtest_df %>%
  filter(level == "Total") %>%
  select(origin, target_month, h, method, total_fc = fc)

reg_sum_fc <- backtest_df %>%
  filter(level == "Region") %>%
  group_by(origin, target_month, h, method) %>%
  summarise(sum_regions_fc = sum(fc), .groups = "drop")

reg_fc <- backtest_df %>%
  filter(level == "Region") %>%
  select(origin, target_month, h, method, region_lbl, region_fc = fc)

prod_sum_fc <- backtest_df %>%
  filter(level == "Product") %>%
  group_by(origin, target_month, h, method, region_lbl) %>%
  summarise(sum_products_fc = sum(fc), .groups = "drop")

top_gaps <- tot_fc %>%
  inner_join(reg_sum_fc, by = c("origin", "target_month", "h", "method")) %>%
  mutate(gap_total_vs_regions = abs(total_fc - sum_regions_fc))

mid_gaps <- reg_fc %>%
  inner_join(prod_sum_fc, by = c("origin", "target_month", "h", "method", "region_lbl")) %>%
  mutate(gap_region_vs_products = abs(region_fc - sum_products_fc))

coherence_check <- top_gaps %>%
  group_by(method) %>%
  summarise(
    max_total_region_gap_k  = round(max(gap_total_vs_regions), 4),
    mean_total_region_gap_k = round(mean(gap_total_vs_regions), 2),
    .groups = "drop"
  ) %>%
  left_join(
    mid_gaps %>%
      group_by(method) %>%
      summarise(
        max_region_prod_gap_k  = round(max(gap_region_vs_products), 4),
        mean_region_prod_gap_k = round(mean(gap_region_vs_products), 2),
        .groups = "drop"
      ),
    by = "method"
  ) %>%
  mutate(method_label = recode(method, !!!method_labels)) %>%
  select(method, method_label, everything())

write_csv(coherence_check, "artifacts/coherence_check.csv")

# 4. Figure 1: Historical Hierarchy Overview (Total + Regions)
hist_plot_df <- hierarchy_ts %>%
  as_tibble() %>%
  filter(is_aggregated(product_line)) %>%
  mutate(
    date   = as.Date(month),
    series = if_else(is_aggregated(region), "Consolidated Total", as.character(region)),
    panel  = if_else(is_aggregated(region), "Level 0: Consolidated Total", "Level 1: Regional Breakdown")
  )

p1 <- ggplot(hist_plot_df, aes(x = date, y = sales / 1000, color = series)) +
  geom_line(linewidth = 0.9) +
  geom_vline(xintercept = as.Date("2024-07-01"), linetype = "dashed", color = "#C0392B", linewidth = 0.6) +
  facet_wrap(~panel, scales = "free_y", ncol = 1) +
  scale_y_continuous(labels = dollar_format(suffix = "M")) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  scale_color_manual(values = c(
    "Consolidated Total" = "#1C2833",
    "Midwest"            = "#2980B9",
    "South"              = "#1E8449",
    "West"               = "#D35400"
  )) +
  labs(
    title    = "Synthetic B2B Distribution Sales Hierarchy (2020–2026)",
    subtitle = "Dashed line marks Jul 2024 localized West / Specialty demand shock",
    x = NULL, y = "Monthly Revenue ($M)",
    caption  = "Source: Seeded 3-level synthetic B2B panel (84 months, exact $0.00 historical tie-out)"
  ) +
  theme_fpa

ggsave("artifacts/fig1_hierarchy_overview.png", p1, width = 9, height = 5.5, dpi = 300, bg = "white")

# 5. Figure 2: MAPE Comparison Across Hierarchy Levels
p2_df <- acc_all %>%
  mutate(
    method_label = factor(recode(method, !!!method_labels), levels = names(method_palette)),
    level        = factor(level, levels = c("Total", "Region", "Product"))
  )

p2 <- ggplot(p2_df, aes(x = method_label, y = mape, fill = method_label)) +
  geom_col(width = 0.65, show.legend = FALSE) +
  geom_text(aes(label = sprintf("%.2f%%", mape)), vjust = -0.4, size = 3.2, fontface = "bold") +
  facet_wrap(~level, scales = "free_y", nrow = 1) +
  scale_fill_manual(values = method_palette) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.16))) +
  labs(
    title    = "Out-of-Sample Forecast Accuracy by Hierarchy Level (MAPE %)",
    subtitle = "Evaluated across 36 causal walk-forward origins (horizons h = 1, 3, 6, 12)",
    x = NULL, y = "Mean Absolute Percentage Error (%)",
    caption  = "MinT (Shrinkage) achieves lowest error at Region & Product levels while preserving $0.00 coherence"
  ) +
  theme_fpa +
  theme(
    axis.text.x = element_text(angle = 28, hjust = 1, size = 8.5),
    plot.margin = margin(t = 5, r = 10, b = 5, l = 25)
  )

ggsave("artifacts/fig2_mape_by_level.png", p2, width = 10, height = 4.8, dpi = 300, bg = "white")

# 6. Figure 3: Siloed Base Reconciliation Gap ($) vs. MinT ($0.00) at h = 1
gap_h1 <- top_gaps %>%
  filter(h == 1, method %in% c("base", "mint")) %>%
  mutate(
    date         = as.Date(target_month),
    method_label = recode(method, !!!method_labels)
  )

p3 <- ggplot(gap_h1, aes(x = date, y = gap_total_vs_regions, color = method_label)) +
  geom_line(linewidth = 0.95) +
  geom_point(size = 1.8) +
  scale_y_continuous(labels = dollar_format(suffix = "K")) +
  scale_x_date(date_breaks = "6 months", date_labels = "%b %Y") +
  scale_color_manual(values = c(
    "Base (Siloed)"    = "#C0392B",
    "MinT (Shrinkage)" = "#1E8449"
  )) +
  labs(
    title    = "Monthly Budget Tie-Out Gap: |Consolidated Total - Sum(Regions)|",
    subtitle = "1-step-ahead walk-forward forecasts (2024–2026); siloed ETS forecasts fail to add up",
    x = NULL, y = "Absolute Tie-Out Discrepancy ($K)",
    caption  = "MinT guarantees exact $0.00 coherence across all levels at every close cycle"
  ) +
  theme_fpa

ggsave("artifacts/fig3_reconciliation_gap.png", p3, width = 9, height = 4.6, dpi = 300, bg = "white")

# 7. Figure 4: Coherent 2027 12-Month Forward Budget Roll-Up (MinT)
fwd_reg <- forward_12m_df %>%
  filter(method == "mint", level == "Region") %>%
  mutate(date = as.Date(target_month))

fwd_tot <- forward_12m_df %>%
  filter(method == "mint", level == "Total") %>%
  mutate(date = as.Date(target_month))

p4 <- ggplot() +
  geom_col(data = fwd_reg, aes(x = date, y = fc / 1000, fill = region_lbl), width = 22, alpha = 0.88) +
  geom_line(data = fwd_tot, aes(x = date, y = fc / 1000, group = 1), color = "#1C2833", linewidth = 1.1) +
  geom_point(data = fwd_tot, aes(x = date, y = fc / 1000), color = "#1C2833", size = 2.2) +
  scale_y_continuous(labels = dollar_format(suffix = "M")) +
  scale_x_date(date_breaks = "1 month", date_labels = "%b") +
  scale_fill_manual(values = c("Midwest" = "#2980B9", "South" = "#1E8449", "West" = "#D35400")) +
  labs(
    title    = "FY2027 Coherent 12-Month Budget Roll-Up (MinT Shrinkage)",
    subtitle = "Stacked regional forecasts tie out exactly ($0.00 gap) to the consolidated Total line",
    x = "2027 Planning Month", y = "Projected Monthly Revenue ($M)",
    caption  = sprintf("FY2027 Consolidated Total Forecast: %s",
                       dollar(sum(fwd_tot$fc) / 1000, accuracy = 0.01, suffix = "M"))
  ) +
  theme_fpa

ggsave("artifacts/fig4_12m_budget_rollup.png", p4, width = 9, height = 4.8, dpi = 300, bg = "white")

# 8. Console audit printout
cat("=== Script 03 Complete ===\n\n")
cat("--- Coherence Audit ($K) ---\n")
print(coherence_check, n = 10)
cat("\n--- Artifacts Generated ---\n")
print(list.files("artifacts"))