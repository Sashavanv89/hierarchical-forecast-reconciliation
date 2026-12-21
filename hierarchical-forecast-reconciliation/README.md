# Hierarchical Forecast Reconciliation (`MinT`)

A strictly frequentist, distribution-free R and Quarto portfolio project demonstrating **Minimum Trace (MinT) optimal forecast reconciliation** across a 3-level B2B distribution hierarchy. Built on seeded synthetic data with zero employer IP overlap and exact `$0.00` historical aggregation coherence.

## Key Results

- **Backtest Scope:** 36 strictly causal expanding-window origins (`2023 Dec`–`2026 Nov`) across horizons `h = 1, 3, 6, 12` (23,790 scored forecasts).
- **Tie-Out Elimination:** Siloed `ETS` base forecasts missed Total-vs-Region tie-out by up to **$559K/month** (avg. **$94.4K/month**); `MinT (Shrinkage)` enforces exact **$0.00** coherence across all hierarchy levels.
- **Accuracy Leadership:** `MinT (Shrinkage)` ranks #1 at both **Region (3.02% MAPE)** and **Product (4.80% MAPE)** levels while remaining within 5 bps of Base at **Total (1.90% vs. 1.85%)**.
- **Forward Roll-Up:** Coherent FY2027 12-month forecast totals **$145.60M** across Midwest, South, and West.

## Hierarchy & Methodology

- **Level 0:** Consolidated Total (1 series)
- **Level 1:** Regions — Midwest, South, West (3 series)
- **Level 2:** Region × Product Line — Core, Specialty, Services (9 series)
- **Reconciliation Methods Compared:** Siloed Base `ETS`, Bottom-Up (`bu`), Top-Down (`td`), Ordinary Least Squares (`ols`), and Minimum Trace with covariance shrinkage (`mint`).

## Why Reconciliation Matters (Explainer)

In multi-entity FP&A and public-sector budgeting, teams often run separate time-series models for consolidated revenue, regions, and product lines. Those siloed forecasts rarely agree—leaving finance to manually plug variances before board or legislative sign-off.

Every coherent hierarchy satisfies $\tilde{y} = S G \hat{y}$, where $\hat{y}$ is the vector of base forecasts, $S$ is the summing matrix encoding parent–child roll-ups, and $G$ maps base forecasts back into the coherent subspace:

- **Bottom-Up (`bu`):** Sums bottom-level forecasts. Ties out to `$0.00`, but high-variance line items can degrade consolidated accuracy (`2.11%` MAPE at Total)[cite: 13, 19].
- **Top-Down (`td`):** Allocates a top-level forecast using historical shares. Ties out to `$0.00`, but stale weights distort localized shocks (`7.68%` MAPE at Product)[cite: 13, 19].
- **OLS (`ols`):** Projects base forecasts equally without accounting for scale or cross-series error correlation.
- **MinT Shrinkage (`mint`):** Estimates shrunk error covariances across the hierarchy so noisier series are dampened more heavily than cleaner ones—delivering exact `$0.00` tie-out with top Region (`3.02%`) and Product (`4.80%`) accuracy while staying within 5 bps of Base at Total (`1.90%` vs. `1.85%`)[cite: 9, 13, 15, 19].

### Practical Caveats

- **Synthetic benchmark:** Seeded (`202612`) to avoid employer IP overlap; real ERP/GL feeds add calendar quirks, returns, and FX/intercompany eliminations.
- **Point-focus in deck:** The 7-slide brief highlights point coherence and MAPE/RMSE; interval coverage calibration is left as a natural follow-on extension[cite: 14, 15, 19].

## Repository Structure

```text
hierarchical-forecast-reconciliation/
├── R/
│   ├── 01_load_and_hierarchy.R      # Seeded 3-level B2B panel & tsibble aggregation
│   ├── 02_base_and_reconcile.R      # Walk-forward ETS + BU, TD, OLS, MinT reconciliation
│   └── 03_metrics_and_plots.R       # Coherence/accuracy CSVs & ggplot2 artifacts
├── data/
│   └── b2b_sales_hierarchy.csv      # Reproducible bottom-level monthly panel
├── artifacts/
│   ├── level_accuracy_summary.csv
│   ├── coherence_check.csv
│   ├── fig1_hierarchy_overview.png
│   ├── fig2_mape_by_level.png
│   ├── fig3_reconciliation_gap.png
│   └── fig4_12m_budget_rollup.png
├── report/
│   ├── executive_briefing.qmd       # 7-slide 16:9 Quarto Beamer source
│   └── executive_briefing.pdf       # Compiled executive deck
├── .gitignore
└── README.md