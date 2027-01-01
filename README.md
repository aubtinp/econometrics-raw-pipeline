# econometrics-raw-pipeline

![R](https://img.shields.io/badge/R-%3E%3D%204.3-276DC3?logo=r&logoColor=white)
![License: MIT](https://img.shields.io/badge/License-MIT-green.svg)
![Template](https://img.shields.io/badge/GitHub-Template-1f4e79)

A structure-aware, end-to-end R econometrics and automated empirical analysis pipeline modeled on **AEA / *Review of Economic Studies* / *Economic Journal*** replication standards. It defensively ingests messy raw CSVs without altering source files, automatically profiles dataset geometry to block mathematically invalid estimators, executes core and alternative causal models, runs formal diagnostics and sensitivity bounds, and writes a plain-English **Automated Econometric Analyst Brief** (`output/reports/analyst_brief.md`) alongside publication-ready **LaTeX (`.tex`)**, **HTML (`.html`)**, **CSV (`.csv`)**, and **300 DPI figure (`.png`/`.pdf`)** exhibits.

> **Demo Mode Included:** The repository ships with a synthetic staggered-adoption panel (`data/raw/sample_panel.csv`) and pre-generated demo outputs in `output/` (including [`output/reports/analyst_brief.md`](output/reports/analyst_brief.md)) so reviewers can inspect the full suite immediately. Click **Use this template** to spin up a private copy for your own empirical project.

---

## Key Architectural Principles

1. **Read-Only Raw Data:** `data/raw/` is strictly immutable. All cleaning, deduplication, reshaping, and transformations write exclusively to `data/analysis/`.
2. **Zero Hardcoded Paths:** `setwd()` is banned. All file paths anchor dynamically to the project root via `here::here()` and `econometrics-raw-pipeline.Rproj`.
3. **Single Control Panel (`config.R`):** Swapping datasets, adjusting ingestion rules, or toggling estimators requires editing only `config.R`—no scripts in `code/` need to be touched.
4. **Structure-Aware Auto-Guarding:** `code/01_clean_and_audit.R` inspects your data's geometry (`panel`, `repeated_cross_section`, `cross_section`, or `time_series`), outcome distribution (`positive_continuous`, `nonneg_with_zeros`, `continuous_with_negatives`, or `binary`), and treatment structure (`binary_staggered`, `binary_single_cohort`, `binary_reversible`, or `continuous_or_multivalued`) to produce **Table 0C** and automatically skip invalid estimators rather than crashing or reporting biased models.
5. **Two-Tier Automated Research Analyst (`05_analyst_brief.R`):**
   * **Tier 1 (Default — 100% local, zero API key):** Synthesizes effect sizes (in SD units and % of mean), cross-estimator consistency, pre-trends Wald tests, Hausman/VIF/Cook's D flags, and Cinelli-Hazlett OVB bounds into `output/reports/analyst_brief.md`.
   * **Tier 2 (Optional — key-safe via `~/.Renviron`):** Connects to an LLM via Posit's `ellmer` package (Gemini, OpenAI, Anthropic, or local Ollama) using *only* aggregated summary stats (never raw microdata) to draft literature positioning, paper framing, and Referee #2 critiques.

---

## Repository Structure

```text
econometrics-raw-pipeline/
├── econometrics-raw-pipeline.Rproj   # RStudio project anchor for relative paths
├── config.R                          # Single control panel (ingestion, columns, toggles, AI config)
├── run_all.R                         # Master script: executes steps 00–05 and logs sessionInfo()
├── README.md                         # Documentation, data schema, and exhibit map
├── data/
│   ├── raw/                          # Untouched input CSVs (read-only; includes sample_panel.csv)
│   └── analysis/                     # Cleaned .rds/.csv panels, design_profile.rds, and audit metrics
├── code/
│   ├── 00_setup.R                    # Package installation/loading, ggplot theme, export helpers
│   ├── 01_clean_and_audit.R          # Defensive ingestion, duplicate audit, design profiler (Tables 0A–0C)
│   ├── 02_descriptives_and_balance.R # Full distribution, adaptive balance, correlations/VIF (Tables 1–3)
│   ├── 03_estimate_models.R          # Adaptive main specs, Sun-Abraham ES, optional models, heterogeneity (Tables 4–6)
│   ├── 04_diagnostics_robustness.R   # Classical/panel/TS tests, Winsor/Log/IHS/Placebo, RI, OVB (Tables 7A–7B)
│   └── 05_analyst_brief.R            # Tier 1 deterministic analyst brief + optional Tier 2 AI co-author
└── output/
    ├── tables/                       # Auto-generated .tex, .html, and .csv tables
    ├── figures/                      # High-resolution 300 DPI .png and vector .pdf charts
    ├── reports/                      # Automated analyst_brief.md (and optional ai_research_memo.md)
    └── logs/                         # Timestamped run logs, GAM summaries, conflicting duplicate logs
```

---

## Quick Start

1. **Use as a template (recommended for real projects)** or clone directly:
   ```bash
   git clone [https://github.com/aubtinp/econometrics-raw-pipeline.git](https://github.com/aubtinp/econometrics-raw-pipeline.git)
   ```
2. **Open the project:** Double-click `econometrics-raw-pipeline.Rproj` in RStudio.
3. **Run the entire pipeline end-to-end:**
   ```r
   install.packages("here")
   source("run_all.R")
   ```
   `code/00_setup.R` automatically installs any missing CRAN dependencies (`tidyverse`, `janitor`, `fixest`, `modelsummary`, `lmtest`, `car`, `plm`, `quantreg`, `glmnet`, `mgcv`, `sensemakr`, `patchwork`). Runtime is ~10 seconds on Apple Silicon for the demo panel.
4. *(Optional)* **Lock exact package versions** for archival reproducibility:
   ```r
   install.packages("renv")
   renv::init()
   ```

---

## Supported Empirical Designs (Auto-Detected)

| Detected Geometry | How to Configure in `config.R` | Main Progression (Table 4) | Auto-Guarded Behavior |
| :--- | :--- | :--- | :--- |
| **Longitudinal Panel** | Both `unit_id` & `time_id` set; `repeated_cross_section = FALSE` | OLS (HC3) $\rightarrow$ Controls $\rightarrow$ Entity FE $\rightarrow$ TWFE (Clustered, 2-Way Clustered, Driscoll-Kraay) | Full suite; Sun-Abraham, Placebo, and Panel RI run only if treatment is binary & absorbing (non-reversible) |
| **Repeated Cross-Section** | Both `unit_id` & `time_id` set; `repeated_cross_section = TRUE` | Group/Region FE + Time FE with clustered SEs | Skips unit-time key deduplication (multiple individuals validly share region-year) and panel-only tests |
| **Pure Cross-Section** | `time_id = NULL` | Bivariate OLS (HC3) $\rightarrow$ + Controls (HC3) | Automatically skips FE, Sun-Abraham, Random Effects, Hausman, and Placebo; runs Cross-Sectional RI, IV, LASSO, Quantile, OVB |
| **Pure Time Series** | `unit_id = NULL` | OLS $\rightarrow$ + Controls $\rightarrow$ + Linear Trend (**Newey-West HAC SEs**) | Switches to Newey-West SEs and Breusch-Godfrey autocorrelation tests; skips cross-sectional balance & entity-level models |

---

## Raw Data Formatting Specification

`code/01_clean_and_audit.R` is built to handle messy exports from **Statistics Canada, World Bank, FRED, IPUMS, and Excel**, while enforcing clean statistical inputs.

### 1. What the Pipeline Handles Automatically
* **Messy Headers:** `janitor::clean_names()` converts capitals, spaces, and symbols to `snake_case` (e.g., `"Unemp Rate (%)"` $\rightarrow$ `unemp_rate`). Enter the post-cleaned `snake_case` names in `config.R`.
* **Banner/Title Rows:** Set `cfg$ingest$skip_rows` to skip spreadsheet title lines above the header row.
* **Agency Missing Symbols & Sentinel Codes:** Automatically maps `".."`, `"..."`, `"x"`, `"F"`, `"E"`, `"N/A"`, `"-"` (plus numeric sentinels `-99`, `-999`, `-9999`, `999999` on numeric analysis columns) to `NA`.
* **Formatted Numbers:** Strips currency (`"$62,400"`), percentages (`"6.5%"`), and commas via `readr::parse_number()`.
* **Wide-to-Long Reshaping:** If years run across columns (`2016, 2017, 2018...`), enable `cfg$ingest$wide_to_long$enabled = TRUE` to reshape automatically before cleaning.
* **Quarterly, Monthly & ISO Dates:** Converts `"2020Q1"`, `"2020-01"`, or `"2020-01-15"` into gap-preserving integer time indices so event studies and lags preserve true calendar spacing.
* **Exact vs. Conflicting Duplicates:** Drops identical duplicate rows silently, but exports **conflicting** `(unit_id, time_id)` duplicates to `output/logs/conflicting_key_duplicates.csv` and resolves them according to `cfg$ingest$conflict_dup_strategy` (`"first"`, `"drop_both"`, or `"error"`).
* **Auto-Derived DiD Indicators:** For binary panel treatments, if `treated_id`, `post_id`, or `cohort_id` are absent from your CSV, `01_clean_and_audit.R` derives all three automatically from `treatment`.

### 2. Required & Optional Column Schema

| `config.R` Field | Required? | Expected Type | Notes & Constraints |
| :--- | :---: | :--- | :--- |
| `outcome` | **Yes** | Numeric | Continuous, count, or binary (`0/1`). Binary outcomes automatically trigger **Logit** in Table 5 and skip Quantile Reg & Log-outcome. Negative values auto-skip PPML & Log and rely on **IHS (`asinh`)**. |
| `treatment` | **Yes** | Binary (`0/1`) or Continuous | Binary staggered/single-cohort unlocks Sun-Abraham, Placebo, and RI. Continuous treatment automatically switches Table 2 to a covariate-on-dose balance regression. |
| `unit_id` | Panel / RCS / CS | Character or Integer | Set to `NULL` for pure time series. |
| `time_id` | Panel / RCS / TS | Integer or Date String | Set to `NULL` for pure cross-sections. Quarterly/monthly strings are auto-parsed to integer indices. |
| `treated_id` / `post_id` / `cohort_id` | Optional *(auto-derived)* | Integer | If supplied manually, code never-treated units in `cohort_id` as **`10000`** (not `NA` or `0`). |
| `controls` | Recommended | Numeric vector | If `"log_income"` is listed and raw `"income"` exists, `log_income` is auto-computed. |
| `instrument` / `weights` / `subgroup` | Optional | Numeric / Categorical | Set to `NULL` if unavailable; corresponding modules auto-skip cleanly. |

### 3. Example Valid CSV Layout

```csv
region,year,treated,treat_year,post,did,outcome,income,unemp_rate,age_share,policy_iv,pop_weight,urban_group
Region_01,2018,1,2020,0,0,58.42,61200,6.4,0.19,0,2.15,Urban
Region_01,2019,1,2020,0,0,59.10,62450,6.1,0.19,0,2.15,Urban
Region_01,2020,1,2020,1,1,64.85,63100,5.9,0.20,1,2.15,Urban
Region_21,2018,0,10000,0,0,54.11,59800,6.8,0.17,0,1.40,Rural
```

---

## Swapping in Your Own Data

1. Place your CSV in `data/raw/` (e.g., `data/raw/my_panel.csv`).
2. Update `config.R`: point `raw_file` to your CSV, map your post-cleaned `snake_case` column names, configure `cfg$ingest` if needed, and toggle methods in `cfg$run`.
3. Run `source("run_all.R")`. *(Note: if you toggle a previously enabled module to `FALSE`, delete stale files from `output/` from prior runs.)*

---

## Optional: Enabling the Tier 2 AI Research Co-Author (Zero Key-Leak Setup)

`code/05_analyst_brief.R` always generates the local, rule-based **`output/reports/analyst_brief.md`** without any API key. To also generate **`output/reports/ai_research_memo.md`** (literature positioning, paper framing, Referee #2 critique, and data-collection roadmap via Posit's `ellmer` package):

1. Install `ellmer`:
   ```r
   install.packages("ellmer")
   ```
2. Store your API key **strictly outside the repository** in your local `~/.Renviron` file (never paste keys into `config.R` or any tracked script):
   ```r
   usethis::edit_r_environ()
   ```
   Add one line matching your chosen provider, save, and restart R (**Session** $\rightarrow$ **Restart R**):
   ```text
   GOOGLE_API_KEY=your_key_here      # for provider = "gemini"
   OPENAI_API_KEY=your_key_here      # for provider = "openai"
   ANTHROPIC_API_KEY=your_key_here   # for provider = "anthropic"
   ```
   *(Or set `provider = "ollama"` to run open-source models 100% locally with no API key.)*
3. In `config.R`, set `ai_analyst$enabled = TRUE`, add a 2–3 sentence `study_context` describing your real dataset and policy question, and run `source("run_all.R")`. Only the compact statistical digest in `analyst_brief.md` is sent—raw CSV rows never leave your machine.

---

## Exhibit-to-Script Map

| Exhibit | Output File(s) (`output/`) | Generating Script | Contents |
| :--- | :--- | :--- | :--- |
| **Table 0A** | `tables/tab0a_pipeline_attrition.{tex,html,csv}` | `code/01_clean_and_audit.R` | Raw-to-clean attrition, exact & conflicting duplicates, detected structure, outlier count |
| **Table 0B** | `tables/tab0b_variable_audit.{tex,html,csv}` | `code/01_clean_and_audit.R` | Variable classes, missing counts/percentages, unique value cardinality |
| **Table 0C** | `tables/tab0c_design_feasibility.{tex,html,csv}` | `code/01_clean_and_audit.R` | Automated **Valid / Caution / Impossible** feasibility scorecard across all estimators |
| **Table 1** | `tables/tab1_descriptives.{tex,html,csv}` | `code/02_descriptives_and_balance.R` | $N$, Mean, SD, Min, P10, P25, Median, P75, P90, Max, Skewness, Excess Kurtosis |
| **Table 2** | `tables/tab2_balance.{tex,html,csv}` | `code/02_descriptives_and_balance.R` | Pre-treatment Treated vs. Control balance (Welch $t$, Imbens–Rubin $d$) or continuous dose balance |
| **Table 3** | `tables/tab3_correlations_vif.{tex,html,csv}` | `code/02_descriptives_and_balance.R` | Pairwise Pearson correlation matrix and Variance Inflation Factors (VIF / GVIF) |
| **Table 4** | `tables/tab4_main_models.{tex,html}` | `code/03_estimate_models.R` | Geometry-adaptive main progression (Panel TWFE / Clustered / DK, Cross-Section HC3, or Time-Series Newey-West) |
| **Table 5** | `tables/tab5_optional_estimators.{tex,html}` | `code/03_estimate_models.R` | Primary vs. applicable alternatives (Logit if binary, PPML, Median Q50, Random Effects, WLS, 2SLS/IV, Post-Double LASSO) |
| **Table 6** | `tables/tab6_heterogeneity.{tex,html}` | `code/03_estimate_models.R` | Separate estimations split by `cfg$subgroup` |
| **Table 7A** | `tables/tab7a_diagnostics_summary.{tex,html,csv}` | `code/04_diagnostics_robustness.R` | Breusch-Pagan, Ramsey RESET, Shapiro-Wilk, Hausman, Serial Corr., Cook's D count, Fisher RI $p$, Cinelli-Hazlett $RV$ |
| **Table 7B** | `tables/tab7b_robustness_checks.{tex,html}` | `code/04_diagnostics_robustness.R` | Baseline vs. Winsorized (1%/99%), IHS (`asinh`), Log-Outcome, Drop High Cook's D, and Placebo Timing |
| **Figure 1** | `figures/fig1_event_study.{png,pdf}` | `code/03_estimate_models.R` | Sun & Abraham (2021) dynamic leads/lags with joint pre-trends Wald $p$-value |
| **Figure 2** | `figures/fig2_quantile_effects.png` | `code/03_estimate_models.R` | Distributional treatment effects across outcome quantiles ($\tau \in \{0.10..0.90\}$) vs. primary mean |
| **Figure 3** | `figures/fig3_randomization_inference.png` | `code/04_diagnostics_robustness.R` | Finite-sample permutation distribution and Fisher exact $p$-value |
| **Figure 4** | `figures/fig4_ovb_sensitivity.png` | `code/04_diagnostics_robustness.R` | Cinelli & Hazlett (2020) omitted variable bias sensitivity contour plot |
| **Analyst Brief** | `reports/analyst_brief.md` | `code/05_analyst_brief.R` | Automated headline magnitude, estimator cross-check, diagnostic red flags, and study recommendations |
| **AI Memo** *(opt.)* | `reports/ai_research_memo.md` | `code/05_analyst_brief.R` | Optional `ellmer` literature positioning, abstract draft, Referee #2 critique, and data roadmap |

---

## Sample Exhibits (Simulated Demo Panel)

*Generated automatically from `data/raw/sample_panel.csv` (N = 390 clean observations across 40 regions and 10 periods). See the complete automated interpretation in [`output/reports/analyst_brief.md`](output/reports/analyst_brief.md).*

### Dynamic Event Study (Sun & Abraham 2021)
![Dynamic Treatment Effects](output/figures/fig1_event_study.png)

### Distributional Effects Across Outcome Quantiles
![Quantile Effects](output/figures/fig2_quantile_effects.png)

---

## Compiling LaTeX Tables

Exported `.tex` tables (`modelsummary` / `tinytable` backend) can be included directly via `\input{output/tables/tab4_main_models.tex}` using the following LaTeX preamble:

```latex
\usepackage{tabularray}
\usepackage{float}
\usepackage{graphicx}
\usepackage[normalem]{ulem}
\UseTblrLibrary{booktabs}
\UseTblrLibrary{siunitx}
```
