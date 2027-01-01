# Project configuration and method toggles.
# Edit this file to point the pipeline at any raw CSV without touching code/.

cfg <- list(
  # Input file (if absent, 01_clean_and_audit.R generates a demo staggered panel)
  raw_file = "data/raw/sample_panel.csv",
  seed     = 20261228,
  
  # ---------------------------------------------------------------------------
  # 1. Raw Ingestion & Cleaning Rules (handles messy StatCan / World Bank / FRED CSVs)
  # ---------------------------------------------------------------------------
  ingest = list(
    skip_rows       = 0L,   # Set > 0 to skip title/banner lines above the header
    # Strings treated as missing on import (covers StatCan, World Bank, Excel, SAS/Stata)
    na_strings      = c("", "NA", "N/A", "NULL", "null", "NaN", ".", "..", "...",
                        "x", "X", "F", "E", "-", "--", "Refused", "Don't know"),
    # Numeric sentinel codes converted to NA (applied ONLY to numeric analysis vars, never IDs)
    numeric_na_codes = c(-99, -999, -9999, 999999),
    # Set TRUE if your CSV is wide (e.g., columns named 2016, 2017, 2018...)
    wide_to_long    = list(
      enabled      = FALSE,
      cols_regex   = "^[0-9]{4}$",
      names_to     = "year",
      values_to    = "outcome",
      names_prefix = ""
    ),
    # Set TRUE for repeated cross-sections (e.g., LFS/CPS where multiple people share region+year)
    repeated_cross_section = FALSE,
    # How to handle conflicting duplicate (unit, time) keys: "first", "drop_both", or "error"
    conflict_dup_strategy  = "first",
    # Complete-case filtering on core vars (TRUE) vs. retaining rows with missing controls (FALSE)
    drop_missing_core      = TRUE
  ),
  
  # ---------------------------------------------------------------------------
  # 2. Core Column Mapping (snake_case names after janitor::clean_names())
  #    Set time_id = NULL for pure cross-sections; unit_id = NULL for pure time series.
  #    Set treated_id / post_id / cohort_id = NULL to auto-derive them from binary treatment!
  # ---------------------------------------------------------------------------
  outcome    = "outcome",
  treatment  = "did",
  treated_id = "treated",
  post_id    = "post",
  cohort_id  = "treat_year",   # Never-treated units coded as 10000 (or auto-derived)
  unit_id    = "region",
  time_id    = "year",
  controls   = c("log_income", "unemp_rate", "age_share"),
  
  # Optional columns (set to NULL if not present in your raw CSV)
  instrument = "policy_iv",
  weights    = "pop_weight",
  subgroup   = "urban_group",
  
  # ---------------------------------------------------------------------------
  # 3. Transformations, Winsorization & Inference Settings
  # ---------------------------------------------------------------------------
  winsor_probs  = c(0.01, 0.99),
  placebo_shift = -2L,         # Shift treatment 2 periods earlier for placebo test
  ri_perms      = 300L,        # Increase to 1000+ for final paper
  
  # ---------------------------------------------------------------------------
  # 4. Method Toggles: set TRUE/FALSE depending on your empirical design
  # ---------------------------------------------------------------------------
  run = list(
    event_study    = TRUE,     # Sun & Abraham (2021) dynamic leads/lags
    ppml           = TRUE,     # Poisson pseudo-ML (non-negative outcomes)
    quantile_reg   = TRUE,     # Quantile regression at 10, 25, 50, 75, 90th pctiles
    random_effects = TRUE,     # Panel Random Effects + Hausman test
    wls            = TRUE,     # Weighted Least Squares (requires cfg$weights)
    iv_2sls        = TRUE,     # Two-Stage Least Squares (requires cfg$instrument)
    double_lasso   = TRUE,     # Belloni-Chernozhukov-Hansen double-selection LASSO
    gam_nonparam   = TRUE,     # Non-parametric spline check via mgcv
    heterogeneity  = TRUE,     # Subgroup splits (requires cfg$subgroup)
    rand_inference = TRUE,     # Fisher permutation p-value
    ovb_sensemakr  = TRUE      # Cinelli & Hazlett (2020) OVB sensitivity bounds
  ),
  
  # ---------------------------------------------------------------------------
  # 5. Optional AI Research Co-Author (Tier 2 in 05_analyst_brief.R)
  # ---------------------------------------------------------------------------
  ai_analyst = list(
    enabled       = FALSE,       # Set TRUE after adding key to ~/.Renviron (or using Ollama)
    provider      = "gemini",    # Options: "gemini", "openai", "anthropic", "ollama"
    model         = NULL,        # Leave NULL for provider default, or specify a model string
    study_context = paste(
      "Simulated regional staggered policy adoption panel (2016-2025).",
      "Replace this text with 2-3 sentences describing your real dataset,",
      "policy intervention, outcome variable, and geographic/time setting."
    )
  )
)