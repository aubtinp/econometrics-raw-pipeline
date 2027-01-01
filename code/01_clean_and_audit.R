# ==============================================================================
# 01_clean_and_audit.R
# Defensive raw data ingestion, cleaning, structural audit, and automatic
# econometric design/feasibility profiling. Never modifies files in data/raw/.
# ==============================================================================

set.seed(cfg$seed)
raw_path <- here::here(cfg$raw_file)

# ------------------------------------------------------------------------------
# Helper 1: Demo Panel Fallback (runs only if cfg$raw_file does not exist)
# ------------------------------------------------------------------------------
generate_demo_panel <- function(path) {
  message("No raw file found at ", cfg$raw_file, " — generating demo staggered panel.")
  units <- paste0("Region_", sprintf("%02d", 1:40))
  years <- 2016:2025
  
  unit_chars <- tibble(
    region      = units,
    unit_fe     = rnorm(length(units), 0, 6),
    treated     = rep(c(1L, 0L), each = 20),
    treat_year  = c(rep(2020L, 10), rep(2022L, 10), rep(10000L, 20)),
    encouraged  = if_else(treated == 1L, rbinom(length(units), 1, 0.80), 0L),
    complied    = as.integer(treated == 1L & (encouraged == 1L | runif(length(units)) < 0.35)),
    urban_group = rep(c("Urban", "Rural"), times = 20),
    pop_weight  = round(runif(length(units), 0.5, 4.0), 2)
  )
  
  demo <- expand_grid(region = units, year = years) %>%
    left_join(unit_chars, by = "region") %>%
    mutate(
      time_fe    = (year - 2016) * 0.7,
      post       = as.integer(year >= treat_year),
      policy_iv  = as.integer(encouraged == 1L & year >= treat_year),
      did        = as.integer(complied == 1L & year >= treat_year),
      income     = exp(rnorm(n(), log(62000), 0.22) + 0.015 * (year - 2016)),
      unemp_rate = pmax(2.0, rnorm(n(), 6.5 - 0.1 * (year - 2016), 1.4)),
      age_share  = pmin(0.40, pmax(0.08, rnorm(n(), 0.18, 0.04))),
      tau_i      = 4.2 + if_else(urban_group == "Urban", 1.4, -0.6),
      outcome    = pmax(1, 55 + unit_fe + time_fe + tau_i * did +
                          8.0 * log(income / 60000) - 1.1 * unemp_rate +
                          15.0 * age_share + rnorm(n(), 0, 3.2))
    ) %>%
    select(-unit_fe, -time_fe, -tau_i, -encouraged, -complied)
  
  # Inject realistic data defects: missingness, 3 outliers (same index!), 2 exact duplicates
  demo$income[sample(nrow(demo), 6)]     <- NA_real_
  demo$unemp_rate[sample(nrow(demo), 4)] <- NA_real_
  out_idx <- sample(nrow(demo), 3)
  demo$outcome[out_idx] <- demo$outcome[out_idx] * 2.4
  demo <- bind_rows(demo, demo[1:2, ])
  
  write_csv(demo, path)
}

# ------------------------------------------------------------------------------
# Helper 2: Raw CSV Ingestion + Optional Wide-to-Long Reshaping
# ------------------------------------------------------------------------------
ingest_raw_data <- function(path, ingest_cfg) {
  df <- readr::read_csv(
    file           = path,
    skip           = ingest_cfg$skip_rows %||% 0L,
    na             = ingest_cfg$na_strings %||% c("", "NA"),
    trim_ws        = TRUE,
    show_col_types = FALSE
  ) %>%
    janitor::remove_empty(which = c("rows", "cols"))
  
  # Reshape wide-to-long BEFORE clean_names() so raw year columns (e.g., "2016") match regex
  w2l <- ingest_cfg$wide_to_long
  if (isTRUE(w2l$enabled)) {
    matched_cols <- names(df)[stringr::str_detect(names(df), w2l$cols_regex)]
    if (length(matched_cols) == 0) {
      stop("wide_to_long is enabled, but no columns matched regex: ", w2l$cols_regex)
    }
    message("Reshaping wide-to-long across ", length(matched_cols), " columns.")
    df <- df %>%
      tidyr::pivot_longer(
        cols         = all_of(matched_cols),
        names_to     = w2l$names_to,
        names_prefix = w2l$names_prefix %||% "",
        values_to    = w2l$values_to
      )
  }
  
  janitor::clean_names(df)
}

# ------------------------------------------------------------------------------
# Helper 3: Parse Time Strings (Quarterly / Monthly / ISO Dates) into Integer Index
# Preserves true time gaps (e.g., 2018 -> 2020 has a gap of 2, not 1).
# ------------------------------------------------------------------------------
parse_time_index <- function(x) {
  if (is.numeric(x)) return(x)
  
  x_chr  <- trimws(as.character(x))
  non_na <- x_chr[!is.na(x_chr)]
  
  # Case A: Pure numeric strings (e.g., "2016" from pivot_longer)
  if (all(stringr::str_detect(non_na, "^-?[0-9]+(\\.[0-9]+)?$"))) {
    return(as.numeric(x_chr))
  }
  
  # Case B: Quarterly strings ("2020Q1", "2020-Q1", "2020 q1")
  if (all(stringr::str_detect(non_na, "^[0-9]{4}[- ]?[Qq][1-4]$"))) {
    yr  <- as.integer(stringr::str_extract(x_chr, "^[0-9]{4}"))
    qtr <- as.integer(stringr::str_extract(x_chr, "[1-4]$"))
    message("Detected quarterly time strings; converting to gap-preserving integer index (4*year + q - 1).")
    return(yr * 4L + (qtr - 1L))
  }
  
  # Case C: Year-Month strings ("2020-01", "2020/01")
  if (all(stringr::str_detect(non_na, "^[0-9]{4}[-/][0-9]{2}$"))) {
    yr <- as.integer(stringr::str_sub(x_chr, 1, 4))
    mo <- as.integer(stringr::str_sub(x_chr, 6, 7))
    message("Detected monthly time strings; converting to integer month index (12*year + m - 1).")
    return(yr * 12L + (mo - 1L))
  }
  
  # Case D: Standard ISO Date ("2020-01-15")
  dt <- suppressWarnings(as.Date(x_chr))
  if (all(!is.na(dt[!is.na(x_chr)]))) {
    if (all(lubridate::day(dt[!is.na(dt)]) == 1L)) {
      message("Detected first-of-month dates; converting to integer month index.")
      return(lubridate::year(dt) * 12L + (lubridate::month(dt) - 1L))
    }
    message("Detected daily dates; converting to integer epoch days.")
    return(as.integer(dt))
  }
  
  warning("Unrecognized time string format; falling back to ordered factor integer index.")
  as.integer(factor(x_chr, levels = sort(unique(non_na))))
}

# ------------------------------------------------------------------------------
# Helper 4: Type Sanitization (strip $/%, replace numeric sentinel codes)
# ------------------------------------------------------------------------------
sanitize_columns <- function(df, cfg) {
  # Parse time_id into numeric/integer if present as text/Date
  if (!is.null(cfg$time_id) && cfg$time_id %in% names(df)) {
    if (!is.numeric(df[[cfg$time_id]])) {
      df[[paste0(cfg$time_id, "_raw")]] <- df[[cfg$time_id]]
      df[[cfg$time_id]] <- parse_time_index(df[[cfg$time_id]])
    }
  }
  
  # Only coerce declared numeric analysis columns (never touch unit_id or subgroup)
  num_targets <- unique(c(
    cfg$outcome, cfg$treatment, cfg$controls, cfg$instrument, cfg$weights
  ))
  # Also clean "income" if "log_income" is requested as a control
  if ("log_income" %in% cfg$controls && "income" %in% names(df)) {
    num_targets <- unique(c(num_targets, "income"))
  }
  num_targets <- num_targets[!is.null(num_targets) & num_targets %in% names(df)]
  
  na_codes <- cfg$ingest$numeric_na_codes
  
  for (col in num_targets) {
    if (is.character(df[[col]]) || is.factor(df[[col]])) {
      df[[col]] <- readr::parse_number(as.character(df[[col]]), na = cfg$ingest$na_strings)
    }
    if (is.numeric(df[[col]]) && length(na_codes) > 0) {
      is_sentinel <- df[[col]] %in% na_codes
      if (any(is_sentinel, na.rm = TRUE)) {
        message("Replaced ", sum(is_sentinel, na.rm = TRUE),
                " sentinel NA code(s) in column '", col, "'.")
        df[[col]][is_sentinel] <- NA_real_
      }
    }
  }
  
  df
}

# ------------------------------------------------------------------------------
# Helper 5: Duplicate Audit (separates exact duplicates vs. conflicting keys)
# ------------------------------------------------------------------------------
audit_and_deduplicate <- function(df, cfg) {
  n_start <- nrow(df)
  
  # 1. Drop exact full-row duplicates first
  df_no_exact <- dplyr::distinct(df)
  n_exact_dups <- n_start - nrow(df_no_exact)
  
  # 2. Check key-level conflicts (skip for pure cross-sections or repeated cross-sections)
  key_cols <- c(cfg$unit_id, cfg$time_id)
  key_cols <- key_cols[!is.null(key_cols) & key_cols %in% names(df_no_exact)]
  
  n_conflict_dups <- 0L
  df_out <- df_no_exact
  
  if (length(key_cols) > 0 && !isTRUE(cfg$ingest$repeated_cross_section)) {
    dup_keys <- df_no_exact %>%
      group_by(across(all_of(key_cols))) %>%
      filter(n() > 1L) %>%
      ungroup()
    
    if (nrow(dup_keys) > 0) {
      n_conflict_dups <- nrow(dup_keys) - nrow(distinct(dup_keys, across(all_of(key_cols))))
      conflict_log <- here::here("output/logs/conflicting_key_duplicates.csv")
      readr::write_csv(dup_keys, conflict_log)
      warning(
        "Found ", nrow(dup_keys), " rows with conflicting duplicate keys (",
        paste(key_cols, collapse = ", "), "). Saved to ", conflict_log
      )
      
      strategy <- cfg$ingest$conflict_dup_strategy %||% "first"
      if (strategy == "error") {
        stop("Halting due to conflicting key duplicates (conflict_dup_strategy = 'error').")
      } else if (strategy == "drop_both") {
        df_out <- df_no_exact %>%
          group_by(across(all_of(key_cols))) %>%
          filter(n() == 1L) %>%
          ungroup()
        n_conflict_dups <- nrow(df_no_exact) - nrow(df_out)
      } else {
        df_out <- df_no_exact %>%
          distinct(across(all_of(key_cols)), .keep_all = TRUE)
      }
    }
  }
  
  list(
    data            = df_out,
    n_exact_dups    = n_exact_dups,
    n_conflict_dups = n_conflict_dups
  )
}

# ------------------------------------------------------------------------------
# Helper 6: Automatic Design & Econometric Feasibility Profiler
# Diagnoses data geometry, treatment type, outcome distribution, and valid methods.
# ------------------------------------------------------------------------------
profile_econometric_design <- function(df, cfg) {
  has_unit <- !is.null(cfg$unit_id) && cfg$unit_id %in% names(df)
  has_time <- !is.null(cfg$time_id) && cfg$time_id %in% names(df)
  
  n_units <- if (has_unit) n_distinct(df[[cfg$unit_id]]) else 1L
  n_times <- if (has_time) n_distinct(df[[cfg$time_id]]) else 1L
  
  # 1. Data Structure Geometry
  data_structure <- dplyr::case_when(
    has_unit && has_time && n_units > 1L && n_times > 1L && isTRUE(cfg$ingest$repeated_cross_section) ~ "repeated_cross_section",
    has_unit && has_time && n_units > 1L && n_times > 1L ~ "panel",
    has_time && n_times > 1L && n_units == 1L            ~ "time_series",
    TRUE                                                 ~ "cross_section"
  )
  
  # 2. Panel Balance & Time Gaps
  panel_balanced <- NA
  n_time_gaps    <- NA_integer_
  if (data_structure == "panel") {
    panel_balanced <- (nrow(df) == n_units * n_times)
    gap_tbl <- df %>%
      arrange(.data[[cfg$unit_id]], .data[[cfg$time_id]]) %>%
      group_by(.data[[cfg$unit_id]]) %>%
      summarise(gaps = sum(diff(.data[[cfg$time_id]]) > 1, na.rm = TRUE), .groups = "drop")
    n_time_gaps <- sum(gap_tbl$gaps)
  }
  
  # 3. Outcome Distribution Type
  y_vals <- na.omit(df[[cfg$outcome]])
  outcome_type <- dplyr::case_when(
    all(y_vals %in% c(0, 1)) ~ "binary",
    min(y_vals) < 0          ~ "continuous_with_negatives",
    any(y_vals == 0)         ~ "nonneg_with_zeros",
    TRUE                     ~ "positive_continuous"
  )
  
  # 4. Treatment Structure Type
  d_vals    <- na.omit(df[[cfg$treatment]])
  is_bin_d  <- all(d_vals %in% c(0, 1))
  n_cohorts <- NA_integer_
  n_rev     <- 0L
  
  if (!is_bin_d) {
    treatment_type <- "continuous_or_multivalued"
  } else if (data_structure != "panel") {
    treatment_type <- "binary_non_panel"
  } else {
    rev_tbl <- df %>%
      arrange(.data[[cfg$unit_id]], .data[[cfg$time_id]]) %>%
      group_by(.data[[cfg$unit_id]]) %>%
      summarise(rev = any(diff(.data[[cfg$treatment]]) < 0), .groups = "drop")
    n_rev <- sum(rev_tbl$rev)
    
    if (n_rev > 0L) {
      treatment_type <- "binary_reversible"
    } else if (!is.null(cfg$cohort_id) && cfg$cohort_id %in% names(df)) {
      treated_cohorts <- unique(df[[cfg$cohort_id]][df[[cfg$cohort_id]] < 9999])
      n_cohorts <- length(treated_cohorts)
      treatment_type <- dplyr::case_when(
        n_cohorts > 1L  ~ "binary_staggered",
        n_cohorts == 1L ~ "binary_single_cohort",
        TRUE            ~ "binary_no_treated_units"
      )
    } else {
      treatment_type <- "binary_panel_unknown_cohort"
    }
  }
  
  # 5. Build Method Feasibility Matrix
  has_iv   <- !is.null(cfg$instrument) && cfg$instrument %in% names(df)
  has_wt   <- !is.null(cfg$weights)    && cfg$weights    %in% names(df) && all(na.omit(df[[cfg$weights]]) > 0)
  has_sub  <- !is.null(cfg$subgroup)   && cfg$subgroup   %in% names(df) && n_distinct(na.omit(df[[cfg$subgroup]])) >= 2L
  
  feasibility <- tribble(
    ~Method, ~Status, ~Reason,
    "OLS (HC3 Robust SE)",
    if (outcome_type == "binary") "Caution" else "Valid",
    if (outcome_type == "binary") "Binary outcome: OLS estimates a Linear Probability Model (also consider Logit/Probit)." else "Valid baseline specification.",
    
    "Two-Way Fixed Effects (TWFE)",
    if (data_structure == "panel" && treatment_type == "binary_staggered") "Caution"
    else if (data_structure %in% c("panel", "repeated_cross_section")) "Valid"
    else "Impossible",
    if (data_structure == "panel" && treatment_type == "binary_staggered") "Staggered adoption detected: TWFE can have negative weights; verify with Sun & Abraham (2021)."
    else if (data_structure %in% c("panel", "repeated_cross_section")) "Both entity/group and time dimensions present."
    else paste0("Requires both unit and time dimensions (detected: ", data_structure, ")."),
    
    "Sun & Abraham (2021) Event Study",
    if (data_structure == "panel" && treatment_type %in% c("binary_staggered", "binary_single_cohort")) "Valid"
    else "Impossible",
    if (data_structure == "panel" && treatment_type %in% c("binary_staggered", "binary_single_cohort")) paste0("Absorbing binary treatment detected (", n_cohorts, " cohort(s)).")
    else paste0("Requires panel with absorbing binary cohorts (detected: ", data_structure, " / ", treatment_type, ")."),
    
    "PPML / Poisson (fepois)",
    if (outcome_type %in% c("positive_continuous", "nonneg_with_zeros", "binary")) "Valid" else "Impossible",
    if (outcome_type == "continuous_with_negatives") "Outcome contains negative values; PPML requires Y >= 0."
    else if (outcome_type == "nonneg_with_zeros") "Preferred over log(Y) because outcome contains zeros."
    else "Outcome is strictly non-negative.",
    
    "Log-Outcome Robustness",
    if (outcome_type == "positive_continuous") "Valid"
    else if (outcome_type == "nonneg_with_zeros") "Caution"
    else "Impossible",
    if (outcome_type == "positive_continuous") "All outcomes strictly positive."
    else if (outcome_type == "nonneg_with_zeros") "Outcome has zeros (dropped by log); prefer outcome_ihs (asinh) or PPML."
    else "Invalid for binary or negative outcomes; use outcome_ihs or levels.",
    
    "Quantile Regression (quantreg)",
    if (outcome_type == "binary") "Impossible" else "Valid",
    if (outcome_type == "binary") "Quantiles of a binary 0/1 outcome are degenerate." else "Continuous outcome supports distributional quantile effects.",
    
    "Random Effects + Hausman Test",
    if (data_structure == "panel") "Valid" else "Impossible",
    if (data_structure == "panel") "Panel structure supports within vs. random effects comparison." else "Requires longitudinal panel data.",
    
    "2SLS / Instrumental Variables",
    if (has_iv) "Valid" else "Impossible",
    if (has_iv) paste0("Instrument column '", cfg$instrument, "' present.") else "No instrument configured/found in dataset.",
    
    "Weighted Least Squares (WLS)",
    if (has_wt) "Valid" else "Impossible",
    if (has_wt) paste0("Strictly positive weights '", cfg$weights, "' present.") else "No strictly positive weight column configured/found.",
    
    "Double-Selection LASSO",
    if (length(cfg$controls) >= 2L) "Valid" else "Caution",
    if (length(cfg$controls) >= 2L) "Sufficient controls for post-double-selection." else "Very few controls; LASSO selection adds minimal value.",
    
    "Subgroup Heterogeneity",
    if (has_sub) "Valid" else "Impossible",
    if (has_sub) paste0("Subgroup column '", cfg$subgroup, "' has >= 2 levels.") else "No valid subgroup column configured/found.",
    
    "Randomization Inference (Fisher)",
    if (data_structure == "panel" && treatment_type %in% c("binary_staggered", "binary_single_cohort")) "Valid" else "Impossible",
    if (data_structure == "panel" && treatment_type %in% c("binary_staggered", "binary_single_cohort")) "Cohort assignment can be permuted across panel units."
    else "Current RI module permutes panel adoption cohorts (requires absorbing binary panel treatment)."
  )
  
  list(
    data_structure = data_structure,
    n_obs          = nrow(df),
    n_units        = n_units,
    n_times        = n_times,
    panel_balanced = panel_balanced,
    n_time_gaps    = n_time_gaps,
    outcome_type   = outcome_type,
    treatment_type = treatment_type,
    n_cohorts      = n_cohorts,
    n_reversals    = n_rev,
    feasibility    = feasibility
  )
}

# ==============================================================================
# MAIN EXECUTION FLOW
# ==============================================================================

# 1. Ensure raw CSV exists (or build demo panel)
if (!file.exists(raw_path)) {
  generate_demo_panel(raw_path)
}

# 2. Ingest raw data (immutable source) & sanitize types/missing codes
raw_df <- ingest_raw_data(raw_path, cfg$ingest)
n_raw  <- nrow(raw_df)

# Validate core required columns exist before proceeding
req_present <- c(cfg$outcome, cfg$treatment)
missing_req <- setdiff(req_present, names(raw_df))
if (length(missing_req) > 0) {
  stop("Required column(s) missing from CSV after clean_names(): ",
       paste(missing_req, collapse = ", "),
       "\nAvailable columns: ", paste(names(raw_df), collapse = ", "))
}

sanitized_df <- sanitize_columns(raw_df, cfg)

# 3. Audit and handle duplicates (exact vs. conflicting keys)
dedup_res <- audit_and_deduplicate(sanitized_df, cfg)
work_df   <- dedup_res$data

# 4. Derived variables (e.g., log_income from income; auto-derive panel DiD indicators if omitted)
if ("log_income" %in% cfg$controls && !"log_income" %in% names(work_df) && "income" %in% names(work_df)) {
  work_df <- work_df %>%
    mutate(log_income = if_else(income > 0, log(income), NA_real_))
}

# Auto-derive treated_id, cohort_id, and post_id from binary panel treatment if absent
has_unit_time <- !is.null(cfg$unit_id) && !is.null(cfg$time_id) &&
  all(c(cfg$unit_id, cfg$time_id) %in% names(work_df))
is_bin_treat  <- all(na.omit(work_df[[cfg$treatment]]) %in% c(0, 1))

if (has_unit_time && is_bin_treat && !isTRUE(cfg$ingest$repeated_cross_section)) {
  if (!is.null(cfg$treated_id) && !cfg$treated_id %in% names(work_df)) {
    work_df <- work_df %>%
      group_by(.data[[cfg$unit_id]]) %>%
      mutate(!!cfg$treated_id := as.integer(any(.data[[cfg$treatment]] == 1, na.rm = TRUE))) %>%
      ungroup()
    message("Auto-derived '", cfg$treated_id, "' from binary treatment column.")
  }
  if (!is.null(cfg$cohort_id) && !cfg$cohort_id %in% names(work_df)) {
    work_df <- work_df %>%
      group_by(.data[[cfg$unit_id]]) %>%
      mutate(!!cfg$cohort_id := if (any(.data[[cfg$treatment]] == 1, na.rm = TRUE)) {
        min(.data[[cfg$time_id]][.data[[cfg$treatment]] == 1], na.rm = TRUE)
      } else {
        10000L
      }) %>%
      ungroup()
    message("Auto-derived '", cfg$cohort_id, "' (first treated period; 10000 = never treated).")
  }
  if (!is.null(cfg$post_id) && !cfg$post_id %in% names(work_df) &&
      !is.null(cfg$cohort_id) && cfg$cohort_id %in% names(work_df)) {
    work_df <- work_df %>%
      mutate(!!cfg$post_id := as.integer(.data[[cfg$time_id]] >= .data[[cfg$cohort_id]]))
    message("Auto-derived '", cfg$post_id, "' from time_id >= cohort_id.")
  }
}

# 5. Pre-filter variable-level audit (Table 0B)
missing_audit <- tibble(
  Variable    = names(work_df),
  Class       = vapply(work_df, function(x) class(x)[1], character(1)),
  Missing_N   = vapply(work_df, function(x) sum(is.na(x)), integer(1)),
  Missing_Pct = round(100 * Missing_N / nrow(work_df), 2),
  Unique_Vals = vapply(work_df, dplyr::n_distinct, integer(1))
)

# 6. Complete-case filtering + robust outcome transformations
core_vars <- unique(c(
  cfg$outcome, cfg$treatment, cfg$treated_id, cfg$post_id,
  cfg$unit_id, cfg$time_id, cfg$controls
))
core_vars <- core_vars[!is.null(core_vars) & core_vars %in% names(work_df)]

clean_df <- if (isTRUE(cfg$ingest$drop_missing_core)) {
  work_df %>% tidyr::drop_na(all_of(core_vars))
} else {
  work_df %>% tidyr::drop_na(all_of(c(cfg$outcome, cfg$treatment)))
}

# Flag statistical outliers in outcome (IQR 3x rule = extreme outliers) before winsorizing
y_vec <- clean_df[[cfg$outcome]]
q1_y  <- quantile(y_vec, 0.25, na.rm = TRUE)
q3_y  <- quantile(y_vec, 0.75, na.rm = TRUE)
iqr_y <- q3_y - q1_y
n_extreme_outliers <- sum(y_vec < (q1_y - 3 * iqr_y) | y_vec > (q3_y + 3 * iqr_y), na.rm = TRUE)

clean_df <- clean_df %>%
  mutate(
    outcome_win = winsorize_vec(.data[[cfg$outcome]], probs = cfg$winsor_probs),
    outcome_log = if_else(.data[[cfg$outcome]] > 0, log(.data[[cfg$outcome]]), NA_real_),
    outcome_ihs = asinh(.data[[cfg$outcome]])
  )

# Compute relative event time only when cohort & time columns exist
if (!is.null(cfg$treated_id) && !is.null(cfg$cohort_id) && !is.null(cfg$time_id) &&
    all(c(cfg$treated_id, cfg$cohort_id, cfg$time_id) %in% names(clean_df))) {
  clean_df <- clean_df %>%
    mutate(
      rel_time = if_else(
        .data[[cfg$treated_id]] == 1L & .data[[cfg$cohort_id]] < 9999,
        as.integer(.data[[cfg$time_id]] - .data[[cfg$cohort_id]]),
        -1000L
      )
    )
}

n_clean <- nrow(clean_df)

# 7. Run Automatic Design & Feasibility Profiler
design_profile <- profile_econometric_design(clean_df, cfg)

# 8. Export Tables 0A, 0B, and 0C
attrition_df <- tibble(
  Stage = c(
    "Raw CSV observations",
    "Exact duplicate rows removed",
    "Conflicting key duplicates resolved",
    "Rows dropped for missing core variables",
    "Final analysis sample (N)",
    "Detected data structure",
    "Unique entities / Unique periods",
    "Extreme outcome outliers flagged (> 3*IQR)"
  ),
  Value = c(
    as.character(n_raw),
    as.character(dedup_res$n_exact_dups),
    as.character(dedup_res$n_conflict_dups),
    as.character(nrow(work_df) - n_clean),
    as.character(n_clean),
    design_profile$data_structure,
    paste0(design_profile$n_units, " / ", design_profile$n_times),
    as.character(n_extreme_outliers)
  )
)

save_df_table(
  attrition_df,
  stem  = "tab0a_pipeline_attrition",
  title = "Table 0A: Sample Construction, Structural Audit, and Pipeline Attrition"
)

save_df_table(
  missing_audit,
  stem  = "tab0b_variable_audit",
  title = "Table 0B: Raw Variable Audit, Missingness, and Cardinality"
)

save_df_table(
  design_profile$feasibility,
  stem  = "tab0c_design_feasibility",
  title = "Table 0C: Automatic Econometric Design and Estimator Feasibility Audit",
  notes = paste0(
    "Detected geometry: ", design_profile$data_structure,
    " | Outcome: ", design_profile$outcome_type,
    " | Treatment: ", design_profile$treatment_type, "."
  )
)

# 9. Persist clean dataset and design profile for downstream scripts (02, 03, 04)
saveRDS(clean_df,       here::here("data/analysis/analysis_panel.rds"))
saveRDS(design_profile, here::here("data/analysis/design_profile.rds"))
readr::write_csv(clean_df, here::here("data/analysis/analysis_panel.csv"))

message(
  "01_clean_and_audit complete: ", n_clean, " rows saved | Structure: ",
  design_profile$data_structure, " | Outcome: ", design_profile$outcome_type,
  " | Treatment: ", design_profile$treatment_type
)