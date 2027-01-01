# ==============================================================================
# 02_descriptives_and_balance.R
# Adaptive descriptive statistics (Table 1), covariate balance (Table 2),
# and correlation/multicollinearity audit (Table 3).
# ==============================================================================

df      <- readRDS(here::here("data/analysis/analysis_panel.rds"))
profile <- readRDS(here::here("data/analysis/design_profile.rds"))

# ------------------------------------------------------------------------------
# Table 1: Full Distributional Summary Statistics
# ------------------------------------------------------------------------------
num_vars <- unique(c(cfg$outcome, cfg$treatment, cfg$controls, cfg$instrument, cfg$weights))
num_vars <- num_vars[!is.null(num_vars) & num_vars %in% names(df)]
num_vars <- num_vars[vapply(df[num_vars], is.numeric, logical(1))]

tab1 <- map_dfr(num_vars, function(v) {
  x  <- df[[v]]
  qs <- quantile(x, probs = c(0.10, 0.25, 0.50, 0.75, 0.90), na.rm = TRUE, names = FALSE)
  tibble(
    Variable = v,
    N        = sum(!is.na(x)),
    Mean     = mean(x, na.rm = TRUE),
    SD       = sd(x, na.rm = TRUE),
    Min      = min(x, na.rm = TRUE),
    P10      = qs[1],
    P25      = qs[2],
    Median   = qs[3],
    P75      = qs[4],
    P90      = qs[5],
    Max      = max(x, na.rm = TRUE),
    Skew     = calc_skew(x),
    Kurt     = calc_excess_kurt(x)
  )
}) %>%
  mutate(across(where(is.numeric) & !matches("^N$"), ~ round(.x, 3)))

save_df_table(
  tab1,
  stem  = "tab1_descriptives",
  title = "Table 1: Comprehensive Descriptive Statistics",
  notes = "Excess kurtosis reported (normal distribution = 0). |Skew| > 2 indicates heavy asymmetry."
)

skewed_vars <- tab1 %>%
  filter(!is.na(Skew) & abs(Skew) > 2) %>%
  pull(Variable)

# ------------------------------------------------------------------------------
# Table 2: Adaptive Covariate Balance
#   - Binary panel: Pre-treatment Treated vs. Control (Welch t + Imbens-Rubin d)
#   - Binary cross-section / RCS: Full-sample Treated vs. Control
#   - Continuous treatment: Covariate-on-Treatment OLS balance test
#   - Time series: Skipped gracefully (no cross-sectional treatment groups)
# ------------------------------------------------------------------------------
bal_vars <- unique(c(cfg$outcome, cfg$controls, cfg$weights))
bal_vars <- bal_vars[!is.null(bal_vars) & bal_vars %in% names(df)]
bal_vars <- bal_vars[vapply(df[bal_vars], is.numeric, logical(1))]

has_bin_group <- !is.null(cfg$treated_id) && cfg$treated_id %in% names(df) &&
  all(c(0, 1) %in% unique(na.omit(df[[cfg$treated_id]])))

balance_mode    <- "skipped"
imbalanced_vars <- character(0)
tab2            <- NULL

if (profile$data_structure == "time_series" || length(bal_vars) == 0) {
  balance_mode <- "skipped_time_series"
  message("Table 2 skipped: Covariate balance across treatment groups is inapplicable to pure time series.")
  
} else if (has_bin_group) {
  # Restrict strictly to pre-treatment observations when post_id exists
  has_post <- !is.null(cfg$post_id) && cfg$post_id %in% names(df)
  if (has_post && profile$data_structure == "panel") {
    bal_df       <- df %>% filter(.data[[cfg$post_id]] == 0L | .data[[cfg$treated_id]] == 0L)
    balance_mode <- "binary_pre_treatment"
    tab2_title   <- "Table 2: Pre-Treatment Covariate Balance (Treated vs. Control)"
  } else {
    bal_df       <- df
    balance_mode <- "binary_cross_section"
    tab2_title   <- "Table 2: Covariate Balance Across Treatment Groups"
  }
  
  tab2 <- map_dfr(bal_vars, function(v) {
    x_t <- na.omit(bal_df[[v]][bal_df[[cfg$treated_id]] == 1L])
    x_c <- na.omit(bal_df[[v]][bal_df[[cfg$treated_id]] == 0L])
    m_t <- mean(x_t); s_t <- sd(x_t)
    m_c <- mean(x_c); s_c <- sd(x_c)
    
    tt <- tryCatch(t.test(x_t, x_c), error = function(e) list(statistic = NA_real_, p.value = NA_real_))
    denom     <- sqrt(0.5 * (s_t^2 + s_c^2))
    norm_diff <- if (!is.na(denom) && denom > 0) (m_t - m_c) / denom else NA_real_
    
    tibble(
      Variable   = v,
      Treated_M  = m_t,
      Treated_SD = s_t,
      Control_M  = m_c,
      Control_SD = s_c,
      Diff       = m_t - m_c,
      t_stat     = unname(tt$statistic),
      p_value    = tt$p.value,
      Norm_Diff  = norm_diff
    )
  }) %>%
    mutate(across(where(is.numeric), ~ round(.x, 3)))
  
  save_df_table(
    tab2,
    stem  = "tab2_balance",
    title = tab2_title,
    notes = "Normalized difference = (Mean_T - Mean_C) / sqrt(0.5 * (Var_T + Var_C)); |Norm_Diff| < 0.25 indicates good balance (Imbens & Rubin 2015)."
  )
  
  imbalanced_vars <- tab2 %>%
    filter(Variable != cfg$outcome, !is.na(Norm_Diff), abs(Norm_Diff) >= 0.25) %>%
    pull(Variable)
  
} else if (profile$treatment_type == "continuous_or_multivalued") {
  balance_mode <- "continuous_dose_balance"
  cov_only     <- setdiff(bal_vars, cfg$outcome)
  
  if (length(cov_only) > 0) {
    tab2 <- map_dfr(cov_only, function(v) {
      fit <- lm(reformulate(cfg$treatment, response = v), data = df)
      s   <- summary(fit)$coefficients
      r   <- suppressWarnings(cor(df[[v]], df[[cfg$treatment]], use = "complete.obs"))
      tibble(
        Covariate     = v,
        Slope_on_D    = s[2, "Estimate"],
        Std_Error     = s[2, "Std. Error"],
        t_stat        = s[2, "t value"],
        p_value       = s[2, "Pr(>|t|)"],
        Pearson_r     = r
      )
    }) %>%
      mutate(across(where(is.numeric), ~ round(.x, 3)))
    
    save_df_table(
      tab2,
      stem  = "tab2_balance",
      title = "Table 2: Continuous Treatment Balance Check (Covariates Regressed on Treatment Dose)",
      notes = "Statistically significant slopes or |r| >= 0.25 indicate selection on observables into treatment intensity."
    )
    
    imbalanced_vars <- tab2 %>%
      filter(!is.na(Pearson_r) & abs(Pearson_r) >= 0.25) %>%
      pull(Covariate)
  }
}

# ------------------------------------------------------------------------------
# Table 3: Pairwise Correlation Matrix + Variance Inflation Factors (VIF)
# ------------------------------------------------------------------------------
ctrl_present <- cfg$controls[cfg$controls %in% names(df)]
corr_vars    <- unique(c(cfg$outcome, cfg$treatment, ctrl_present))
corr_vars    <- corr_vars[vapply(df[corr_vars], is.numeric, logical(1))]

corr_mat <- cor(df[corr_vars], use = "pairwise.complete.obs")

# Safely extract VIF (handles both standard VIF vector and multi-df GVIF matrix)
extract_vif <- function(rhs_vars, y_var, data) {
  if (length(rhs_vars) < 2L) return(setNames(rep(NA_real_, length(rhs_vars)), rhs_vars))
  tryCatch({
    v <- car::vif(lm(reformulate(rhs_vars, response = y_var), data = data))
    if (is.matrix(v)) {
      setNames(v[, ncol(v)]^2, rownames(v))
    } else {
      v
    }
  }, error = function(e) {
    warning("VIF calculation skipped due to collinearity: ", conditionMessage(e))
    setNames(rep(NA_real_, length(rhs_vars)), rhs_vars)
  })
}

rhs_vif  <- unique(c(cfg$treatment, ctrl_present))
vif_vals <- extract_vif(rhs_vif, cfg$outcome, df)

tab3 <- as_tibble(round(corr_mat, 3), rownames = "Variable") %>%
  mutate(VIF = round(vif_vals[match(Variable, names(vif_vals))], 2))

save_df_table(
  tab3,
  stem  = "tab3_correlations_vif",
  title = "Table 3: Pairwise Correlations and Variance Inflation Factors (VIF)",
  notes = "VIF computed from pooled OLS specification; VIF > 5 warrants multicollinearity review, VIF > 10 indicates severe collinearity."
)

high_vif_vars <- tab3 %>%
  filter(!is.na(VIF) & VIF > 5) %>%
  select(Variable, VIF)

# Save structured audit metrics for 05_analyst_brief.R
outcome_stats <- tab1 %>% filter(Variable == cfg$outcome)

audit_02 <- list(
  outcome_mean    = outcome_stats$Mean[1],
  outcome_sd      = outcome_stats$SD[1],
  outcome_skew    = outcome_stats$Skew[1],
  skewed_vars     = skewed_vars,
  balance_mode    = balance_mode,
  imbalanced_vars = imbalanced_vars,
  high_vif_vars   = high_vif_vars,
  tab1            = tab1,
  tab2            = tab2,
  tab3            = tab3
)
saveRDS(audit_02, here::here("data/analysis/audit_metrics_02.rds"))

message("02_descriptives_and_balance complete: Tables 1-3 exported (balance mode: ", balance_mode, ").")