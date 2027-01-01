# ==============================================================================
# 04_diagnostics_robustness.R
# Adaptive specification diagnostics, robustness checks (Winsorized, Log, IHS,
# Cook's D, Placebo), Randomization Inference, and Cinelli-Hazlett OVB bounds.
# ==============================================================================

set.seed(cfg$seed)
df      <- readRDS(here::here("data/analysis/analysis_panel.rds"))
profile <- readRDS(here::here("data/analysis/design_profile.rds"))
core    <- readRDS(here::here("data/analysis/fitted_core.rds"))

y         <- cfg$outcome
d         <- cfg$treatment
u         <- cfg$unit_id
t         <- cfg$time_id
ctrl_vars <- cfg$controls[cfg$controls %in% names(df)]
x_s       <- if (length(ctrl_vars) > 0) paste(ctrl_vars, collapse = " + ") else NULL
has_ctrls <- !is.null(x_s)
rhs_ctrl  <- if (has_ctrls) paste0(d, " + ", x_s) else d

f_ctrl <- as.formula(paste0(y, " ~ ", rhs_ctrl))

if (profile$data_structure == "time_series") df$._ts_id <- 1L

run_primary_spec <- function(lhs_name, data_sub, rhs_override = NULL) {
  rhs_use <- rhs_override %||% as.character(core$primary_formula)[3]
  f_new   <- as.formula(paste0(lhs_name, " ~ ", rhs_use))
  if (profile$data_structure == "time_series") {
    feols(f_new, data = data_sub, panel.id = as.formula(paste0("~._ts_id + ", t)), vcov = "NW")
  } else {
    feols(f_new, data = data_sub, vcov = core$primary_vcov)
  }
}

# ------------------------------------------------------------------------------
# 1. Classical, Panel & Time-Series Diagnostic Battery
# ------------------------------------------------------------------------------
lm_pool <- lm(f_ctrl, data = df)
bp_test <- lmtest::bptest(lm_pool)
rs_test <- tryCatch(lmtest::resettest(lm_pool, power = 2:3, type = "fitted"),
                    error = function(e) list(statistic = NA_real_, p.value = NA_real_))
sw_test <- tryCatch(shapiro.test(residuals(lm_pool)[seq_len(min(5000, nrow(df)))]),
                    error = function(e) list(statistic = NA_real_, p.value = NA_real_))

ht_stat <- NA_real_; ht_p <- NA_real_
sc_stat <- NA_real_; sc_p <- NA_real_; sc_label <- "Serial Correlation Test"

if (profile$data_structure == "panel") {
  p_df   <- pdata.frame(df, index = c(u, t))
  fe_plm <- tryCatch(plm(f_ctrl, data = p_df, model = "within"), error = function(e) NULL)
  re_plm <- tryCatch(plm(f_ctrl, data = p_df, model = "random"), error = function(e) NULL)
  
  if (!is.null(fe_plm) && !is.null(re_plm)) {
    ht <- tryCatch(plm::phtest(fe_plm, re_plm), error = function(e) NULL)
    if (!is.null(ht)) { ht_stat <- unname(ht$statistic); ht_p <- ht$p.value }
  }
  if (!is.null(fe_plm)) {
    bg <- tryCatch(plm::pbgtest(fe_plm), error = function(e) NULL)
    if (!is.null(bg)) {
      sc_stat  <- unname(bg$statistic)
      sc_p     <- bg$p.value
      sc_label <- "Breusch-Godfrey/Wooldridge (Panel Serial Corr.)"
    }
  }
} else if (profile$data_structure == "time_series") {
  bg_ts <- tryCatch(lmtest::bgtest(lm_pool, order = 2), error = function(e) NULL)
  if (!is.null(bg_ts)) {
    sc_stat  <- unname(bg_ts$statistic)
    sc_p     <- bg_ts$p.value
    sc_label <- "Breusch-Godfrey (Time-Series Autocorrelation, lag 2)"
  }
}

cooks_d   <- cooks.distance(lm_pool)
high_infl <- sum(cooks_d > (4 / nrow(df)), na.rm = TRUE)
m_no_infl <- tryCatch(
  run_primary_spec(y, df[!is.na(cooks_d) & cooks_d <= (4 / nrow(df)), ]),
  error = function(e) NULL
)

# ------------------------------------------------------------------------------
# 2. Robustness Specs: Winsorized, Log, IHS (asinh), Cook's D, Placebo Timing
# ------------------------------------------------------------------------------
rob_models <- list("Baseline Primary" = core$primary_model)

if (profile$outcome_type != "binary") {
  m_win <- tryCatch(run_primary_spec("outcome_win", df), error = function(e) NULL)
  if (!is.null(m_win)) rob_models[["Winsorized (1%/99%)"]] <- m_win
  
  m_ihs <- tryCatch(run_primary_spec("outcome_ihs", df), error = function(e) NULL)
  if (!is.null(m_ihs)) rob_models[["IHS (asinh) Outcome"]] <- m_ihs
}

if (profile$outcome_type %in% c("positive_continuous", "nonneg_with_zeros") &&
    sum(!is.na(df$outcome_log)) >= 20L) {
  m_log <- tryCatch(run_primary_spec("outcome_log", df), error = function(e) NULL)
  if (!is.null(m_log)) rob_models[["Log Outcome"]] <- m_log
}

if (!is.null(m_no_infl)) rob_models[["Drop High Cook's D"]] <- m_no_infl

# Placebo Timing (valid only for absorbing binary panel DiD)
placebo_p <- NA_real_
if (profile$data_structure == "panel" &&
    profile$treatment_type %in% c("binary_staggered", "binary_single_cohort") &&
    !is.null(cfg$treated_id) && !is.null(cfg$cohort_id) &&
    all(c(cfg$treated_id, cfg$cohort_id) %in% names(df))) {
  
  placebo_df <- df %>%
    filter(.data[[d]] == 0L) %>%
    mutate(placebo_did = as.integer(
      .data[[cfg$treated_id]] == 1L &
        .data[[t]] >= (.data[[cfg$cohort_id]] + cfg$placebo_shift)
    ))
  
  if (n_distinct(placebo_df$placebo_did) == 2L && sum(placebo_df$placebo_did == 1L) >= 5L) {
    m_placebo <- tryCatch(
      feols(as.formula(paste0(y, " ~ placebo_did", if (has_ctrls) paste0(" + ", x_s) else "", " | ", u, " + ", t)),
            data = placebo_df, vcov = as.formula(paste0("~", u))),
      error = function(e) NULL
    )
    if (!is.null(m_placebo)) {
      rob_models[["Placebo Timing"]] <- m_placebo
      pt <- broom::tidy(m_placebo) %>% filter(term == "placebo_did")
      if (nrow(pt) > 0) placebo_p <- pt$p.value[1]
    }
  }
}

# ------------------------------------------------------------------------------
# 3. Randomization Inference (Fisher Exact Permutation Test)
#    Supports absorbing panel cohorts AND binary cross-sections.
# ------------------------------------------------------------------------------
obs_beta <- unname(coef(core$primary_model)[d])
ri_pval  <- NA_real_

if (isTRUE(cfg$run$rand_inference)) {
  perm_betas <- NULL
  
  if (profile$data_structure == "panel" &&
      profile$treatment_type %in% c("binary_staggered", "binary_single_cohort") &&
      !is.null(cfg$cohort_id) && cfg$cohort_id %in% names(df)) {
    
    unit_treat_map <- df %>% distinct(.data[[u]], .data[[cfg$cohort_id]])
    f_perm <- as.formula(paste0(y, " ~ perm_did", if (has_ctrls) paste0(" + ", x_s) else "", " | ", u, " + ", t))
    
    perm_betas <- vapply(seq_len(cfg$ri_perms), function(b) {
      shuffled <- sample(unit_treat_map[[cfg$cohort_id]])
      perm_map <- tibble(!!u := unit_treat_map[[u]], perm_cohort = shuffled)
      p_tmp <- df %>%
        left_join(perm_map, by = u) %>%
        mutate(perm_did = as.integer(perm_cohort < 9999L & .data[[t]] >= perm_cohort))
      fit_b <- feols(f_perm, data = p_tmp, notes = FALSE)
      unname(coef(fit_b)["perm_did"])
    }, numeric(1))
    
  } else if (profile$data_structure == "cross_section" && profile$treatment_type == "binary_non_panel") {
    f_perm <- as.formula(paste0(y, " ~ perm_did", if (has_ctrls) paste0(" + ", x_s) else ""))
    perm_betas <- vapply(seq_len(cfg$ri_perms), function(b) {
      p_tmp <- df %>% mutate(perm_did = sample(.data[[d]]))
      fit_b <- feols(f_perm, data = p_tmp, notes = FALSE)
      unname(coef(fit_b)["perm_did"])
    }, numeric(1))
  }
  
  if (!is.null(perm_betas)) {
    ri_pval <- mean(abs(perm_betas) >= abs(obs_beta), na.rm = TRUE)
    
    p_ri <- ggplot(tibble(beta = perm_betas), aes(x = beta)) +
      geom_histogram(bins = 30, fill = "grey75", color = "white") +
      geom_vline(xintercept = obs_beta, color = "#b22222", linewidth = 1.1) +
      labs(
        title    = "Randomization Inference (Permutation Distribution)",
        subtitle = sprintf("Observed beta = %.3f | Fisher exact p-value = %.4f (%d permutations)",
                           obs_beta, ri_pval, cfg$ri_perms),
        x        = "Permuted Treatment Estimate", y = "Frequency"
      )
    ggsave(here::here("output/figures/fig3_randomization_inference.png"), p_ri, width = 7, height = 4.2, dpi = 300)
  }
}

# ------------------------------------------------------------------------------
# 4. Omitted Variable Bias Sensitivity (Cinelli & Hazlett 2020)
# ------------------------------------------------------------------------------
rv_q1  <- NA_real_
rv_qa  <- NA_real_
bm_var <- if (has_ctrls) ctrl_vars[1] else NULL

if (isTRUE(cfg$run$ovb_sensemakr) && !is.null(bm_var)) {
  fe_add <- if (profile$data_structure %in% c("panel", "repeated_cross_section")) {
    paste0(" + factor(", u, ") + factor(", t, ")")
  } else {
    ""
  }
  lm_ovb <- tryCatch(
    lm(as.formula(paste0(y, " ~ ", rhs_ctrl, fe_add)), data = df),
    error = function(e) NULL
  )
  if (!is.null(lm_ovb)) {
    sens <- tryCatch(
      sensemakr::sensemakr(
        model                = lm_ovb,
        treatment            = d,
        benchmark_covariates = bm_var,
        kd                   = 1:3
      ),
      error = function(e) NULL
    )
    if (!is.null(sens)) {
      rv_q1 <- sens$sensitivity_stats$rv_q
      rv_qa <- sens$sensitivity_stats$rv_qa
      png(here::here("output/figures/fig4_ovb_sensitivity.png"), width = 7, height = 5, units = "in", res = 300)
      plot(sens)
      dev.off()
    }
  }
}

# ------------------------------------------------------------------------------
# Tables 7A & 7B Export
# ------------------------------------------------------------------------------
diag_rows <- tibble(
  Test = c(
    "Breusch-Pagan (Heteroskedasticity)",
    "Ramsey RESET (Functional Form)",
    "Shapiro-Wilk (Residual Normality)",
    if (profile$data_structure == "panel") "Hausman Test (FE vs. Random Effects)",
    if (!is.na(sc_p)) sc_label,
    "Cook's Distance Influential Obs (> 4/N)",
    if (!is.na(ri_pval)) "Randomization Inference (Fisher Exact p)",
    if (!is.na(rv_q1))   "Cinelli-Hazlett Robustness Value (RV_q=1)",
    if (!is.na(rv_qa))   "Cinelli-Hazlett Significance RV (RV_q=1, alpha=0.05)"
  ),
  Statistic = round(c(
    unname(bp_test$statistic), unname(rs_test$statistic), unname(sw_test$statistic),
    if (profile$data_structure == "panel") ht_stat,
    if (!is.na(sc_p)) sc_stat,
    high_infl,
    if (!is.na(ri_pval)) obs_beta,
    if (!is.na(rv_q1))   rv_q1,
    if (!is.na(rv_qa))   rv_qa
  ), 3),
  p_value = round(c(
    bp_test$p.value, rs_test$p.value, sw_test$p.value,
    if (profile$data_structure == "panel") ht_p,
    if (!is.na(sc_p)) sc_p,
    NA_real_,
    if (!is.na(ri_pval)) ri_pval,
    if (!is.na(rv_q1))   NA_real_,
    if (!is.na(rv_qa))   NA_real_
  ), 4)
)

save_df_table(
  diag_rows,
  stem  = "tab7a_diagnostics_summary",
  title = "Table 7A: Formal Specification Diagnostics, Randomization Inference, and OVB Sensitivity"
)

save_model_table(
  rob_models,
  stem  = "tab7b_robustness_checks",
  title = "Table 7B: Robustness Checks and Placebo Specification"
)

# Save structured audit metrics for 05_analyst_brief.R
get_beta <- function(mod, term_name = d) {
  if (is.null(mod)) return(NA_real_)
  unname(coef(mod)[term_name])
}

audit_04 <- list(
  bp_p           = bp_test$p.value,
  reset_p        = rs_test$p.value,
  shapiro_p      = sw_test$p.value,
  hausman_p      = ht_p,
  serial_corr_p  = sc_p,
  high_infl_n    = high_infl,
  beta_baseline  = obs_beta,
  beta_winsor    = get_beta(rob_models[["Winsorized (1%/99%)"]]),
  beta_no_infl   = get_beta(m_no_infl),
  beta_ihs       = get_beta(rob_models[["IHS (asinh) Outcome"]]),
  placebo_p      = placebo_p,
  ri_pval        = ri_pval,
  rv_q1          = rv_q1,
  rv_qa          = rv_qa,
  benchmark_var  = bm_var
)
saveRDS(audit_04, here::here("data/analysis/audit_metrics_04.rds"))

message("04_diagnostics_robustness complete: Tables 7A-7B and diagnostic plots exported.")