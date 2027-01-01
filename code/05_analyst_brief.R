# ==============================================================================
# 05_analyst_brief.R
# Tier 1: Deterministic Econometric Analyst Brief (100% local, zero API key).
# Tier 2: Optional AI Research Co-Author via Posit's `ellmer` package using
#         environment variables stored safely in ~/.Renviron (never in Git!).
# ==============================================================================

profile  <- readRDS(here::here("data/analysis/design_profile.rds"))
audit_02 <- readRDS(here::here("data/analysis/audit_metrics_02.rds"))
audit_03 <- readRDS(here::here("data/analysis/audit_metrics_03.rds"))
audit_04 <- readRDS(here::here("data/analysis/audit_metrics_04.rds"))

fmt_num <- function(x, digits = 3) {
  if (is.null(x) || length(x) == 0 || is.na(x)) return("N/A")
  formatC(x, format = "f", digits = digits)
}

fmt_p <- function(p) {
  if (is.null(p) || length(p) == 0 || is.na(p)) return("N/A")
  if (p < 0.001) "< 0.001" else sprintf("%.4f", p)
}

# ------------------------------------------------------------------------------
# TIER 1: Build Deterministic Findings, Red Flags & Study Framing Brief
# ------------------------------------------------------------------------------
beta      <- audit_03$primary_beta
se        <- audit_03$primary_se
pval      <- audit_03$primary_p
y_mean    <- audit_02$outcome_mean
y_sd      <- audit_02$outcome_sd

sd_effect  <- if (!is.na(beta) && !is.na(y_sd)   && y_sd > 0)   beta / y_sd else NA_real_
pct_effect <- if (!is.na(beta) && !is.na(y_mean) && y_mean != 0) 100 * beta / abs(y_mean) else NA_real_

sig_verdict <- dplyr::case_when(
  is.na(pval) ~ "indeterminate (missing p-value)",
  pval < 0.01 ~ "highly statistically significant (p < 0.01)",
  pval < 0.05 ~ "statistically significant at the 5% level (p < 0.05)",
  pval < 0.10 ~ "marginally significant at the 10% level (p < 0.10)",
  TRUE        ~ "statistically indistinguishable from zero (p >= 0.10)"
)

direction <- if (!is.na(beta) && beta > 0) "positive" else if (!is.na(beta) && beta < 0) "negative" else "zero"

# Collect automated red flags and concrete data/study recommendations
red_flags <- character(0)
recs      <- character(0)

# 1. Selection bias / Fixed Effects shift
if (!is.na(audit_03$ols_beta) && !is.na(beta) && abs(audit_03$ols_beta - beta) > 0.25 * abs(beta)) {
  red_flags <- c(red_flags, sprintf(
    "**Large OLS-to-Primary Shift:** Bivariate OLS (%.3f) differs substantially from %s (%.3f), indicating strong unobserved unit/time confounding in raw correlations.",
    audit_03$ols_beta, audit_03$primary_model_name, beta
  ))
}

# 2. Pre-trends check (DiD)
if (!is.na(audit_03$pretrend_p)) {
  if (audit_03$pretrend_p < 0.05) {
    red_flags <- c(red_flags, sprintf(
      "**Parallel Trends Violation (p = %s):** Joint Wald test rejects zero pre-treatment leads in the Sun & Abraham event study.",
      fmt_p(audit_03$pretrend_p)
    ))
    recs <- c(recs, "**Address Pre-Trends:** Implement Rambachan & Roth (2023) `HonestDiD` sensitivity bounds, match treated/control units on pre-treatment outcome trajectories, or test unit-specific linear trends.")
  } else {
    recs <- c(recs, sprintf(
      "**Parallel Trends Supported (p = %s):** Pre-treatment event-study leads are jointly indistinguishable from zero—highlight Figure 1 prominently in the paper's identification section.",
      fmt_p(audit_03$pretrend_p)
    ))
  }
}

# 3. Staggered TWFE vs. Sun-Abraham divergence
if (profile$treatment_type == "binary_staggered" && !is.na(audit_03$sunab_att) && !is.na(beta)) {
  pct_gap <- 100 * abs(beta - audit_03$sunab_att) / max(abs(beta), 1e-6)
  if (pct_gap > 15) {
    red_flags <- c(red_flags, sprintf(
      "**Staggered TWFE Bias Risk:** TWFE (%.3f) diverges from Sun & Abraham ATT (%.3f) by %.1f%%, suggesting heterogeneous treatment timing weights.",
      beta, audit_03$sunab_att, pct_gap
    ))
    recs <- c(recs, "**Use Heterogeneity-Robust DiD as Main Spec:** Lead the paper with Sun & Abraham (2021) or Callaway & Sant'Anna (2021) rather than static TWFE.")
  }
}

# 4. Pre-treatment Covariate Imbalance
if (length(audit_02$imbalanced_vars) > 0) {
  red_flags <- c(red_flags, sprintf(
    "**Covariate Imbalance (|d| >= 0.25):** Treated and control groups differ meaningfully at baseline on: %s.",
    paste(audit_02$imbalanced_vars, collapse = ", ")
  ))
  recs <- c(recs, "**Improve Balance / Data Collection:** Collect additional pre-policy baseline covariates driving selection, or pair DiD with inverse probability weighting / doubly robust estimators.")
}

# 5. Multicollinearity (VIF)
if (nrow(audit_02$high_vif_vars) > 0) {
  vif_str <- paste0(audit_02$high_vif_vars$Variable, " (VIF=", audit_02$high_vif_vars$VIF, ")", collapse = ", ")
  red_flags <- c(red_flags, paste0("**Multicollinearity Warning:** High VIF detected in: ", vif_str, "."))
  recs <- c(recs, "**Prune Redundant Controls:** Drop or orthogonalize collinear controls (or lean on the Post-Double-Selection LASSO spec in Table 5).")
}

# 6. Weak Instruments (2SLS)
if (!is.na(audit_03$iv_first_f) && audit_03$iv_first_f < 10) {
  red_flags <- c(red_flags, sprintf(
    "**Weak Instrument Warning (First-Stage F = %.2f < 10):** 2SLS estimates may be severely biased toward OLS and have unreliable confidence intervals.",
    audit_03$iv_first_f
  ))
  recs <- c(recs, "**Strengthen IV Strategy:** Report Anderson-Rubin weak-IV-robust confidence sets or search for a stronger quasi-experimental policy instrument.")
}

# 7. Outlier & Winsorization Sensitivity
if (!is.na(audit_04$beta_winsor) && !is.na(beta) && abs(beta) > 1e-6) {
  win_gap <- 100 * abs(beta - audit_04$beta_winsor) / abs(beta)
  if (win_gap > 15) {
    red_flags <- c(red_flags, sprintf(
      "**Outlier Sensitivity:** Winsorizing the top/bottom 1%% shifts the estimate from %.3f to %.3f (%.1f%% change); %d observations exceed Cook's D > 4/N.",
      beta, audit_04$beta_winsor, win_gap, audit_04$high_infl_n
    ))
    recs <- c(recs, "**Audit Tail Observations:** Inspect high-Cook's-D rows for coding/reporting errors and feature Winsorized + Median (Quantile) specs in the paper.")
  }
}

# 8. Functional Form & Non-Linearity (RESET + GAM)
if (!is.na(audit_04$reset_p) && audit_04$reset_p < 0.05) {
  red_flags <- c(red_flags, sprintf(
    "**Functional Form Misspecification (Ramsey RESET p = %s):** Linear specification may omit nonlinearities or interaction terms.",
    fmt_p(audit_04$reset_p)
  ))
  if (length(audit_03$gam_nonlin_vars) > 0) {
    recs <- c(recs, paste0("**Add Nonlinear Controls:** GAM spline checks flagged nonlinear relationships in: ",
                           paste(audit_03$gam_nonlin_vars, collapse = ", "),
                           ". Consider polynomial terms, splines, or log/IHS transformations."))
  }
}

# 9. Hausman, Heteroskedasticity & Serial Correlation
if (!is.na(audit_04$hausman_p) && audit_04$hausman_p < 0.05) {
  recs <- c(recs, sprintf(
    "**Fixed Effects Formally Justified (Hausman p = %s):** Rejects Random Effects consistency—cite Table 7A to justify unit fixed effects.",
    fmt_p(audit_04$hausman_p)
  ))
}
if ((!is.na(audit_04$bp_p) && audit_04$bp_p < 0.05) || (!is.na(audit_04$serial_corr_p) && audit_04$serial_corr_p < 0.05)) {
  recs <- c(recs, "**Inference Requirement:** Significant heteroskedasticity and/or serial correlation detected—never report classical unclustered OLS standard errors; rely on Clustered, Driscoll-Kraay, or Newey-West SEs.")
}

# 10. Small Cluster Count Warning
if (profile$data_structure == "panel" && profile$n_units < 30L) {
  red_flags <- c(red_flags, sprintf(
    "**Few Clusters Warning (G = %d < 30):** Standard cluster-robust SEs can under-reject; asymptotic p-values may be over-confident.",
    profile$n_units
  ))
  recs <- c(recs, "**Small-Sample Inference:** Emphasize the Fisher Randomization Inference p-value (Figure 3) and consider Wild Cluster Bootstrap (`fwildclusterboot`).")
}

# 11. Placebo Timing Failure
if (!is.na(audit_04$placebo_p) && audit_04$placebo_p < 0.10) {
  red_flags <- c(red_flags, sprintf(
    "**Placebo Timing Alert (p = %s):** Shifting treatment %d periods earlier produces a statistically significant false effect, suggesting anticipation or pre-existing trends.",
    fmt_p(audit_04$placebo_p), cfg$placebo_shift
  ))
}

# 12. Omitted Variable Bias Sensitivity (Cinelli & Hazlett)
if (!is.na(audit_04$rv_q1)) {
  rv_pct <- 100 * audit_04$rv_q1
  if (rv_pct < 10) {
    red_flags <- c(red_flags, sprintf(
      "**High Omitted Variable Bias Vulnerability (RV_q=1 = %.1f%%):** A relatively weak unobserved confounder explaining just %.1f%% of residual variance in both treatment and outcome could erase the entire effect.",
      rv_pct, rv_pct
    ))
    recs <- c(recs, "**Collect Missing Confounders:** Because OVB sensitivity is tight, prioritize gathering time-varying confounders correlated with both treatment rollout and the outcome.")
  } else {
    recs <- c(recs, sprintf(
      "**Strong OVB Robustness (RV_q=1 = %.1f%%):** An unobserved confounder would have to explain over %.1f%% of residual variance in both treatment and outcome to explain away the estimate (cite Figure 4).",
      rv_pct, rv_pct
    ))
  }
}

# 13. Subgroup Heterogeneity Framing
if (!is.null(audit_03$het_summary) && nrow(audit_03$het_summary) >= 2L) {
  spread <- max(audit_03$het_summary$Estimate, na.rm = TRUE) - min(audit_03$het_summary$Estimate, na.rm = TRUE)
  if (!is.na(beta) && abs(beta) > 1e-6 && spread > 0.30 * abs(beta)) {
    het_lines <- paste0(audit_03$het_summary$Subgroup, " = ", round(audit_03$het_summary$Estimate, 3), collapse = "; ")
    recs <- c(recs, paste0("**Highlight Mechanism via Heterogeneity:** Subgroup estimates diverge meaningfully (", het_lines, ")—use Table 6 to discuss *why* the effect concentrates in one group."))
  }
}

if (length(red_flags) == 0) {
  red_flags <- "No major econometric red flags triggered across balance, multicollinearity, pre-trends, placebo, or OVB checks."
}

# Build Markdown tables for the brief
skipped_md <- if (nrow(audit_03$skipped_models) > 0) {
  paste(
    "| Estimator | Why It Was Automatically Skipped |",
    "| :--- | :--- |",
    paste0("| ", audit_03$skipped_models$Estimator, " | ", audit_03$skipped_models$Reason, " |", collapse = "\n"),
    sep = "\n"
  )
} else {
  "*All enabled estimators were mathematically valid for this dataset geometry.*"
}

comp_md <- paste(
  "| Estimator | Estimate | Std. Error | p-value |",
  "| :--- | :---: | :---: | :---: |",
  paste0(
    "| ", audit_03$est_comparison$Estimator,
    " | ", vapply(audit_03$est_comparison$Estimate, fmt_num, character(1)),
    " | ", vapply(audit_03$est_comparison$SE, fmt_num, character(1)),
    " | ", vapply(audit_03$est_comparison$p_value, fmt_p, character(1)), " |",
    collapse = "\n"
  ),
  sep = "\n"
)

brief_lines <- c(
  "# Automated Econometric Analyst Brief",
  sprintf("*Generated: %s | Source CSV: `%s`*", format(Sys.time(), "%Y-%m-%d %H:%M"), cfg$raw_file),
  "",
  "## 1. Executive Headline Finding",
  sprintf(
    "- **Primary Specification (`%s`):** Estimated treatment effect = **%s** (SE = %s, *p* %s) — **%s** (%s direction).",
    audit_03$primary_model_name, fmt_num(beta), fmt_num(se),
    if (!is.na(pval) && pval < 0.001) "< 0.001" else paste0("= ", fmt_p(pval)),
    sig_verdict, direction
  ),
  sprintf(
    "- **Economic Magnitude:** Equivalent to **%s standard deviations** of `%s` (SD = %s) and **%s%%** of the sample mean (%s).",
    fmt_num(sd_effect, 2), cfg$outcome, fmt_num(y_sd, 2), fmt_num(pct_effect, 1), fmt_num(y_mean, 2)
  ),
  sprintf(
    "- **Dataset Geometry:** `%s` | $N = %d$ clean rows (%d entities $\\times$ %d periods) | Outcome: `%s` | Treatment: `%s`.",
    profile$data_structure, profile$n_obs, profile$n_units, profile$n_times,
    profile$outcome_type, profile$treatment_type
  ),
  "",
  "## 2. Estimator Cross-Check (Consistency Across Methods)",
  comp_md,
  "",
  "## 3. Invalid / Automatically Skipped Estimators",
  skipped_md,
  "",
  "## 4. Diagnostic Red Flags & Threats to Validity",
  paste0("- ", red_flags),
  "",
  "## 5. Study Framing & Data Improvement Recommendations",
  paste0("- ", recs)
)

brief_text <- paste(brief_lines, collapse = "\n")
brief_path <- here::here("output/reports/analyst_brief.md")
writeLines(brief_text, brief_path)
message("Tier 1 deterministic brief saved to: ", brief_path)

# ------------------------------------------------------------------------------
# TIER 2: Optional AI Research Co-Author via Posit's `ellmer` Package
# Reads API keys strictly from ~/.Renviron (NEVER hardcoded in the repository!)
# ------------------------------------------------------------------------------
ai_cfg <- cfg$ai_analyst

if (isTRUE(ai_cfg$enabled)) {
  if (!requireNamespace("ellmer", quietly = TRUE)) {
    message(
      "AI Analyst enabled, but package 'ellmer' is not installed.\n",
      "Run install.packages('ellmer') in the Console, then re-run source('run_all.R')."
    )
  } else {
    provider <- tolower(ai_cfg$provider %||% "gemini")
    
    # Map provider to its standard environment variable name
    env_var <- switch(
      provider,
      "gemini"    = "GOOGLE_API_KEY",
      "openai"    = "OPENAI_API_KEY",
      "anthropic" = "ANTHROPIC_API_KEY",
      "ollama"    = "",
      stop("Unsupported ai_analyst$provider: ", provider)
    )
    
    key_ok <- (provider == "ollama") || nzchar(Sys.getenv(env_var))
    
    if (!key_ok) {
      message(
        "\n[AI Analyst Skipped — No API Key Detected]\n",
        "To keep your key safe and out of GitHub, store ", env_var, " in your local ~/.Renviron:\n",
        "  1. Run: usethis::edit_r_environ()   (or open ~/.Renviron)\n",
        "  2. Add: ", env_var, "=your_actual_key_here\n",
        "  3. Restart R (Session -> Restart R) and re-run source('run_all.R').\n"
      )
    } else {
      message("Running Tier 2 AI Research Co-Author via ellmer (", provider, ")...")
      
      sys_prompt <- paste(
        "You are a senior applied microeconomist and empirical journal referee (AEA / REStud standards).",
        "You will receive an automated statistical digest of an empirical pipeline (no raw microdata).",
        "Be candid, rigorous, and concrete—never exaggerate weak or noisy findings."
      )
      
      user_prompt <- paste(
        "### Study Context Provided by Researcher\n",
        ai_cfg$study_context %||% "No domain context provided.",
        "\n\n### Empirical Statistical Digest (From R Pipeline)\n",
        brief_text,
        "\n\n### Your Deliverable (Write in crisp Markdown)\n",
        "1. **Paper Positioning & Potential Literature Connection:** Based on the study context and sign/magnitude of the estimate, what economic theories or empirical literatures does this speak to? Explain why this result might align with OR contradict prior studies (mechanisms, institutional context, measurement, or identification differences).\n",
        "2. **Draft Research Framing:** Propose a compelling paper title, a 1-paragraph empirical abstract, and the cleanest identification narrative.\n",
        "3. **Referee #2 Critique (Data & Identification Weaknesses):** Identify the top 3 threats to causal inference given the exact diagnostics above.\n",
        "4. **Concrete Data Collection Roadmap:** Specify exact additional variables, administrative/public datasets, or quasi-experimental instruments the researcher should gather next to make this publishable."
      )
      
      chat_args <- list(system_prompt = sys_prompt)
      if (!is.null(ai_cfg$model)) chat_args$model <- ai_cfg$model
      
      chat <- tryCatch({
        switch(
          provider,
          "gemini"    = do.call(ellmer::chat_google_gemini, chat_args),
          "openai"    = do.call(ellmer::chat_openai,        chat_args),
          "anthropic" = do.call(ellmer::chat_anthropic,     chat_args),
          "ollama"    = do.call(ellmer::chat_ollama,        chat_args)
        )
      }, error = function(e) {
        warning("Failed to initialize ellmer chat: ", conditionMessage(e))
        NULL
      })
      
      if (!is.null(chat)) {
        ai_memo <- tryCatch(
          chat$chat(user_prompt, echo = "none"),
          error = function(e) {
            warning("AI Analyst API call failed: ", conditionMessage(e))
            NULL
          }
        )
        if (!is.null(ai_memo)) {
          ai_path <- here::here("output/reports/ai_research_memo.md")
          writeLines(c(
            "# AI Research Co-Author & Literature Positioning Memo",
            sprintf("*Provider: `%s` | Generated: %s*", provider, format(Sys.time(), "%Y-%m-%d %H:%M")),
            "> *Note: Generated solely from aggregated summary statistics in `analyst_brief.md`; no raw microdata was transmitted.*",
            "",
            ai_memo
          ), ai_path)
          message("Tier 2 AI research memo saved to: ", ai_path)
        }
      }
    }
  }
}

message("05_analyst_brief complete.")