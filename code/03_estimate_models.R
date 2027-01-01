# ==============================================================================
# 03_estimate_models.R
# Adaptive main estimation progression (Table 4), optional/advanced estimators
# (Table 5), subgroup heterogeneity (Table 6), event-study & quantile plots.
# ==============================================================================

df      <- readRDS(here::here("data/analysis/analysis_panel.rds"))
profile <- readRDS(here::here("data/analysis/design_profile.rds"))

y         <- cfg$outcome
d         <- cfg$treatment
u         <- cfg$unit_id
t         <- cfg$time_id
ctrl_vars <- cfg$controls[cfg$controls %in% names(df)]
x_s       <- if (length(ctrl_vars) > 0) paste(ctrl_vars, collapse = " + ") else NULL
has_ctrls <- !is.null(x_s)

has_u <- !is.null(u) && u %in% names(df)
has_t <- !is.null(t) && t %in% names(df)

# Helper to build formulas safely even when controls are empty
rhs_ctrl <- if (has_ctrls) paste0(d, " + ", x_s) else d

f_base <- as.formula(paste0(y, " ~ ", d))
f_ctrl <- as.formula(paste0(y, " ~ ", rhs_ctrl))

skipped_models <- tibble(Estimator = character(), Reason = character())
log_skip <- function(est, reason) {
  skipped_models <<- bind_rows(skipped_models, tibble(Estimator = est, Reason = reason))
  message("Skipped [", est, "]: ", reason)
}

# ------------------------------------------------------------------------------
# Table 4: Geometry-Adaptive Main Estimation Progression
# ------------------------------------------------------------------------------
main_models        <- list()
primary_model      <- NULL
primary_model_name <- ""
primary_formula    <- f_ctrl
primary_vcov       <- "HC3"

if (profile$data_structure %in% c("panel", "repeated_cross_section")) {
  f_ufe   <- as.formula(paste0(y, " ~ ", rhs_ctrl, " | ", u))
  f_twfe  <- as.formula(paste0(y, " ~ ", rhs_ctrl, " | ", u, " + ", t))
  cl_u    <- as.formula(paste0("~", u))
  cl_tw   <- as.formula(paste0("~", u, " + ", t))
  panel_f <- as.formula(paste0("~", u, " + ", t))
  
  m_ols  <- feols(f_base, data = df, vcov = "HC3")
  m_ctrl <- feols(f_ctrl, data = df, vcov = "HC3")
  m_ufe  <- feols(f_ufe,  data = df, vcov = cl_u)
  m_twfe <- feols(f_twfe, data = df, vcov = cl_u)
  m_twcl <- feols(f_twfe, data = df, vcov = cl_tw)
  
  main_models[["(1) OLS (HC3)"]]        <- m_ols
  if (has_ctrls) main_models[["(2) + Controls"]] <- m_ctrl
  main_models[["(3) Entity FE"]]        <- m_ufe
  main_models[["(4) TWFE (Cluster)"]]   <- m_twfe
  main_models[["(5) TWFE (2-Way Cl.)"]] <- m_twcl
  
  if (profile$data_structure == "panel" && profile$n_times >= 4L) {
    m_dk <- tryCatch(
      feols(f_twfe, data = df, panel.id = panel_f, vcov = "DK"),
      error = function(e) NULL
    )
    if (!is.null(m_dk)) main_models[["(6) TWFE (Drisc-Kr.)"]] <- m_dk
  }
  
  primary_model      <- m_twfe
  primary_model_name <- "TWFE (Entity-Clustered SE)"
  primary_formula    <- f_twfe
  primary_vcov       <- cl_u
  tab4_notes         <- "Standard errors in parentheses. Columns (4)+ include entity and time fixed effects."
  
} else if (profile$data_structure == "time_series") {
  df$._ts_id <- 1L
  ts_panel   <- as.formula(paste0("~._ts_id + ", t))
  f_trend    <- as.formula(paste0(y, " ~ ", rhs_ctrl, " + ", t))
  
  m_ols   <- feols(f_base,  data = df, panel.id = ts_panel, vcov = "NW")
  m_ctrl  <- feols(f_ctrl,  data = df, panel.id = ts_panel, vcov = "NW")
  m_trend <- feols(f_trend, data = df, panel.id = ts_panel, vcov = "NW")
  
  main_models[["(1) OLS (Newey-West)"]]      <- m_ols
  if (has_ctrls) main_models[["(2) + Controls (NW)"]] <- m_ctrl
  main_models[["(3) + Linear Trend (NW)"]]   <- m_trend
  
  primary_model      <- if (has_ctrls) m_ctrl else m_ols
  primary_model_name <- "Time-Series OLS (Newey-West HAC SE)"
  primary_formula    <- if (has_ctrls) f_ctrl else f_base
  primary_vcov       <- "NW"
  tab4_notes         <- "Newey-West heteroskedasticity and autocorrelation consistent (HAC) standard errors in parentheses."
  
} else {
  # Pure cross-section
  m_ols  <- feols(f_base, data = df, vcov = "HC3")
  m_ctrl <- feols(f_ctrl, data = df, vcov = "HC3")
  
  main_models[["(1) Bivariate OLS (HC3)"]] <- m_ols
  if (has_ctrls) main_models[["(2) + Controls (HC3)"]] <- m_ctrl
  
  primary_model      <- if (has_ctrls) m_ctrl else m_ols
  primary_model_name <- "Cross-Sectional OLS (HC3)"
  primary_formula    <- if (has_ctrls) f_ctrl else f_base
  primary_vcov       <- "HC3"
  tab4_notes         <- "HC3 heteroskedasticity-robust standard errors in parentheses."
}

save_model_table(
  main_models,
  stem  = "tab4_main_models",
  title = "Table 4: Main Regression Progression and Standard Error Specifications",
  notes = tab4_notes
)

# ------------------------------------------------------------------------------
# Dynamic Event Study (Sun & Abraham 2021) + Joint Pre-Trends Wald Test
# ------------------------------------------------------------------------------
pretrend_p  <- NA_real_
sunab_att   <- NA_real_
sunab_se    <- NA_real_
sunab_p     <- NA_real_
m_sunab     <- NULL

if (isTRUE(cfg$run$event_study)) {
  es_valid <- profile$data_structure == "panel" &&
    profile$treatment_type %in% c("binary_staggered", "binary_single_cohort") &&
    !is.null(cfg$cohort_id) && cfg$cohort_id %in% names(df)
  
  if (es_valid) {
    rhs_es <- paste0("sunab(", cfg$cohort_id, ", ", t, ")", if (has_ctrls) paste0(" + ", x_s) else "")
    f_es   <- as.formula(paste0(y, " ~ ", rhs_es, " | ", u, " + ", t))
    m_sunab <- feols(f_es, data = df, vcov = as.formula(paste0("~", u)))
    
    # Aggregate ATT (estimate, SE, p-value) from Sun-Abraham
    sunab_ct  <- tryCatch(summary(m_sunab, agg = "ATT")$coeftable, error = function(e) NULL)
    sunab_att <- if (!is.null(sunab_ct) && "ATT" %in% rownames(sunab_ct)) sunab_ct["ATT", 1] else NA_real_
    sunab_se  <- if (!is.null(sunab_ct) && "ATT" %in% rownames(sunab_ct)) sunab_ct["ATT", 2] else NA_real_
    sunab_p   <- if (!is.null(sunab_ct) && "ATT" %in% rownames(sunab_ct)) sunab_ct["ATT", 4] else NA_real_
    
    # Joint Wald F-test on all pre-treatment leads (k <= -2)
    es_terms  <- names(coef(m_sunab))
    pre_leads <- es_terms[stringr::str_detect(es_terms, paste0("^", t, "::-"))]
    if (length(pre_leads) >= 1L) {
      pretrend_p <- tryCatch(
        fixest::wald(m_sunab, keep = paste0("^", t, "::-"), print = FALSE)$p,
        error = function(e) NA_real_
      )
    }
    
    es_tidy <- broom::tidy(m_sunab, conf.int = TRUE) %>%
      filter(stringr::str_detect(term, paste0("^", t, "::"))) %>%
      mutate(rel_period = as.numeric(stringr::str_remove(term, paste0("^", t, "::"))))
    
    es_plot_df <- bind_rows(
      es_tidy,
      tibble(rel_period = -1, estimate = 0, conf.low = 0, conf.high = 0)
    ) %>% arrange(rel_period)
    
    sub_txt <- sprintf(
      "95%% CIs clustered by %s; t = -1 normalized to 0%s",
      u,
      if (!is.na(pretrend_p)) sprintf(" | Joint pre-trends p = %.3f", pretrend_p) else ""
    )
    
    p_es <- ggplot(es_plot_df, aes(x = rel_period, y = estimate)) +
      geom_hline(yintercept = 0, color = "grey45", linetype = "dashed") +
      geom_vline(xintercept = -0.5, color = "#b22222", linetype = "dotted", linewidth = 0.7) +
      geom_ribbon(aes(ymin = conf.low, ymax = conf.high), fill = "#1f4e79", alpha = 0.15) +
      geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = 0.18, color = "#1f4e79") +
      geom_point(size = 2.6, color = "#1f4e79") +
      labs(
        title    = "Dynamic Treatment Effects (Sun & Abraham 2021)",
        subtitle = sub_txt,
        x        = "Event Time (Periods Relative to Treatment)",
        y        = "Estimated Effect"
      )
    
    ggsave(here::here("output/figures/fig1_event_study.png"), p_es, width = 7.5, height = 4.6, dpi = 300)
    ggsave(here::here("output/figures/fig1_event_study.pdf"), p_es, width = 7.5, height = 4.6)
  } else {
    log_skip("Sun & Abraham Event Study",
             paste0("Requires panel with absorbing binary cohorts (detected: ",
                    profile$data_structure, " / ", profile$treatment_type, ")."))
  }
}

# ------------------------------------------------------------------------------
# Table 5: Alternative & Optional Estimators (Auto-Guarded Against Invalid Specs)
# ------------------------------------------------------------------------------
opt_models <- list("Primary (Ref)" = primary_model)
iv_first_f <- NA_real_

# A. Logit (automatically added for binary 0/1 outcomes!)
if (profile$outcome_type == "binary") {
  m_logit <- tryCatch(
    feglm(primary_formula, data = df, family = binomial("logit"), vcov = primary_vcov),
    error = function(e) NULL
  )
  if (!is.null(m_logit)) opt_models[["Logit (Log-Odds)"]] <- m_logit
}

# B. PPML / Poisson (requires Y >= 0)
if (isTRUE(cfg$run$ppml)) {
  if (profile$outcome_type != "continuous_with_negatives") {
    m_ppml <- tryCatch({
      if (profile$data_structure == "time_series") {
        fepois(primary_formula, data = df, panel.id = as.formula(paste0("~._ts_id + ", t)), vcov = "NW")
      } else {
        fepois(primary_formula, data = df, vcov = primary_vcov)
      }
    }, error = function(e) NULL)
    if (!is.null(m_ppml)) opt_models[["PPML (Log-Points)"]] <- m_ppml
  } else {
    log_skip("PPML (Poisson)", "Outcome contains negative values; Poisson pseudo-ML requires Y >= 0.")
  }
}

# C. Quantile Regression (invalid for binary 0/1 outcomes)
if (isTRUE(cfg$run$quantile_reg)) {
  if (profile$outcome_type != "binary") {
    taus <- c(0.10, 0.25, 0.50, 0.75, 0.90)
    qr_rhs <- if (has_t && profile$data_structure != "time_series") {
      paste0(rhs_ctrl, " + factor(", t, ")")
    } else {
      rhs_ctrl
    }
    f_qr <- as.formula(paste0(y, " ~ ", qr_rhs))
    
    qr_fits <- tryCatch(
      setNames(lapply(taus, function(q) suppressWarnings(quantreg::rq(f_qr, tau = q, data = df))),
               paste0("Q", taus * 100)),
      error = function(e) NULL
    )
    
    if (!is.null(qr_fits)) {
      opt_models[["Median (Q50)"]] <- qr_fits[["Q50"]]
      
      qr_df <- map_dfr(taus, function(q) {
        s   <- suppressWarnings(summary(qr_fits[[paste0("Q", q * 100)]], se = "nid")$coefficients)
        est <- s[d, "Value"]; se <- s[d, "Std. Error"]
        tibble(tau = q, estimate = est, lo = est - 1.96 * se, hi = est + 1.96 * se)
      })
      
      p_qr <- ggplot(qr_df, aes(x = tau, y = estimate)) +
        geom_hline(yintercept = coef(primary_model)[d], linetype = "dashed", color = "#b22222") +
        geom_ribbon(aes(ymin = lo, ymax = hi), fill = "#2b6cb0", alpha = 0.18) +
        geom_line(color = "#2b6cb0", linewidth = 0.9) +
        geom_point(size = 2.6, color = "#2b6cb0") +
        scale_x_continuous(breaks = taus, labels = paste0(taus * 100, "th")) +
        labs(
          title    = "Distributional Effects Across Outcome Quantiles",
          subtitle = paste0("Blue: Quantile regression (95% CI); Red dashed line: ", primary_model_name),
          x        = "Outcome Quantile", y = "Treatment Effect"
        )
      ggsave(here::here("output/figures/fig2_quantile_effects.png"), p_qr, width = 7, height = 4.4, dpi = 300)
    }
  } else {
    log_skip("Quantile Regression", "Binary 0/1 outcome makes conditional quantiles degenerate.")
  }
}

# D. Random Effects (panel only)
if (isTRUE(cfg$run$random_effects)) {
  if (profile$data_structure == "panel") {
    m_re <- tryCatch({
      p_df <- pdata.frame(df, index = c(u, t))
      plm(f_ctrl, data = p_df, model = "random")
    }, error = function(e) NULL)
    if (!is.null(m_re)) opt_models[["Random Effects"]] <- m_re
  } else {
    log_skip("Random Effects", paste0("Requires panel data (detected: ", profile$data_structure, ")."))
  }
}

# E. Weighted Least Squares (requires positive weights)
if (isTRUE(cfg$run$wls)) {
  if (!is.null(cfg$weights) && cfg$weights %in% names(df) && all(na.omit(df[[cfg$weights]]) > 0)) {
    w_form <- as.formula(paste0("~", cfg$weights))
    m_wls  <- tryCatch({
      if (profile$data_structure == "time_series") {
        feols(primary_formula, data = df, weights = w_form,
              panel.id = as.formula(paste0("~._ts_id + ", t)), vcov = "NW")
      } else {
        feols(primary_formula, data = df, weights = w_form, vcov = primary_vcov)
      }
    }, error = function(e) NULL)
    if (!is.null(m_wls)) opt_models[["WLS (Weighted)"]] <- m_wls
  } else {
    log_skip("WLS (Weighted)", "No strictly positive weight column configured/found.")
  }
}

# F. 2SLS / Instrumental Variables (extracts First-Stage F-stat!)
if (isTRUE(cfg$run$iv_2sls)) {
  if (!is.null(cfg$instrument) && cfg$instrument %in% names(df)) {
    exog_part <- if (has_ctrls) x_s else "1"
    fe_part   <- if (profile$data_structure %in% c("panel", "repeated_cross_section")) {
      paste0(" | ", u, " + ", t, " | ")
    } else {
      " | "
    }
    f_iv <- as.formula(paste0(y, " ~ ", exog_part, fe_part, d, " ~ ", cfg$instrument))
    
    m_iv <- tryCatch({
      if (profile$data_structure == "time_series") {
        feols(f_iv, data = df, panel.id = as.formula(paste0("~._ts_id + ", t)), vcov = "NW")
      } else {
        feols(f_iv, data = df, vcov = primary_vcov)
      }
    }, error = function(e) NULL)
    
    if (!is.null(m_iv)) {
      opt_models[["2SLS / IV"]] <- m_iv
      iv_first_f <- tryCatch(
        as.numeric(fixest::fitstat(m_iv, "ivf")[[1]]$stat),
        error = function(e) NA_real_
      )
    }
  } else {
    log_skip("2SLS / IV", "No instrument column configured/found.")
  }
}

# G. Double-Selection LASSO (Belloni-Chernozhukov-Hansen 2014)
if (isTRUE(cfg$run$double_lasso)) {
  if (has_ctrls) {
    fe_terms <- c(
      if (profile$data_structure %in% c("panel", "repeated_cross_section") && has_u) paste0("factor(", u, ")"),
      if (profile$data_structure %in% c("panel", "repeated_cross_section") && has_t) paste0("factor(", t, ")")
    )
    lasso_parts <- c(
      if (length(ctrl_vars) >= 2L) paste0("(", x_s, ")^2") else x_s,
      fe_terms
    )
    x_mat <- model.matrix(as.formula(paste0("~ ", paste(lasso_parts, collapse = " + "), " - 1")), data = df)
    
    if (ncol(x_mat) >= 2L) {
      cv_y <- cv.glmnet(x_mat, df[[y]], alpha = 1)
      cv_d <- cv.glmnet(x_mat, df[[d]], alpha = 1)
      
      sel_y     <- rownames(coef(cv_y, s = "lambda.min"))[as.vector(coef(cv_y, s = "lambda.min") != 0)]
      sel_d     <- rownames(coef(cv_d, s = "lambda.min"))[as.vector(coef(cv_d, s = "lambda.min") != 0)]
      sel_union <- setdiff(union(sel_y, sel_d), "(Intercept)")
      
      x_sel        <- as_tibble(x_mat[, sel_union, drop = FALSE])
      names(x_sel) <- make.names(names(x_sel), unique = TRUE)
      
      post_df           <- bind_cols(tibble(y_tmp = df[[y]], d_tmp = df[[d]]), x_sel)
      names(post_df)[1:2] <- c(y, d)
      
      lasso_rhs <- if (ncol(x_sel) > 0) paste(c(d, names(x_sel)), collapse = " + ") else d
      opt_models[["Post-Double LASSO"]] <- feols(
        as.formula(paste0(y, " ~ ", lasso_rhs)),
        data = post_df, vcov = "HC3"
      )
    }
  } else {
    log_skip("Post-Double LASSO", "Requires at least 1 control variable.")
  }
}

save_model_table(
  opt_models,
  stem      = "tab5_optional_estimators",
  title     = "Table 5: Alternative and Optional Econometric Estimators",
  coef_keep = setNames(c("Treatment Effect", "Treatment Effect"), c(d, paste0("fit_", d))),
  notes     = "Compares primary specification against applicable alternative estimators (invalid models auto-skipped)."
)

# H. Non-Parametric GAM Functional Form Check
gam_nonlin_vars <- character(0)
if (isTRUE(cfg$run$gam_nonparam) && has_ctrls) {
  smoothable <- ctrl_vars[vapply(ctrl_vars, function(v) n_distinct(df[[v]]) >= 8L, logical(1))]
  if (length(smoothable) > 0) {
    gam_terms <- paste0("s(", smoothable, ", k = 5)", collapse = " + ")
    time_part <- if (has_t && profile$data_structure != "time_series") paste0(" + factor(", t, ")") else ""
    f_gam     <- as.formula(paste0(y, " ~ ", d, " + ", gam_terms, time_part))
    gam_fit   <- tryCatch(mgcv::gam(f_gam, data = df, method = "REML"), error = function(e) NULL)
    if (!is.null(gam_fit)) {
      capture.output(summary(gam_fit), file = here::here("output/logs/gam_nonparametric_check.txt"))
      s_tbl <- summary(gam_fit)$s.table
      if (!is.null(s_tbl)) {
        # EDF > 2 and p < 0.05 indicates meaningful nonlinearity in control
        gam_nonlin_vars <- rownames(s_tbl)[s_tbl[, "edf"] > 2 & s_tbl[, "p-value"] < 0.05]
      }
    }
  }
}

# ------------------------------------------------------------------------------
# Table 6: Subgroup Heterogeneity
# ------------------------------------------------------------------------------
het_summary <- NULL
if (isTRUE(cfg$run$heterogeneity)) {
  if (!is.null(cfg$subgroup) && cfg$subgroup %in% names(df) &&
      n_distinct(na.omit(df[[cfg$subgroup]])) >= 2L) {
    groups <- unique(na.omit(df[[cfg$subgroup]]))
    het_models <- list()
    for (g in groups) {
      sub_df <- filter(df, .data[[cfg$subgroup]] == g)
      if (nrow(sub_df) >= 15L) {
        fit_g <- tryCatch({
          if (profile$data_structure == "time_series") {
            feols(primary_formula, data = sub_df,
                  panel.id = as.formula(paste0("~._ts_id + ", t)), vcov = "NW")
          } else {
            feols(primary_formula, data = sub_df, vcov = primary_vcov)
          }
        }, error = function(e) NULL)
        if (!is.null(fit_g)) het_models[[paste("Subgroup:", g)]] <- fit_g
      }
    }
    if (length(het_models) >= 2L) {
      save_model_table(
        het_models,
        stem  = "tab6_heterogeneity",
        title = "Table 6: Subgroup Heterogeneity Analysis",
        notes = paste0("Separate estimations (", primary_model_name, ") within each level of ", cfg$subgroup, ".")
      )
      het_summary <- map_dfr(names(het_models), function(nm) {
        ct <- broom::tidy(het_models[[nm]]) %>% filter(term == d)
        if (nrow(ct) == 0) return(NULL)
        tibble(Subgroup = nm, Estimate = ct$estimate[1], SE = ct$std.error[1], p_value = ct$p.value[1])
      })
    }
  } else {
    log_skip("Subgroup Heterogeneity", "No subgroup column with >= 2 levels configured/found.")
  }
}

# Extract clean comparison summary across all Table 5 models for 05_analyst_brief.R
extract_coef_row <- function(mod, label) {
  ct <- tryCatch({
    if (inherits(mod, "rq")) {
      suppressWarnings(broom::tidy(mod, se.type = "nid"))
    } else {
      broom::tidy(mod)
    }
  }, error = function(e) NULL)
  if (is.null(ct)) return(NULL)
  row <- ct %>% filter(term %in% c(d, paste0("fit_", d)))
  if (nrow(row) == 0) return(NULL)
  tibble(
    Estimator = label,
    Estimate  = row$estimate[1],
    SE        = if ("std.error" %in% names(row)) row$std.error[1] else NA_real_,
    p_value   = if ("p.value"   %in% names(row)) row$p.value[1]   else NA_real_
  )
}

est_comparison <- bind_rows(
  imap_dfr(opt_models, extract_coef_row),
  if (!is.na(sunab_att)) tibble(
    Estimator = "Sun & Abraham (ATT)",
    Estimate  = sunab_att,
    SE        = sunab_se,
    p_value   = sunab_p
  )
)

prim_tidy <- extract_coef_row(primary_model, primary_model_name)

saveRDS(
  list(
    primary_model      = primary_model,
    primary_model_name = primary_model_name,
    primary_formula    = primary_formula,
    primary_vcov       = primary_vcov,
    m_ols              = main_models[[1]]
  ),
  here::here("data/analysis/fitted_core.rds")
)

audit_03 <- list(
  primary_model_name = primary_model_name,
  primary_beta       = prim_tidy$Estimate[1],
  primary_se         = prim_tidy$SE[1],
  primary_p          = prim_tidy$p_value[1],
  ols_beta           = unname(coef(main_models[[1]])[d]),
  sunab_att          = sunab_att,
  pretrend_p         = pretrend_p,
  iv_first_f         = iv_first_f,
  gam_nonlin_vars    = gam_nonlin_vars,
  est_comparison     = est_comparison,
  het_summary        = het_summary,
  skipped_models     = skipped_models
)
saveRDS(audit_03, here::here("data/analysis/audit_metrics_03.rds"))

message("03_estimate_models complete: Tables 4-6 and figures exported.")