# Package loading, directory initialization, and shared helpers.

required_pkgs <- c(
  "here", "tidyverse", "janitor", "fixest", "modelsummary",
  "lmtest", "car", "plm", "quantreg", "glmnet", "mgcv",
  "sensemakr", "patchwork"
)

missing_pkgs <- required_pkgs[!vapply(required_pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_pkgs) > 0) {
  message("Installing missing packages: ", paste(missing_pkgs, collapse = ", "))
  install.packages(missing_pkgs)
}

invisible(lapply(required_pkgs, library, character.only = TRUE))

# Ensure standard output folders exist
dirs <- c(
  "data/raw", "data/analysis",
  "output/tables", "output/figures", "output/logs", "output/reports"
)
invisible(lapply(here::here(dirs), dir.create, recursive = TRUE, showWarnings = FALSE))

# Clean publication ggplot theme
theme_paper <- function(base_size = 11) {
  theme_minimal(base_size = base_size) +
    theme(
      panel.grid.minor   = element_blank(),
      panel.grid.major.x = element_blank(),
      axis.line          = element_line(color = "grey30", linewidth = 0.4),
      plot.title         = element_text(face = "bold", size = base_size + 1),
      plot.subtitle      = element_text(color = "grey35", size = base_size - 1),
      legend.position    = "bottom",
      legend.title       = element_blank()
    )
}
theme_set(theme_paper())

# Higher-moment helpers (avoids extra package dependencies)
calc_skew <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) < 3 || sd(x) == 0) return(NA_real_)
  mean(((x - mean(x)) / sd(x))^3)
}

calc_excess_kurt <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) < 4 || sd(x) == 0) return(NA_real_)
  mean(((x - mean(x)) / sd(x))^4) - 3
}

winsorize_vec <- function(x, probs = c(0.01, 0.99)) {
  qs <- quantile(x, probs = probs, na.rm = TRUE, names = FALSE)
  pmin(pmax(x, qs[1]), qs[2])
}

# Dual exporter: writes both LaTeX (.tex) and preview HTML (.html)
save_df_table <- function(df, stem, title = NULL, notes = NULL) {
  tex_path  <- here::here("output/tables", paste0(stem, ".tex"))
  html_path <- here::here("output/tables", paste0(stem, ".html"))
  csv_path  <- here::here("output/tables", paste0(stem, ".csv"))
  
  modelsummary::datasummary_df(df, title = title, notes = notes, output = tex_path)
  modelsummary::datasummary_df(df, title = title, notes = notes, output = html_path)
  readr::write_csv(df, csv_path)
}

save_model_table <- function(models, stem, title = NULL, notes = NULL,
                             coef_keep = NULL, gof_omit = "AIC|BIC|Log.Lik") {
  tex_path  <- here::here("output/tables", paste0(stem, ".tex"))
  html_path <- here::here("output/tables", paste0(stem, ".html"))
  
  args <- list(
    models   = models,
    stars    = c("*" = 0.10, "**" = 0.05, "***" = 0.01),
    fmt      = 3,
    gof_omit = gof_omit,
    title    = title,
    notes    = notes
  )
  if (!is.null(coef_keep)) args$coef_map <- coef_keep
  
  do.call(modelsummary::modelsummary, c(args, list(output = tex_path)))
  do.call(modelsummary::modelsummary, c(args, list(output = html_path)))
}