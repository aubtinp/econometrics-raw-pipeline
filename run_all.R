# Master replication script. Run from project root via source("run_all.R").

t_start <- Sys.time()
source(here::here("config.R"))
source(here::here("code/00_setup.R"))

log_file <- here::here("output/logs", paste0("run_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".log"))
sink(log_file, split = TRUE)

cat("=== Econometrics Pipeline Started:", as.character(t_start), "===\n\n")

steps <- c(
  "code/01_clean_and_audit.R",
  "code/02_descriptives_and_balance.R",
  "code/03_estimate_models.R",
  "code/04_diagnostics_robustness.R",
  "code/05_analyst_brief.R"
)

for (s in steps) {
  cat("\n--- Running:", s, "---\n")
  source(here::here(s))
}

cat("\n=== Pipeline Finished Successfully in",
    round(as.numeric(difftime(Sys.time(), t_start, units = "secs")), 1), "seconds ===\n\n")
cat("Generated tables:\n");  print(list.files(here::here("output/tables")))
cat("\nGenerated reports:\n"); print(list.files(here::here("output/reports")))
cat("\nGenerated figures:\n"); print(list.files(here::here("output/figures")))
cat("\nSession Info:\n");      print(sessionInfo())

sink()