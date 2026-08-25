#!/usr/bin/env Rscript

started_at <- Sys.time()
message("[run_phaseA] started")

source(here::here("scripts", "fetch_data.R"))
source(here::here("R", "fit_baseline.R"))

fetch_data()
run_fit_baseline()

message("[run_phaseA] snapshotting renv")
if (Sys.getenv("RENV_PATHS_ROOT") == "") {
  Sys.setenv(RENV_PATHS_ROOT = here::here("renv", "local"))
}
renv_ok <- tryCatch(
  {
    if (!dir.exists(here::here("renv"))) {
      renv::init(bare = TRUE)
    }
    renv::snapshot(library = .libPaths(), prompt = FALSE, force = TRUE)
    TRUE
  },
  error = function(e) {
    message("[run_phaseA] renv failed: ", conditionMessage(e))
    message("[run_phaseA] orchestrator command: RENV_PATHS_ROOT=", here::here("renv", "local"), " /opt/homebrew/bin/Rscript -e 'renv::init(bare=TRUE); renv::snapshot(prompt=FALSE)'")
    FALSE
  }
)

elapsed <- difftime(Sys.time(), started_at, units = "secs")
message("[run_phaseA] finished in ", round(as.numeric(elapsed), 1), " seconds; renv_ok=", renv_ok)
