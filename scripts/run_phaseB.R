#!/usr/bin/env Rscript

started_at <- Sys.time()
message("[run_phaseB] started")

source(here::here("R", "fit_momentum.R"))

run_fit_momentum()

elapsed <- difftime(Sys.time(), started_at, units = "secs")
message("[run_phaseB] finished in ", round(as.numeric(elapsed), 1), " seconds")
