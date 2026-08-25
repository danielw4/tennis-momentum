if (interactive() || identical(Sys.getenv("RENV_AUTOLOAD"), "true")) {
  if (Sys.getenv("RENV_PATHS_ROOT") == "") {
    Sys.setenv(RENV_PATHS_ROOT = file.path(getwd(), "renv", "local"))
  }
  Sys.setenv(RENV_CONFIG_SANDBOX_ENABLED = "FALSE")
  source("renv/activate.R")
}
