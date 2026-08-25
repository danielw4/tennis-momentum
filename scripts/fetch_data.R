#!/usr/bin/env Rscript

suppressPackageStartupMessages({
  library(fs)
  library(glue)
  library(tibble)
})

#' Fetch Pinned Raw Data
#'
#' Downloads MCP and TML files from pinned GitHub SHAs, skipping existing files.
#'
#' @return Invisibly returns the manifest tibble.
fetch_data <- function() {
  started_at <- Sys.time()
  message(glue("[fetch_data] started {format(started_at, '%Y-%m-%d %H:%M:%S')}"))

  mcp_sha <- "2c59eef194967e688b69e73df344184a06322cd8"
  tml_sha <- "c5537eed87d8a76f3adb598cdf506d885872923b"

  root <- here::here()
  mcp_dir <- file.path(root, "data", "raw", "mcp")
  tml_dir <- file.path(root, "data", "raw", "tml")
  dir_create(mcp_dir)
  dir_create(tml_dir)

  mcp_files <- c(
    "charting-m-matches.csv",
    "charting-m-points-2010s.csv",
    "charting-m-points-2020s.csv"
  )
  tml_files <- paste0(2011:2026, ".csv")

  for (file in mcp_files) {
    url <- glue(
      "https://raw.githubusercontent.com/JeffSackmann/tennis_MatchChartingProject/{mcp_sha}/{file}"
    )
    download_one(url, file.path(mcp_dir, file))
  }

  for (file in tml_files) {
    url <- glue("https://raw.githubusercontent.com/Tennismylife/TML-Database/{tml_sha}/{file}")
    optional <- identical(file, "2026.csv")
    download_one(url, file.path(tml_dir, file), optional = optional)
  }

  manifest <- tibble(
    source = c(rep("mcp", length(mcp_files)), rep("tml", length(tml_files))),
    file = c(mcp_files, tml_files),
    path = c(file.path(mcp_dir, mcp_files), file.path(tml_dir, tml_files)),
    exists = file_exists(path),
    size_bytes = ifelse(exists, file_size(path), NA_real_)
  )

  print(manifest)
  elapsed <- difftime(Sys.time(), started_at, units = "secs")
  message(glue("[fetch_data] finished in {round(as.numeric(elapsed), 1)} seconds"))
  invisible(manifest)
}

#' Download One File If Needed
#'
#' @param url Raw GitHub URL.
#' @param dest Destination path.
#' @param optional If TRUE, a missing upstream file is reported instead of fatal.
#' @return Invisibly returns TRUE when downloaded and FALSE when skipped.
download_one <- function(url, dest, optional = FALSE) {
  if (file_exists(dest)) {
    message(glue("[fetch_data] skip existing {dest}"))
    return(invisible(FALSE))
  }

  message(glue("[fetch_data] download {url}"))
  tryCatch(
    {
      if (requireNamespace("curl", quietly = TRUE)) {
        curl::curl_download(url, destfile = dest, quiet = FALSE, mode = "wb")
      } else {
        utils::download.file(url, destfile = dest, mode = "wb", quiet = FALSE)
      }
      TRUE
    },
    error = function(e) {
      if (file_exists(dest)) {
        file_delete(dest)
      }
      msg <- conditionMessage(e)
      if (optional && grepl("404|not found|not resolve|could not resolve", msg, ignore.case = TRUE)) {
        warning(glue("optional file unavailable: {url}: {msg}"), call. = FALSE)
        return(invisible(FALSE))
      }
      stop(glue("failed to download {url}: {msg}"), call. = FALSE)
    }
  )
}

if (sys.nframe() == 0L) {
  fetch_data()
}
