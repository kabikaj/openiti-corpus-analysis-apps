#!/usr/bin/env Rscript
args <- commandArgs(trailingOnly = TRUE)
repos <- Sys.getenv("CRAN", unset = "https://cloud.r-project.org")
options(repos = c(CRAN = repos))

ensure_pkg <- function(pkg) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg, repos = repos)
  }
}

ensure_pkg("remotes")
ensure_pkg("renv")
ensure_pkg("pak")
ensure_pkg("jsonlite")
ensure_pkg("shiny")

parse_description_packages <- function(desc_file) {
  dcf <- read.dcf(desc_file)
  fields <- intersect(colnames(dcf), c("Depends", "Imports", "Suggests"))
  if (!length(fields)) return(character())
  raw <- paste(dcf[1, fields], collapse = ",")
  parts <- trimws(unlist(strsplit(raw, ",")))
  parts <- gsub("\\s*\\(.*?\\)", "", parts)
  parts <- setdiff(parts, c("R", ""))
  unique(parts)
}

scan_r_packages <- function(app_dir) {
  files <- list.files(app_dir, pattern = "\\.[RrqQ]$", recursive = TRUE, full.names = TRUE)
  if (!length(files)) return(character())
  txt <- unlist(lapply(files, function(f) {
    tryCatch(readLines(f, warn = FALSE, encoding = "UTF-8"), error = function(e) character())
  }))
  # library(pkg) / require(pkg)
  pat_lib <- "(?:library|require)\\s*\\(\\s*([A-Za-z][A-Za-z0-9._]*)"
  hits_lib <- regmatches(txt, gregexpr(pat_lib, txt, perl = TRUE))
  pkgs_lib <- gsub(pat_lib, "\\1", unlist(hits_lib), perl = TRUE)
  # pkg::function() namespace references
  pat_ns <- "([A-Za-z][A-Za-z0-9._]*)::+"
  hits_ns <- regmatches(txt, gregexpr(pat_ns, txt, perl = TRUE))
  pkgs_ns <- gsub(pat_ns, "\\1", unlist(hits_ns), perl = TRUE)
  pkgs <- unique(c(pkgs_lib, pkgs_ns))
  setdiff(pkgs, c("", "base", "stats", "utils", "methods", "graphics", "grDevices", "datasets"))
}

install_missing <- function(pkgs) {
  pkgs <- unique(pkgs[nzchar(pkgs)])
  pkgs <- pkgs[!vapply(pkgs, requireNamespace, quietly = TRUE, FUN.VALUE = logical(1))]
  if (!length(pkgs)) return(invisible(NULL))
  message("Installing missing packages: ", paste(pkgs, collapse = ", "))
  tryCatch({
    pak::pkg_install(pkgs, ask = FALSE)
  }, error = function(e) {
    message("pak failed; retrying with install.packages(): ", conditionMessage(e))
    install.packages(pkgs, repos = repos)
  })
}

for (app_dir in args) {
  message("\n=== Processing app: ", app_dir, " ===")
  if (!dir.exists(app_dir)) {
    stop("App directory not found: ", app_dir)
  }

  renv_lock <- file.path(app_dir, "renv.lock")
  desc_file <- file.path(app_dir, "DESCRIPTION")

  if (file.exists(renv_lock)) {
    message("Found renv.lock; attempting renv::restore()")
    tryCatch({
      renv::restore(project = app_dir, lockfile = renv_lock, prompt = FALSE, clean = FALSE)
    }, error = function(e) {
      message("renv restore failed: ", conditionMessage(e))
    })
  }

  if (file.exists(desc_file)) {
    message("Found DESCRIPTION; attempting remotes::install_deps()")
    tryCatch({
      remotes::install_deps(app_dir, dependencies = TRUE, upgrade = "never")
    }, error = function(e) {
      message("install_deps failed: ", conditionMessage(e))
      install_missing(parse_description_packages(desc_file))
    })
  }

  scanned <- scan_r_packages(app_dir)
  if (length(scanned)) {
    install_missing(scanned)
  }
}
