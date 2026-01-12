# 00_requirements.R

required_pkgs <- c(
  "data.table",
  "lubridate",
  "dplyr",
  "tidyr",
  "geosphere",
  "stringr",
  "readxl",
  "ggplot2",
  "ggtern",
  "Metrics",
  "cluster",
  "rlang"
)

install_if_missing <- function(pkgs) {
  missing <- pkgs[!pkgs %in% rownames(installed.packages())]
  if (length(missing)) {
    message("Installing: ", paste(missing, collapse = ", "))
    install.packages(missing, dependencies = TRUE)
  } else {
    message("All required packages already installed.")
  }
}

load_packages <- function(pkgs) {
  invisible(lapply(pkgs, function(p) {
    suppressPackageStartupMessages(library(p, character.only = TRUE))
  }))
}

install_if_missing(required_pkgs)
load_packages(required_pkgs)
