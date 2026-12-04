# Run this file in R to install the packages used by app.R
packages <- c(
  "shiny",
  "bslib",
  "plotly",
  "dplyr",
  "lubridate",
  "readxl",
  "readr",
  "DT",
  "tidyr",
  "ggplot2",
  "shinyscreenshot",
  "openxlsx"
)

missing_packages <- packages[
  !vapply(packages, requireNamespace, logical(1), quietly = TRUE)
]

if (length(missing_packages) > 0) {
  install.packages(missing_packages)
}

message("Package checks complete.")
