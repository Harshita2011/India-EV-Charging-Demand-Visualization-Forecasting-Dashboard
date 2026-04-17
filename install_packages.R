packages <- c(
  "shiny",
  "bslib",
  "dplyr",
  "ggplot2",
  "readr",
  "stringr",
  "tidyr",
  "scales",
  "leaflet",
  "sf",
  "geodata"
)

new_packages <- packages[!(packages %in% installed.packages()[, "Package"])]
if (length(new_packages)) {
  install.packages(new_packages, repos = "https://cloud.r-project.org")
}
