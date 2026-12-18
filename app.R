# =========================================================
# WILDLIFE POPULATION MANAGEMENT SYSTEM
# MAIN APPLICATION
# =========================================================

# Required packages
required_packages <- c(
  "shiny",
  "shinydashboard",
  "readxl",
  "dplyr",
  "tidyr",
  "ggplot2",
  "DT",
  "lubridate",
  "stringr"
)

# Check and install missing packages
missing_packages <- required_packages[
  !vapply(
    required_packages,
    requireNamespace,
    logical(1),
    quietly = TRUE
  )
]

if (length(missing_packages) > 0) {
  install.packages(missing_packages)
}

# Load packages
invisible(
  lapply(required_packages, library, character.only = TRUE)
)

# Check working directory
cat("Current working directory:", getwd(), "\n")

# Check required scripts
required_files <- c("ui.R", "server.R")

missing_files <- required_files[
  !file.exists(required_files)
]

if (length(missing_files) > 0) {
  stop(
    paste(
      "The following files are missing:",
      paste(missing_files, collapse = ", "),
      "\nCurrent working directory:",
      getwd()
    )
  )
}

# Load UI
ui <- source(
  "ui.R",
  local = TRUE
)$value

# Load server
server <- source(
  "server.R",
  local = TRUE
)$value

# Launch application
shinyApp(
  ui = ui,
  server = server
)
