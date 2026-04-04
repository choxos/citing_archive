# 00_packages.R
# Package loading and global configuration for the web citation decay study.

if (!requireNamespace("pacman", quietly = TRUE)) install.packages("pacman")

pacman::p_load(
  europepmc,
  xml2,
  httr2,
  dplyr,
  tidyr,
  purrr,
  stringr,
  rvest,
  jsonlite,
  ggplot2,
  furrr,
  future,
  urltools,
  glue,
  cli,
  fs
)

# ---- Global constants --------------------------------------------------------

YEARS        <- 2000:2025
SAMPLE_SIZE  <- 1000
SEED         <- 20260328

RATE_LIMIT_EPMC    <- 0.2   # seconds between EuropePMC requests
RATE_LIMIT_URL     <- 0.1   # seconds between target URL checks (different domains)
RATE_LIMIT_WAYBACK <- 0.1   # seconds between Wayback API calls
HTTP_TIMEOUT       <- 10    # seconds
USER_AGENT         <- "citing-archive-r-study/0.1 (+https://github.com/choxos/citing_archive)"

HEAD_FALLBACK_CODES <- c(403L, 405L, 406L, 429L, 500L, 501L)

# ---- Directory paths ---------------------------------------------------------

PROJECT_ROOT <- here::here()
DIR_SEARCH   <- fs::path(PROJECT_ROOT, "data", "raw", "search")
DIR_XML      <- fs::path(PROJECT_ROOT, "data", "raw", "xml")
DIR_PROCESSED <- fs::path(PROJECT_ROOT, "data", "processed")
DIR_REPORTS  <- fs::path(PROJECT_ROOT, "data", "reports")
DIR_FIGURES  <- fs::path(PROJECT_ROOT, "data", "reports", "figures")

# Ensure all directories exist
for (d in c(DIR_SEARCH, DIR_XML, DIR_PROCESSED, DIR_REPORTS, DIR_FIGURES)) {
  fs::dir_create(d)
}
