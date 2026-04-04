# 01_search_epmc.R
# Step 1: Search EuropePMC for open-access articles by year (2000-2025).
# Each year's results are saved as a separate RDS file.

source(here::here("R", "00_packages.R"))
source(here::here("R", "utils.R"))

MAX_RECORDS_PER_YEAR <- 10000

#' Search EuropePMC for a single year (capped at MAX_RECORDS_PER_YEAR).
search_one_year <- function(year, output_dir = DIR_SEARCH, force = FALSE) {
  out_path <- fs::path(output_dir, glue("epmc_search_{year}.rds"))

  existing <- load_or_skip(out_path, force)
  if (existing$skipped) return(existing$data)

  query <- glue(
    '(OPEN_ACCESS:y) AND (SRC:"MED") AND (FIRST_PDATE:[{year}-01 TO {year}-12])'
  )

  cli::cli_alert_info("Searching EuropePMC for year {year}...")
  cli::cli_alert("Query: {query}")

  n_hits <- europepmc::epmc_hits(query)
  fetch_limit <- min(n_hits, MAX_RECORDS_PER_YEAR)
  cli::cli_alert_success("Found {n_hits} articles for {year} (fetching {fetch_limit})")

  results <- europepmc::epmc_search(
    query   = query,
    output  = "parsed",
    limit   = fetch_limit,
    verbose = FALSE
  )

  cli::cli_alert_success("Retrieved {nrow(results)} records for {year}")

  saveRDS(results, out_path)
  Sys.sleep(RATE_LIMIT_EPMC)

  results
}

# ---- Run ---------------------------------------------------------------------

if (sys.nframe() == 0) {
  ensure_dir(DIR_SEARCH)

  all_results <- list()
  for (year in YEARS) {
    all_results[[as.character(year)]] <- search_one_year(year)
    Sys.sleep(1)  # polite delay between years
  }

  # Print summary
  summary_df <- purrr::imap_dfr(all_results, function(df, year) {
    tibble(year = as.integer(year), n_articles = nrow(df))
  })

  cli::cli_h2("Search Summary")
  print(summary_df, n = 30)
  cli::cli_alert_success("All years searched. Results in {DIR_SEARCH}")
}
