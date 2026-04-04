# 02_sample_and_download.R
# Step 2: Sample 1000 articles per year and download their full-text XML.

source(here::here("R", "00_packages.R"))
source(here::here("R", "utils.R"))

#' Load all search results and combine into one data frame.
load_all_search_results <- function(search_dir = DIR_SEARCH) {
  rds_files <- fs::dir_ls(search_dir, glob = "*.rds")
  if (length(rds_files) == 0) {
    cli::cli_abort("No search result files found in {search_dir}. Run 01_search_epmc.R first.")
  }
  cli::cli_alert_info("Loading {length(rds_files)} search result files...")
  purrr::map_dfr(rds_files, readRDS)
}

#' Sample up to SAMPLE_SIZE articles per year.
sample_pmcids <- function(all_results, sample_size = SAMPLE_SIZE, seed = SEED) {
  set.seed(seed)

  # Keep only records with a valid pmcid
  with_pmcid <- all_results |>
    dplyr::filter(!is.na(pmcid) & nzchar(pmcid))

  cli::cli_alert_info("{nrow(with_pmcid)} articles have a PMCID out of {nrow(all_results)} total")

  # Shuffle within each year, then take up to sample_size per year
  sampled <- with_pmcid |>
    dplyr::group_by(pubYear) |>
    dplyr::sample_frac(1) |>
    dplyr::slice_head(n = sample_size) |>
    dplyr::ungroup() |>
    dplyr::select(pmcid, pmid, pubYear, title, journalTitle)

  cli::cli_alert_success("Sampled {nrow(sampled)} articles across {dplyr::n_distinct(sampled$pubYear)} years")
  sampled
}

#' Download a single article's full-text XML.
download_one_xml <- function(pmcid, year, xml_dir = DIR_XML, rate_limit = RATE_LIMIT_EPMC) {
  year_dir <- fs::path(xml_dir, year)
  ensure_dir(year_dir)
  out_path <- fs::path(year_dir, paste0(pmcid, ".xml"))

  if (fs::file_exists(out_path)) {
    return(list(pmcid = pmcid, status = "exists", error_msg = NA_character_))
  }

  result <- tryCatch({
    xml_doc <- europepmc::epmc_ftxt(pmcid)
    xml2::write_xml(xml_doc, out_path)
    list(pmcid = pmcid, status = "ok", error_msg = NA_character_)
  }, error = function(e) {
    list(pmcid = pmcid, status = "error", error_msg = conditionMessage(e))
  })

  Sys.sleep(rate_limit)
  result
}

#' Download all sampled articles.
download_all_xml <- function(samples, xml_dir = DIR_XML) {
  n <- nrow(samples)
  cli::cli_alert_info("Downloading XML for {n} articles...")

  log <- purrr::pmap(samples, function(pmcid, pmid, pubYear, title, journalTitle) {
    result <- download_one_xml(pmcid, pubYear, xml_dir)
    if (result$status == "error") {
      cli::cli_alert_warning("{pmcid}: {result$error_msg}")
    }
    result
  }, .progress = "Downloading XML")

  dplyr::bind_rows(log)
}

# ---- Run ---------------------------------------------------------------------

if (sys.nframe() == 0) {
  samples_path <- fs::path(DIR_PROCESSED, "samples.rds")
  log_path     <- fs::path(DIR_PROCESSED, "download_log.rds")

  # Load and sample
  existing <- load_or_skip(samples_path)
  if (existing$skipped) {
    samples <- existing$data
  } else {
    all_results <- load_all_search_results()
    samples <- sample_pmcids(all_results)
    saveRDS(samples, samples_path)
    cli::cli_alert_success("Sample manifest saved to {samples_path}")
  }

  # Download XML
  download_log <- download_all_xml(samples)
  saveRDS(download_log, log_path)

  # Summary
  log_df <- dplyr::bind_rows(download_log)
  cli::cli_h2("Download Summary")
  print(dplyr::count(log_df, status))
  cli::cli_alert_success("Download log saved to {log_path}")
}
