# test_e2e_100.R
# End-to-end test: search 1 year, sample 100, download XML, extract refs, check URLs.

source(here::here("R", "00_packages.R"))
source(here::here("R", "utils.R"))
source(here::here("R", "01_search_epmc.R"))
source(here::here("R", "03_extract_webpage_refs.R"))
source(here::here("R", "04_check_urls.R"))

# Use a test-specific output directory
TEST_DIR <- fs::path(PROJECT_ROOT, "data", "test_e2e")
TEST_SEARCH_DIR <- fs::path(TEST_DIR, "search")
TEST_XML_DIR    <- fs::path(TEST_DIR, "xml")
TEST_PROC_DIR   <- fs::path(TEST_DIR, "processed")
for (d in c(TEST_SEARCH_DIR, TEST_XML_DIR, TEST_PROC_DIR)) fs::dir_create(d)

cat("=== End-to-End Test: 100 articles from 10 days of Jan 2020 ===\n\n")

# ---- Step 1: Search a 10-day window -----------------------------------------
cat("--- Step 1: Search EuropePMC for 2020-01-01 to 2020-01-10 ---\n")

test_query <- '(OPEN_ACCESS:y) AND (SRC:"MED") AND (FIRST_PDATE:[2020-01-01 TO 2020-01-10])'
out_path_search <- fs::path(TEST_SEARCH_DIR, "epmc_search_2020_10days.rds")
existing <- load_or_skip(out_path_search)
if (existing$skipped) {
  search_results <- existing$data
} else {
  n_hits <- europepmc::epmc_hits(test_query)
  cat(sprintf("  Hits: %d\n", n_hits))
  search_results <- europepmc::epmc_search(
    query = test_query, output = "parsed", limit = n_hits + 100, verbose = FALSE
  )
  saveRDS(search_results, out_path_search)
}
cat(sprintf("  Found %d articles\n", nrow(search_results)))

# ---- Step 2: Sample 100 and download XML ------------------------------------
cat("\n--- Step 2: Sample 100 and download XML ---\n")
set.seed(SEED)
with_pmcid <- search_results |> dplyr::filter(!is.na(pmcid) & nzchar(pmcid))
sampled <- dplyr::slice_sample(with_pmcid, n = min(nrow(with_pmcid), 100)) |>
  dplyr::select(pmcid, pmid, pubYear, title, journalTitle)
cat(sprintf("  Sampled %d articles\n", nrow(sampled)))

saveRDS(sampled, fs::path(TEST_PROC_DIR, "samples.rds"))

# Download XML
cat("  Downloading XML files...\n")
download_log <- purrr::pmap(sampled, function(pmcid, pmid, pubYear, title, journalTitle) {
  year_dir <- fs::path(TEST_XML_DIR, pubYear)
  fs::dir_create(year_dir)
  out_path <- fs::path(year_dir, paste0(pmcid, ".xml"))

  if (fs::file_exists(out_path)) {
    return(list(pmcid = pmcid, status = "exists", error_msg = NA_character_))
  }

  tryCatch({
    xml_doc <- europepmc::epmc_ftxt(pmcid)
    xml2::write_xml(xml_doc, out_path)
    list(pmcid = pmcid, status = "ok", error_msg = NA_character_)
  }, error = function(e) {
    list(pmcid = pmcid, status = "error", error_msg = conditionMessage(e))
  })
}, .progress = "Downloading")

log_df <- dplyr::bind_rows(download_log)
cat("\n  Download results:\n")
print(dplyr::count(log_df, status))

# ---- Step 3: Extract webpage references --------------------------------------
cat("\n--- Step 3: Extract webpage references ---\n")
xml_files <- fs::dir_ls(TEST_XML_DIR, recurse = TRUE, glob = "*.xml")
cat(sprintf("  Processing %d XML files...\n", length(xml_files)))

all_refs <- purrr::map_dfr(xml_files, extract_webpage_refs_from_xml, .progress = "Parsing")

if (nrow(all_refs) == 0) {
  cat("  WARNING: No references with ext-link found. This is unusual.\n")
} else {
  # Normalize and filter
  all_refs <- all_refs |>
    dplyr::mutate(
      cited_url_raw = cited_url,
      cited_url     = purrr::map_chr(cited_url, normalize_url),
      is_doi        = purrr::map_lgl(cited_url, is_doi_url),
      domain_class  = extract_domain_vec(cited_url)
    ) |>
    dplyr::filter(!is_doi) |>
    dplyr::select(-is_doi)

  # Join with samples
  all_refs <- all_refs |>
    dplyr::left_join(sampled |> dplyr::select(pmcid, pubYear, journalTitle), by = "pmcid")

  cat(sprintf("  Total refs with URLs: %d\n", nrow(all_refs)))
  cat(sprintf("  Webpage-type refs: %d\n", sum(all_refs$is_webpage_type)))
  cat(sprintf("  Unique URLs: %d\n", dplyr::n_distinct(all_refs$cited_url)))
  cat(sprintf("  Articles with refs: %d / %d\n", dplyr::n_distinct(all_refs$pmcid), nrow(sampled)))

  cat("\n  Publication types:\n")
  print(dplyr::count(all_refs, publication_type, sort = TRUE))

  cat("\n  Domain classes:\n")
  print(dplyr::count(all_refs, domain_class, sort = TRUE))

  saveRDS(all_refs, fs::path(TEST_PROC_DIR, "webpage_refs.rds"))
}

# ---- Step 4: Check a subset of URLs -----------------------------------------
cat("\n--- Step 4: Check URLs (max 20 for speed) ---\n")
if (nrow(all_refs) > 0) {
  # Pick up to 20 unique URLs to test
  test_urls <- all_refs |>
    dplyr::filter(is_webpage_type) |>
    dplyr::distinct(cited_url, ref_title) |>
    head(20)

  cat(sprintf("  Checking %d URLs...\n", nrow(test_urls)))

  url_results <- purrr::map2_dfr(
    test_urls$cited_url, test_urls$ref_title,
    function(url, title) {
      result <- tryCatch(
        as_tibble(check_one_url(url, title)),
        error = function(e) {
          tibble(
            cited_url = url,
            live_status = "check_error",
            live_reachable = NA,
            live_http_status = NA_integer_,
            live_final_url = NA_character_,
            live_error = conditionMessage(e),
            page_title = NA_character_,
            title_similarity = NA_real_,
            title_match = NA,
            archive_available = NA,
            archive_snapshot_url = NA_character_,
            archive_timestamp = NA_character_,
            archive_http_status = NA_integer_,
            archive_error = NA_character_
          )
        }
      )
      cat(sprintf("    %s -> live=%s, archived=%s\n",
                  str_trunc(url, 60),
                  result$live_reachable %||% "?",
                  result$archive_available %||% "?"))
      result
    }
  )

  cat(sprintf("\n  Live check summary:\n"))
  print(dplyr::count(url_results, live_reachable))

  cat(sprintf("\n  Wayback summary:\n"))
  print(dplyr::count(url_results, archive_available))

  cat(sprintf("\n  Title match (among live):\n"))
  live_with_title <- url_results |> dplyr::filter(live_reachable == TRUE, !is.na(title_match))
  if (nrow(live_with_title) > 0) {
    print(dplyr::count(live_with_title, title_match))
  } else {
    cat("  No live URLs with title match data\n")
  }

  saveRDS(url_results, fs::path(TEST_PROC_DIR, "url_checks.rds"))
} else {
  cat("  Skipping — no refs to check\n")
}

cat("\n=== End-to-End Test Complete ===\n")
cat(sprintf("Test data saved in: %s\n", TEST_DIR))
