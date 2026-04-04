# test_r_pipeline.R
# Validation tests for the R web citation decay pipeline.
# Run with: Rscript tests/test_r_pipeline.R

cat("=== Web Citation Decay Pipeline — Validation Tests ===\n\n")
errors <- 0
tests  <- 0

assert <- function(desc, expr) {
  tests <<- tests + 1
  result <- tryCatch(expr, error = function(e) {
    cat(sprintf("  FAIL [%s]: %s\n", desc, conditionMessage(e)))
    errors <<- errors + 1
    FALSE
  })
  if (isTRUE(result)) {
    cat(sprintf("  PASS [%s]\n", desc))
  } else if (!inherits(result, "error")) {
    cat(sprintf("  FAIL [%s]: expected TRUE, got %s\n", desc, deparse(result)))
    errors <<- errors + 1
  }
}

# ---- Test 1: Package loading ------------------------------------------------
cat("--- Test 1: Package loading ---\n")
assert("00_packages.R sources without error", {
  source(here::here("R", "00_packages.R"))
  TRUE
})
assert("utils.R sources without error", {
  source(here::here("R", "utils.R"))
  TRUE
})
assert("YEARS is defined correctly", {
  length(YEARS) == 26 && YEARS[1] == 2000 && YEARS[26] == 2025
})

# ---- Test 2: normalize_url --------------------------------------------------
cat("\n--- Test 2: normalize_url ---\n")
assert("strips trailing punctuation", {
  normalize_url("https://example.com/page.") == "https://example.com/page"
})
assert("adds https to www URLs", {
  normalize_url("www.example.com") == "https://www.example.com"
})
assert("balances trailing parens", {
  normalize_url("https://en.wikipedia.org/wiki/Test_(page))") ==
    "https://en.wikipedia.org/wiki/Test_(page)"
})
assert("returns NA for empty input", {
  is.na(normalize_url(""))
})
assert("returns NA for NA input", {
  is.na(normalize_url(NA))
})

# ---- Test 3: is_doi_url -----------------------------------------------------
cat("\n--- Test 3: is_doi_url ---\n")
assert("detects doi.org", {
  is_doi_url("https://doi.org/10.1234/test")
})
assert("detects dx.doi.org", {
  is_doi_url("https://dx.doi.org/10.1234/test")
})
assert("rejects non-DOI URL", {
  !is_doi_url("https://example.com/page")
})
assert("handles NA", {
  !is_doi_url(NA)
})

# ---- Test 4: extract_domain -------------------------------------------------
cat("\n--- Test 4: extract_domain ---\n")
assert(".gov domain", {
  extract_domain("https://www.nlm.nih.gov/page") == ".gov"
})
assert(".edu domain", {
  extract_domain("https://www.harvard.edu/page") == ".edu"
})
assert(".org domain", {
  extract_domain("https://europepmc.org/About") == ".org"
})
assert(".com domain", {
  extract_domain("https://www.google.com/page") == ".com"
})
assert("NA for bad URL", {
  is.na(extract_domain(NA))
})

# ---- Test 5: XML parsing with example.xml -----------------------------------
cat("\n--- Test 5: XML parsing (example.xml) ---\n")

source(here::here("R", "03_extract_webpage_refs.R"))

example_xml <- here::here("example.xml")
assert("example.xml exists", {
  file.exists(example_xml)
})

refs <- extract_webpage_refs_from_xml(example_xml)
assert("extracts non-zero references", {
  nrow(refs) > 0
})
assert("has expected columns", {
  all(c("pmcid", "ref_title", "cited_url", "publication_type", "is_webpage_type") %in% names(refs))
})
assert("extracts webpage-type refs", {
  sum(refs$is_webpage_type) > 0
})
assert("europepmc.org URL found", {
  any(grepl("europepmc.org", refs$cited_url, fixed = TRUE))
})
assert("extracts URLs (not NA)", {
  !any(is.na(refs$cited_url))
})

n_webpage <- sum(refs$publication_type == "webpage")
cat(sprintf("  INFO: Found %d total refs with ext-link, %d are publication-type='webpage'\n",
            nrow(refs), n_webpage))

# Show sample of extracted refs
cat("\n  Sample extracted refs:\n")
refs |>
  dplyr::filter(is_webpage_type) |>
  dplyr::select(ref_title, cited_url) |>
  head(5) |>
  print()

# ---- Test 6: URL normalization on extracted refs -----------------------------
cat("\n--- Test 6: URL normalization on extracted refs ---\n")
normalized <- purrr::map_chr(refs$cited_url, normalize_url)
assert("all normalized URLs are non-NA", {
  !any(is.na(normalized))
})
doi_flags <- purrr::map_lgl(normalized, is_doi_url)
cat(sprintf("  INFO: %d DOI URLs found (will be filtered out)\n", sum(doi_flags)))
assert("at least some non-DOI URLs remain", {
  sum(!doi_flags) > 0
})

# ---- Test 7: EuropePMC search (single year, quick test) ----------------------
cat("\n--- Test 7: EuropePMC search (year 2020, hits only) ---\n")
source(here::here("R", "01_search_epmc.R"))
assert("epmc_hits returns a positive count for 2020", {
  query <- '(OPEN_ACCESS:y) AND (SRC:"MED") AND (FIRST_PDATE:[2020-01 TO 2020-12])'
  n <- europepmc::epmc_hits(query)
  cat(sprintf("  INFO: %d hits for 2020\n", n))
  n > 0
})

# ---- Test 8: Wayback API (quick single-URL test) ----------------------------
cat("\n--- Test 8: Wayback API (single URL) ---\n")
source(here::here("R", "04_check_urls.R"))
wb <- check_wayback("https://europepmc.org/About")
assert("Wayback returns a result", {
  !is.null(wb$archive_available)
})
cat(sprintf("  INFO: archive_available=%s, snapshot=%s\n",
            wb$archive_available, wb$archive_snapshot_url %||% "none"))

# ---- Test 9: Live URL check -------------------------------------------------
cat("\n--- Test 9: Live URL check ---\n")
live <- check_live_url("https://europepmc.org/About")
assert("live check returns a result", {
  !is.null(live$live_status)
})
assert("europepmc.org is reachable", {
  isTRUE(live$live_reachable)
})
cat(sprintf("  INFO: status=%s, http=%s\n", live$live_status, live$live_http_status))

# ---- Summary -----------------------------------------------------------------
cat(sprintf("\n=== Results: %d/%d tests passed ===\n", tests - errors, tests))
if (errors > 0) {
  cat(sprintf("WARNING: %d test(s) FAILED\n", errors))
  quit(status = 1)
} else {
  cat("All tests passed!\n")
}
