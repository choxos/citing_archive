# utils.R
# Shared helper functions for the web citation decay study.

#' Normalize a URL: strip trailing punctuation, balance brackets, add scheme.
#' Ported from citing_archive/audit.py:102-113.
normalize_url <- function(url) {
  if (is.na(url) || !nzchar(url)) return(NA_character_)

  url <- trimws(url)
  url <- xml2::xml_text(xml2::read_html(paste0("<x>", url, "</x>")))
  url <- str_remove(url, "[.,;:'\"]+$")

  while (str_ends(url, "\\)") && str_count(url, "\\)") > str_count(url, "\\(")) {
    url <- str_sub(url, end = -2)
  }
  while (str_ends(url, "\\]") && str_count(url, "\\]") > str_count(url, "\\[")) {
    url <- str_sub(url, end = -2)
  }

  if (str_starts(url, regex("www\\.", ignore_case = TRUE))) {
    url <- paste0("https://", url)
  }

  url
}

#' Check if a URL points to a DOI resolver.
#' Ported from citing_archive/audit.py:116-119.
is_doi_url <- function(url) {
  if (is.na(url)) return(FALSE)
  host <- urltools::url_parse(url)$domain
  if (is.na(host)) return(FALSE)
  tolower(host) %in% c("doi.org", "dx.doi.org")
}

#' Extract the domain and classify it into a category.
extract_domain <- function(url) {
  if (is.na(url)) return(NA_character_)
  host <- urltools::url_parse(url)$domain
  if (is.na(host)) return(NA_character_)
  host <- tolower(host)

  dplyr::case_when(
    str_detect(host, "\\.gov($|\\.)") ~ ".gov",
    str_detect(host, "\\.edu($|\\.)") ~ ".edu",
    str_detect(host, "\\.org($|\\.)") ~ ".org",
    str_detect(host, "\\.com($|\\.)") ~ ".com",
    str_detect(host, "\\.int($|\\.)") ~ ".int",
    str_detect(host, "\\.io($|\\.)")  ~ ".io",
    TRUE ~ "other"
  )
}

#' Vectorized version of extract_domain.
extract_domain_vec <- function(urls) {
  vapply(urls, extract_domain, character(1), USE.NAMES = FALSE)
}

#' Load an RDS file if it exists (resumability helper).
#' Returns list(data = ..., skipped = TRUE/FALSE).
load_or_skip <- function(rds_path, force = FALSE) {
  if (!force && fs::file_exists(rds_path)) {
    cli::cli_alert_info("Skipping (already exists): {rds_path}")
    return(list(data = readRDS(rds_path), skipped = TRUE))
  }
  list(data = NULL, skipped = FALSE)
}

#' Ensure a directory exists.
ensure_dir <- function(path) {
  fs::dir_create(path)
}
