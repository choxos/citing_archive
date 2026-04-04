# 03_extract_webpage_refs.R
# Step 3: Parse downloaded XML files and extract webpage references.

source(here::here("R", "00_packages.R"))
source(here::here("R", "utils.R"))

#' Extract webpage references from a single JATS XML file.
#'
#' Looks for <mixed-citation publication-type="webpage"> elements and extracts
#' the URL, title, year, source, authors, and access date.
extract_webpage_refs_from_xml <- function(xml_path) {
  doc <- tryCatch(xml2::read_xml(xml_path), error = function(e) return(NULL))
  if (is.null(doc)) return(tibble())

  pmcid <- tools::file_path_sans_ext(basename(xml_path))

  # Article-level metadata
  article_title <- xml2::xml_find_first(doc, ".//article-title") |>
    xml2::xml_text(trim = TRUE)

  # Find all <ref> elements
  all_refs <- xml2::xml_find_all(doc, ".//ref-list//ref")
  if (length(all_refs) == 0) return(tibble())

  results <- list()

  for (i in seq_along(all_refs)) {
    ref <- all_refs[[i]]
    ref_id <- xml2::xml_attr(ref, "id")

    # Find mixed-citation inside this ref
    citation <- xml2::xml_find_first(ref, ".//mixed-citation")
    if (is.na(citation)) next

    pub_type <- xml2::xml_attr(citation, "publication-type")
    if (is.na(pub_type)) pub_type <- "unknown"

    # Extract ext-link URL
    ext_link <- xml2::xml_find_first(citation, ".//ext-link[@ext-link-type='uri']")
    if (is.na(ext_link)) next

    # Try xlink:href first, then plain href, then text content
    url <- xml2::xml_attr(ext_link, "href")
    if (is.na(url)) {
      # Try with explicit namespace
      ns <- xml2::xml_ns(doc)
      url <- xml2::xml_attr(ext_link, "xlink:href")
    }
    if (is.na(url)) {
      url <- xml2::xml_text(ext_link, trim = TRUE)
    }
    if (is.na(url) || !nzchar(url)) next

    # Classify: primary = webpage type, secondary = other type with ext-link
    is_webpage_type <- pub_type %in% c("webpage", "gov", "web")

    # Reference metadata
    ref_title <- xml2::xml_find_first(citation, ".//article-title") |>
      xml2::xml_text(trim = TRUE)
    ref_year <- xml2::xml_find_first(citation, ".//year") |>
      xml2::xml_text(trim = TRUE)
    ref_source <- xml2::xml_find_first(citation, ".//source") |>
      xml2::xml_text(trim = TRUE)

    # Access date from <comment> element
    comment_node <- xml2::xml_find_first(citation, ".//comment")
    comment_text <- if (!is.na(comment_node)) xml2::xml_text(comment_node, trim = TRUE) else NA_character_
    access_date <- if (!is.na(comment_text)) {
      str_extract(comment_text, "(?i)(?<=accessed\\s)[\\d\\s\\w,]+")
    } else {
      NA_character_
    }

    # Authors: collab or person-group
    collab <- xml2::xml_find_first(citation, ".//collab") |>
      xml2::xml_text(trim = TRUE)
    author_nodes <- xml2::xml_find_all(citation, ".//person-group//name")
    authors <- if (length(author_nodes) > 0) {
      purrr::map_chr(author_nodes, function(n) {
        surname <- xml2::xml_find_first(n, "surname") |> xml2::xml_text(trim = TRUE)
        given   <- xml2::xml_find_first(n, "given-names") |> xml2::xml_text(trim = TRUE)
        paste(surname, given)
      }) |> paste(collapse = "; ")
    } else {
      NA_character_
    }

    # Full citation text
    citation_text <- xml2::xml_text(citation, trim = TRUE)

    results[[length(results) + 1]] <- tibble(
      pmcid            = pmcid,
      article_title    = article_title,
      ref_id           = ref_id,
      ref_index        = i,
      publication_type = pub_type,
      is_webpage_type  = is_webpage_type,
      ref_title        = ref_title,
      ref_year         = ref_year,
      ref_source       = ref_source,
      cited_url        = url,
      access_date      = access_date,
      collab           = collab,
      authors          = authors,
      citation_text    = citation_text
    )
  }

  if (length(results) == 0) return(tibble())
  dplyr::bind_rows(results)
}

#' Process all XML files and extract webpage references.
extract_all_webpage_refs <- function(xml_dir = DIR_XML, samples_path = fs::path(DIR_PROCESSED, "samples.rds")) {
  # Find all XML files
  xml_files <- fs::dir_ls(xml_dir, recurse = TRUE, glob = "*.xml")
  if (length(xml_files) == 0) {
    cli::cli_abort("No XML files found in {xml_dir}. Run 02_sample_and_download.R first.")
  }
  cli::cli_alert_info("Processing {length(xml_files)} XML files...")

  # Extract from all files
  all_refs <- purrr::map_dfr(xml_files, extract_webpage_refs_from_xml, .progress = "Extracting refs")

  if (nrow(all_refs) == 0) {
    cli::cli_alert_warning("No webpage references found!")
    return(tibble())
  }

  # Normalize URLs and filter DOI URLs
  all_refs <- all_refs |>
    dplyr::mutate(
      cited_url_raw = cited_url,
      cited_url     = purrr::map_chr(cited_url, normalize_url),
      is_doi        = purrr::map_lgl(cited_url, is_doi_url),
      domain_class  = extract_domain_vec(cited_url)
    ) |>
    dplyr::filter(!is_doi) |>
    dplyr::select(-is_doi)

  # Join with sample manifest for pubYear and journalTitle
  if (fs::file_exists(samples_path)) {
    samples <- readRDS(samples_path)
    all_refs <- all_refs |>
      dplyr::left_join(
        samples |> dplyr::select(pmcid, pubYear, journalTitle),
        by = "pmcid"
      )
  }

  cli::cli_alert_success(
    "Extracted {nrow(all_refs)} webpage references from {dplyr::n_distinct(all_refs$pmcid)} articles"
  )
  all_refs
}

# ---- Run ---------------------------------------------------------------------

if (sys.nframe() == 0) {
  out_path <- fs::path(DIR_PROCESSED, "webpage_refs.rds")

  existing <- load_or_skip(out_path)
  if (!existing$skipped) {
    webpage_refs <- extract_all_webpage_refs()
    saveRDS(webpage_refs, out_path)
    cli::cli_alert_success("Saved to {out_path}")

    # Summary
    cli::cli_h2("Extraction Summary")
    cat("Total webpage references:", nrow(webpage_refs), "\n")
    cat("Unique URLs:", dplyr::n_distinct(webpage_refs$cited_url), "\n")
    cat("Articles with webpage refs:", dplyr::n_distinct(webpage_refs$pmcid), "\n")

    cat("\nBy publication type:\n")
    print(dplyr::count(webpage_refs, publication_type, sort = TRUE))

    cat("\nBy domain class:\n")
    print(dplyr::count(webpage_refs, domain_class, sort = TRUE))
  }
}
