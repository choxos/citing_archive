# 04_check_urls.R
# Step 4: Check URL availability (live HTTP + title match + Wayback Machine).

source(here::here("R", "00_packages.R"))
source(here::here("R", "utils.R"))

#' Check if a URL is live. HEAD first, fallback to GET on certain status codes.
check_live_url <- function(url, timeout = HTTP_TIMEOUT, user_agent = USER_AGENT) {
  for (method in c("HEAD", "GET")) {
    result <- tryCatch({
      req <- httr2::request(url) |>
        httr2::req_method(method) |>
        httr2::req_timeout(timeout) |>
        httr2::req_user_agent(user_agent) |>
        httr2::req_error(is_error = function(resp) FALSE) |>
        httr2::req_options(followlocation = TRUE)

      resp <- httr2::req_perform(req)
      status <- httr2::resp_status(resp)
      final_url <- httr2::resp_url(resp)

      # If HEAD returned a fallback code, retry with GET
      if (method == "HEAD" && status %in% HEAD_FALLBACK_CODES) {
        return(NULL)  # signal to try GET
      }

      list(
        live_status      = "ok",
        live_reachable   = status < 400,
        live_http_status = status,
        live_final_url   = final_url,
        live_error       = NA_character_
      )
    }, error = function(e) {
      if (method == "HEAD") return(NULL)  # fall through to GET
      list(
        live_status      = "network_error",
        live_reachable   = FALSE,
        live_http_status = NA_integer_,
        live_final_url   = NA_character_,
        live_error       = conditionMessage(e)
      )
    })

    if (!is.null(result)) return(result)
  }
}

#' Try to extract the page <title> and compare with the expected title.
check_title_match <- function(url, expected_title, timeout = HTTP_TIMEOUT, user_agent = USER_AGENT) {
  if (is.na(expected_title) || !nzchar(expected_title)) {
    return(list(page_title = NA_character_, title_similarity = NA_real_, title_match = NA))
  }

  tryCatch({
    resp <- httr2::request(url) |>
      httr2::req_timeout(timeout) |>
      httr2::req_user_agent(user_agent) |>
      httr2::req_error(is_error = function(resp) FALSE) |>
      httr2::req_perform()

    if (httr2::resp_status(resp) >= 400) {
      return(list(page_title = NA_character_, title_similarity = NA_real_, title_match = NA))
    }

    # Read HTML and extract <title>
    body <- httr2::resp_body_string(resp)
    page <- rvest::read_html(body)
    actual_title <- rvest::html_element(page, "title") |> rvest::html_text(trim = TRUE)

    if (is.na(actual_title) || !nzchar(actual_title)) {
      return(list(page_title = NA_character_, title_similarity = NA_real_, title_match = NA))
    }

    # Jaccard similarity on word tokens
    expected_words <- tolower(expected_title) |> str_split("\\s+") |> unlist() |> unique()
    actual_words   <- tolower(actual_title)   |> str_split("\\s+") |> unlist() |> unique()
    intersection   <- length(intersect(expected_words, actual_words))
    union_size     <- length(union(expected_words, actual_words))
    similarity     <- if (union_size > 0) intersection / union_size else 0

    list(
      page_title       = actual_title,
      title_similarity = round(similarity, 3),
      title_match      = similarity > 0.5
    )
  }, error = function(e) {
    list(page_title = NA_character_, title_similarity = NA_real_, title_match = NA)
  })
}

#' Query the Wayback Machine availability API.
check_wayback <- function(url, timeout = HTTP_TIMEOUT, user_agent = USER_AGENT) {
  api_url <- paste0(
    "https://archive.org/wayback/available?url=",
    utils::URLencode(url, reserved = TRUE)
  )

  tryCatch({
    resp <- httr2::request(api_url) |>
      httr2::req_timeout(timeout) |>
      httr2::req_user_agent(user_agent) |>
      httr2::req_error(is_error = function(resp) FALSE) |>
      httr2::req_retry(max_tries = 3, backoff = ~ 2) |>
      httr2::req_perform()

    if (httr2::resp_status(resp) >= 400) {
      return(list(
        archive_available    = NA,
        archive_snapshot_url = NA_character_,
        archive_timestamp    = NA_character_,
        archive_http_status  = NA_integer_,
        archive_error        = paste("HTTP", httr2::resp_status(resp))
      ))
    }

    payload <- httr2::resp_body_json(resp)
    closest <- payload$archived_snapshots$closest

    if (is.null(closest)) {
      return(list(
        archive_available    = FALSE,
        archive_snapshot_url = NA_character_,
        archive_timestamp    = NA_character_,
        archive_http_status  = NA_integer_,
        archive_error        = NA_character_
      ))
    }

    list(
      archive_available    = isTRUE(closest$available),
      archive_snapshot_url = closest$url %||% NA_character_,
      archive_timestamp    = closest$timestamp %||% NA_character_,
      archive_http_status  = as.integer(closest$status %||% NA),
      archive_error        = NA_character_
    )
  }, error = function(e) {
    list(
      archive_available    = NA,
      archive_snapshot_url = NA_character_,
      archive_timestamp    = NA_character_,
      archive_http_status  = NA_integer_,
      archive_error        = conditionMessage(e)
    )
  })
}

#' Check a single URL: live status + title match (if live) + Wayback.
check_one_url <- function(url, expected_title = NA_character_) {
  # Live check
  live <- check_live_url(url)
  Sys.sleep(RATE_LIMIT_URL)

  # Title match (only if live and reachable)
  if (isTRUE(live$live_reachable) && live$live_http_status == 200L) {
    title_info <- check_title_match(url, expected_title)
    Sys.sleep(RATE_LIMIT_URL)
  } else {
    title_info <- list(page_title = NA_character_, title_similarity = NA_real_, title_match = NA)
  }

  # Wayback check
  wayback <- check_wayback(url)
  Sys.sleep(RATE_LIMIT_WAYBACK)

  c(list(cited_url = url), live, title_info, wayback)
}

#' Check all unique URLs with checkpointing.
check_all_urls <- function(webpage_refs,
                           checkpoint_dir = DIR_PROCESSED,
                           batch_size = 500,
                           n_workers = 1) {
  checkpoint_path <- fs::path(checkpoint_dir, "url_checks_checkpoint.rds")
  final_path      <- fs::path(checkpoint_dir, "url_checks.rds")

  # Build lookup of URL -> first expected title (for title matching)
  url_titles <- webpage_refs |>
    dplyr::distinct(cited_url, .keep_all = TRUE) |>
    dplyr::select(cited_url, ref_title)

  unique_urls <- url_titles$cited_url

  # Resume from checkpoint
  if (fs::file_exists(checkpoint_path)) {
    done <- readRDS(checkpoint_path)
    remaining <- setdiff(unique_urls, done$cited_url)
    cli::cli_alert_info("Resuming: {nrow(done)} done, {length(remaining)} remaining")
  } else {
    done <- tibble()
    remaining <- unique_urls
  }

  if (length(remaining) == 0) {
    cli::cli_alert_success("All URLs already checked!")
    return(done)
  }

  cli::cli_alert_info("Checking {length(remaining)} unique URLs...")

  # Process in batches
  batches <- split(remaining, ceiling(seq_along(remaining) / batch_size))

  for (batch_idx in seq_along(batches)) {
    batch <- batches[[batch_idx]]
    cli::cli_alert("Batch {batch_idx}/{length(batches)} ({length(batch)} URLs)")

    batch_results <- purrr::map_dfr(batch, function(url) {
      expected_title <- url_titles$ref_title[url_titles$cited_url == url][1]
      result <- tryCatch(
        as_tibble(check_one_url(url, expected_title)),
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
      result
    }, .progress = glue("Batch {batch_idx}"))

    done <- dplyr::bind_rows(done, batch_results)
    saveRDS(done, checkpoint_path)
    cli::cli_alert_success("Checkpoint saved ({nrow(done)} total)")
  }

  # Save final output
  saveRDS(done, final_path)
  cli::cli_alert_success("All URL checks complete. Saved to {final_path}")

  done
}

# ---- Run ---------------------------------------------------------------------

if (sys.nframe() == 0) {
  refs_path <- fs::path(DIR_PROCESSED, "webpage_refs.rds")
  if (!fs::file_exists(refs_path)) {
    cli::cli_abort("No webpage_refs.rds found. Run 03_extract_webpage_refs.R first.")
  }

  webpage_refs <- readRDS(refs_path)
  cli::cli_alert_info("{nrow(webpage_refs)} references, {dplyr::n_distinct(webpage_refs$cited_url)} unique URLs")

  url_checks <- check_all_urls(webpage_refs)

  # Summary
  cli::cli_h2("URL Check Summary")
  cat("Total URLs checked:", nrow(url_checks), "\n")
  cat("\nLive status:\n")
  print(dplyr::count(url_checks, live_reachable, sort = TRUE))
  cat("\nWayback availability:\n")
  print(dplyr::count(url_checks, archive_available, sort = TRUE))
}
