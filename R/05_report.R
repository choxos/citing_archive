# 05_report.R
# Step 5: Descriptive analysis and report generation.

source(here::here("R", "00_packages.R"))
source(here::here("R", "utils.R"))

# ---- Load data ---------------------------------------------------------------

load_study_data <- function() {
  refs_path   <- fs::path(DIR_PROCESSED, "webpage_refs.rds")
  checks_path <- fs::path(DIR_PROCESSED, "url_checks.rds")
  samples_path <- fs::path(DIR_PROCESSED, "samples.rds")

  for (p in c(refs_path, checks_path, samples_path)) {
    if (!fs::file_exists(p)) cli::cli_abort("Missing: {p}. Run earlier steps first.")
  }

  refs    <- readRDS(refs_path)
  checks  <- readRDS(checks_path)
  samples <- readRDS(samples_path)

  # Ensure pubYear is numeric everywhere
  refs$pubYear    <- as.integer(refs$pubYear)
  samples$pubYear <- as.integer(samples$pubYear)

  # Join refs with URL check results
  merged <- refs |>
    dplyr::left_join(checks, by = "cited_url")

  list(refs = refs, checks = checks, samples = samples, merged = merged)
}

# ---- Analysis functions ------------------------------------------------------

#' 1. Prevalence of webpage citations by year.
analyze_prevalence <- function(merged, samples) {
  # Articles with at least one webpage ref
  articles_with_refs <- merged |>
    dplyr::filter(is_webpage_type) |>
    dplyr::distinct(pmcid, pubYear)

  # Total sampled per year
  sampled_per_year <- samples |>
    dplyr::count(pubYear, name = "n_sampled")

  # Count per year
  prevalence <- articles_with_refs |>
    dplyr::count(pubYear, name = "n_with_webpage_refs") |>
    dplyr::right_join(sampled_per_year, by = "pubYear") |>
    dplyr::mutate(
      n_with_webpage_refs = tidyr::replace_na(n_with_webpage_refs, 0L),
      pct_with_refs = round(100 * n_with_webpage_refs / n_sampled, 1)
    ) |>
    dplyr::arrange(pubYear)

  # Count of webpage refs per year
  refs_per_year <- merged |>
    dplyr::filter(is_webpage_type) |>
    dplyr::count(pubYear, name = "n_webpage_refs")

  prevalence <- prevalence |>
    dplyr::left_join(refs_per_year, by = "pubYear") |>
    dplyr::mutate(n_webpage_refs = tidyr::replace_na(n_webpage_refs, 0L))

  prevalence
}

#' 2. Dead link rate by year.
analyze_dead_links <- function(merged) {
  merged |>
    dplyr::filter(is_webpage_type) |>
    dplyr::group_by(pubYear) |>
    dplyr::summarise(
      n_urls           = dplyr::n(),
      n_reachable      = sum(live_reachable == TRUE, na.rm = TRUE),
      n_dead           = sum(live_reachable == FALSE, na.rm = TRUE),
      n_unknown        = sum(is.na(live_reachable)),
      pct_dead         = round(100 * n_dead / n_urls, 1),
      pct_reachable    = round(100 * n_reachable / n_urls, 1),
      .groups = "drop"
    ) |>
    dplyr::arrange(pubYear)
}

#' 3. Title match rates among live URLs.
analyze_title_match <- function(merged) {
  live_urls <- merged |>
    dplyr::filter(is_webpage_type, live_reachable == TRUE, !is.na(title_match))

  overall <- tibble(
    n_checked      = nrow(live_urls),
    n_title_match  = sum(live_urls$title_match == TRUE, na.rm = TRUE),
    n_title_drift  = sum(live_urls$title_match == FALSE, na.rm = TRUE),
    pct_match      = round(100 * n_title_match / n_checked, 1)
  )

  by_year <- live_urls |>
    dplyr::group_by(pubYear) |>
    dplyr::summarise(
      n_checked     = dplyr::n(),
      n_title_match = sum(title_match == TRUE, na.rm = TRUE),
      pct_match     = round(100 * n_title_match / dplyr::n(), 1),
      .groups = "drop"
    )

  list(overall = overall, by_year = by_year)
}

#' 4. Wayback Machine coverage.
analyze_wayback <- function(merged) {
  webpage_refs <- merged |> dplyr::filter(is_webpage_type)

  by_year <- webpage_refs |>
    dplyr::group_by(pubYear) |>
    dplyr::summarise(
      n_urls       = dplyr::n(),
      n_archived   = sum(archive_available == TRUE, na.rm = TRUE),
      pct_archived = round(100 * n_archived / n_urls, 1),
      .groups = "drop"
    )

  by_domain <- webpage_refs |>
    dplyr::group_by(domain_class) |>
    dplyr::summarise(
      n_urls       = dplyr::n(),
      n_archived   = sum(archive_available == TRUE, na.rm = TRUE),
      pct_archived = round(100 * n_archived / n_urls, 1),
      .groups = "drop"
    ) |>
    dplyr::arrange(dplyr::desc(n_urls))

  list(by_year = by_year, by_domain = by_domain)
}

#' 5. Domain analysis.
analyze_domains <- function(merged) {
  merged |>
    dplyr::filter(is_webpage_type) |>
    dplyr::group_by(domain_class) |>
    dplyr::summarise(
      n_urls        = dplyr::n(),
      n_reachable   = sum(live_reachable == TRUE, na.rm = TRUE),
      n_dead        = sum(live_reachable == FALSE, na.rm = TRUE),
      pct_dead      = round(100 * n_dead / n_urls, 1),
      n_archived    = sum(archive_available == TRUE, na.rm = TRUE),
      pct_archived  = round(100 * n_archived / n_urls, 1),
      .groups = "drop"
    ) |>
    dplyr::arrange(dplyr::desc(n_urls))
}

#' 6. Gap analysis: dead links with no Wayback snapshot.
analyze_gaps <- function(merged) {
  dead_no_archive <- merged |>
    dplyr::filter(
      is_webpage_type,
      live_reachable == FALSE,
      (archive_available == FALSE | is.na(archive_available))
    )

  n_dead <- sum(merged$is_webpage_type & merged$live_reachable == FALSE, na.rm = TRUE)

  tibble(
    n_dead_total       = n_dead,
    n_dead_no_archive  = nrow(dead_no_archive),
    pct_irrecoverable  = round(100 * nrow(dead_no_archive) / max(n_dead, 1), 1)
  )
}

#' 7. Summary table: one row per year.
build_summary_table <- function(merged, samples) {
  prevalence  <- analyze_prevalence(merged, samples)
  dead_links  <- analyze_dead_links(merged)
  wayback     <- analyze_wayback(merged)$by_year

  summary_tbl <- prevalence |>
    dplyr::left_join(
      dead_links |> dplyr::select(pubYear, n_dead, pct_dead),
      by = "pubYear"
    ) |>
    dplyr::left_join(
      wayback |> dplyr::select(pubYear, n_archived, pct_archived),
      by = "pubYear"
    )

  summary_tbl
}

# ---- Plots -------------------------------------------------------------------

#' Plot: Prevalence of webpage citations over time.
plot_prevalence <- function(prevalence) {
  ggplot(prevalence, aes(x = pubYear, y = pct_with_refs)) +
    geom_line(linewidth = 0.8, color = "#2563eb") +
    geom_point(size = 2, color = "#2563eb") +
    labs(
      title = "Prevalence of Webpage Citations in PMC Open-Access Articles",
      x = "Publication Year",
      y = "% of Articles with Webpage Citations"
    ) +
    scale_x_continuous(breaks = seq(2000, 2025, 5)) +
    theme_minimal(base_size = 13)
}

#' Plot: Dead link rate by year.
plot_dead_links <- function(dead_links) {
  ggplot(dead_links, aes(x = pubYear, y = pct_dead)) +
    geom_line(linewidth = 0.8, color = "#dc2626") +
    geom_point(size = 2, color = "#dc2626") +
    labs(
      title = "Dead Link Rate Among Webpage Citations by Publication Year",
      x = "Publication Year",
      y = "% Dead Links"
    ) +
    scale_x_continuous(breaks = seq(2000, 2025, 5)) +
    theme_minimal(base_size = 13)
}

#' Plot: Wayback coverage by year.
plot_wayback_coverage <- function(wayback_by_year) {
  ggplot(wayback_by_year, aes(x = pubYear, y = pct_archived)) +
    geom_line(linewidth = 0.8, color = "#16a34a") +
    geom_point(size = 2, color = "#16a34a") +
    labs(
      title = "Wayback Machine Coverage of Cited Webpages",
      x = "Publication Year",
      y = "% with Wayback Snapshot"
    ) +
    scale_x_continuous(breaks = seq(2000, 2025, 5)) +
    theme_minimal(base_size = 13)
}

#' Plot: Combined dead link rate + Wayback coverage.
plot_combined <- function(dead_links, wayback_by_year) {
  combined <- dead_links |>
    dplyr::select(pubYear, pct_dead) |>
    dplyr::left_join(wayback_by_year |> dplyr::select(pubYear, pct_archived), by = "pubYear") |>
    tidyr::pivot_longer(cols = c(pct_dead, pct_archived), names_to = "metric", values_to = "pct") |>
    dplyr::mutate(metric = dplyr::recode(metric,
      pct_dead     = "Dead Links (%)",
      pct_archived = "Wayback Coverage (%)"
    ))

  ggplot(combined, aes(x = pubYear, y = pct, color = metric)) +
    geom_line(linewidth = 0.8) +
    geom_point(size = 2) +
    scale_color_manual(values = c("Dead Links (%)" = "#dc2626", "Wayback Coverage (%)" = "#16a34a")) +
    labs(
      title = "Web Citation Decay vs. Archive Coverage",
      x = "Publication Year",
      y = "Percentage",
      color = NULL
    ) +
    scale_x_continuous(breaks = seq(2000, 2025, 5)) +
    theme_minimal(base_size = 13) +
    theme(legend.position = "bottom")
}

#' Plot: Domain breakdown.
plot_domains <- function(domains) {
  domains_long <- domains |>
    dplyr::select(domain_class, pct_dead, pct_archived) |>
    tidyr::pivot_longer(cols = c(pct_dead, pct_archived), names_to = "metric", values_to = "pct") |>
    dplyr::mutate(metric = dplyr::recode(metric,
      pct_dead     = "Dead (%)",
      pct_archived = "Archived (%)"
    ))

  ggplot(domains_long, aes(x = reorder(domain_class, -pct), y = pct, fill = metric)) +
    geom_col(position = "dodge", width = 0.7) +
    scale_fill_manual(values = c("Dead (%)" = "#dc2626", "Archived (%)" = "#16a34a")) +
    labs(
      title = "Dead Links and Archive Coverage by Domain",
      x = "Domain Class",
      y = "Percentage",
      fill = NULL
    ) +
    theme_minimal(base_size = 13) +
    theme(legend.position = "bottom")
}

#' Save a ggplot to PNG and PDF.
save_plot <- function(plot, name, width = 10, height = 6) {
  png_path <- fs::path(DIR_FIGURES, paste0(name, ".png"))
  pdf_path <- fs::path(DIR_FIGURES, paste0(name, ".pdf"))
  ggsave(png_path, plot, width = width, height = height, dpi = 300)
  ggsave(pdf_path, plot, width = width, height = height)
  cli::cli_alert_success("Saved: {png_path}")
}

# ---- Run ---------------------------------------------------------------------

if (sys.nframe() == 0) {
  data <- load_study_data()
  merged  <- data$merged
  samples <- data$samples

  cli::cli_h1("Web Citation Decay — Descriptive Report")

  # 1. Prevalence
  cli::cli_h2("1. Prevalence of Webpage Citations")
  prevalence <- analyze_prevalence(merged, samples)
  print(prevalence, n = 30)

  p1 <- plot_prevalence(prevalence)
  save_plot(p1, "01_prevalence")

  # 2. Dead link rate
  cli::cli_h2("2. Dead Link Rate by Publication Year")
  dead_links <- analyze_dead_links(merged)
  print(dead_links, n = 30)

  p2 <- plot_dead_links(dead_links)
  save_plot(p2, "02_dead_links")

  # 3. Title match (content drift proxy)
  cli::cli_h2("3. Title Match Among Live URLs")
  title_analysis <- analyze_title_match(merged)
  cat("Overall:\n")
  print(title_analysis$overall)
  cat("\nBy year:\n")
  print(title_analysis$by_year, n = 30)

  # 4. Wayback Machine coverage
  cli::cli_h2("4. Wayback Machine Coverage")
  wayback <- analyze_wayback(merged)
  cat("By year:\n")
  print(wayback$by_year, n = 30)
  cat("\nBy domain:\n")
  print(wayback$by_domain)

  p3 <- plot_wayback_coverage(wayback$by_year)
  save_plot(p3, "03_wayback_coverage")

  p4 <- plot_combined(dead_links, wayback$by_year)
  save_plot(p4, "04_combined_decay_vs_archive")

  # 5. Domain analysis
  cli::cli_h2("5. Domain Analysis")
  domains <- analyze_domains(merged)
  print(domains)

  p5 <- plot_domains(domains)
  save_plot(p5, "05_domains")

  # 6. Gap analysis
  cli::cli_h2("6. Gap Analysis: Irrecoverable References")
  gaps <- analyze_gaps(merged)
  print(gaps)

  # 7. Summary table
  cli::cli_h2("7. Year-by-Year Summary")
  summary_tbl <- build_summary_table(merged, samples)
  print(summary_tbl, n = 30)

  # Save summary as CSV for the paper
  csv_path <- fs::path(DIR_REPORTS, "summary_table.csv")
  readr::write_csv(summary_tbl, csv_path)
  cli::cli_alert_success("Summary table saved to {csv_path}")

  # Session info
  cli::cli_h2("Session Info")
  sessionInfo()
}
