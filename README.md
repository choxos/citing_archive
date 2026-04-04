# citing_archive

An empirical study of web citation decay in biomedical literature. We analyzed **27,000 open-access articles** from PubMed Central (2000--2026) and checked whether the **17,776 unique URLs** cited in their references are still accessible.

## Key Findings

- **29.4%** of all cited URLs are dead
- **45.2%** of explicitly tagged webpage citations are dead
- Citations from 2002--2004 have **78--100% dead link rates**
- Among live URLs, **26.9%** show content drift (page changed since citation)
- **63.6%** of dead links have no Internet Archive backup --- permanently lost
- The WHO (www.who.int) is the single worst offender with **458 dead references**

## The Fix

Before submitting a paper, archive every non-DOI web reference using [archive.org/save](https://web.archive.org/save) or [Perma.cc](https://perma.cc). Include the archived URL in the reference. It takes 30 seconds.

## Repository Structure

```
R/
  00_packages.R              # Package dependencies and global config
  01_search_epmc.R           # Step 1: Search EuropePMC by year
  02_sample_and_download.R   # Step 2: Sample 1000/year, download XML
  03_extract_webpage_refs.R  # Step 3: Extract webpage references from XML
  04_check_urls.R            # Step 4: Check URL liveness + Wayback API
  05_report.R                # Step 5: Descriptive analysis and plots
  utils.R                    # Shared helper functions

data/
  processed/                 # CSV outputs (samples, refs, URL checks)
  reports/
    figures/                 # PNG and PDF plots
    summary_table.csv        # Year-by-year summary

tests/
  test_r_pipeline.R          # Unit tests
  test_e2e_100.R             # End-to-end integration test
```

## How to Run

Requires R 4.5+ and the packages listed in `R/00_packages.R`.

```r
# Run each step sequentially:
source("R/01_search_epmc.R")     # ~20 min (searches EuropePMC)
source("R/02_sample_and_download.R")  # ~8 hours (downloads 27k XMLs)
source("R/03_extract_webpage_refs.R") # ~3 min (parses XML)
source("R/04_check_urls.R")      # ~30 hours (checks 17k URLs)
source("R/05_report.R")         # ~10 sec (generates figures + tables)
```

Each step is **resumable** --- it saves intermediate results and skips already-completed work on re-run.

## Output Data (CSV)

| File | Description |
|------|-------------|
| `samples.csv` | 27,000 sampled article metadata |
| `webpage_refs.csv` | 18,843 extracted URL references |
| `url_checks.csv` | 17,776 URL liveness + Wayback results |
| `merged_refs_checks.csv` | Refs joined with check results |
| `summary_table.csv` | Year-by-year summary statistics |

## Figures

| Figure | Description |
|--------|-------------|
| `01_prevalence` | Webpage citation prevalence over time |
| `02_dead_links` | Dead link rate by publication year |
| `03_wayback_coverage` | Wayback Machine coverage by year |
| `04_combined_decay_vs_archive` | Dead links vs. archive coverage |
| `05_domains` | Dead links and archive coverage by domain |

## License

MIT
