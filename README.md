# citing_archive

`citing_archive` audits article reference lists for cited web URLs that are not DOI resolver links, checks whether the original URL still resolves, and looks up whether the Internet Archive Wayback Machine already has a snapshot.

This is aimed at workflows where an article cites a webpage, blog post, news item, guideline page, or similar web source and you want to add an archived URL alongside the original reference.

Assumption: the archival target here is the Internet Archive Wayback Machine at `archive.org` / `web.archive.org`, not `archive.com`.

## What It Does

- Accepts PubMed inputs by PMID or PubMed URL.
- Accepts local PubMed XML or JATS/NLM XML files.
- Extracts cited `http` / `https` / `www.` URLs from reference entries.
- Excludes DOI resolver URLs like `https://doi.org/...`.
- Checks whether the cited URL still resolves.
- Queries the Wayback availability API for an existing snapshot.
- Recommends one of:
  - `reuse_existing_snapshot`
  - `capture_new_snapshot`
  - `manual_review`
  - `needs_review`

## Install

```bash
python3 -m pip install -e .
```

## Usage

Audit one PubMed record by PMID:

```bash
python3 -m citing_archive --pmid 12345678
```

Audit several PubMed records from a text file:

```bash
python3 -m citing_archive --pmid-file pmids.txt --format csv --output report.csv
```

Audit local XML files:

```bash
python3 -m citing_archive --xml article.xml --xml second_article.xml
```

Skip network-heavy checks and only extract URLs:

```bash
python3 -m citing_archive --xml article.xml --skip-live-check --skip-wayback
```

Use an NCBI email and API key when fetching PubMed records:

```bash
python3 -m citing_archive \
  --pmid 12345678 \
  --email you@example.org \
  --ncbi-api-key "$NCBI_API_KEY"
```

## Output Fields

- `source`: `pubmed` for fetched records, otherwise the XML file path.
- `source_article_id`: source article identifier when available, typically PMID.
- `source_article_title`: source article title when available.
- `reference_index`: 1-based reference number inside the source article.
- `citation_text`: raw text collapsed from the reference entry.
- `cited_url`: extracted non-DOI web URL.
- `live_status`: `ok`, `http_404`, `network_error`, or `skipped`.
- `archive_lookup_status`: `ok`, `missing`, `error`, or `skipped`.
- `archive_snapshot_url`: Wayback snapshot URL when one already exists.
- `archive_recommendation`: recommended next step for the reference.

## Notes

- PubMed does not expose complete reference lists for every indexed article. If a PMID returns no extracted URLs, that may mean the record has no machine-readable references in PubMed.
- The tool currently looks up existing Wayback snapshots. It does not submit a new archive capture automatically.
