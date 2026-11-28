# Acquisition runbook

This runbook covers how a publication enters the database, and what must be recorded about it so
that a future researcher can ask what was knowable on a given date.

Its cost grows with delay. **Every publication cycle that passes without retaining the publications
is real-time history that cannot be recovered later.** Where the publisher replaces a file in place,
as is normal for statistical annexes and bulletins, the earlier bytes are gone. No procedure adopted
afterwards can bring them back.

How to obtain each source is described in `DATA_SOURCES.md`. This document covers what to record and
how the pipeline uses it.

## Availability, and how good the evidence is

`available_at` is the moment a researcher could first have had the figure. It decides what
`series_as_of_date(d)` may return, which is the whole of the point-in-time interface. How it was
established is therefore part of the answer, and it is recorded beside it in
`availability_quality`:

| `availability_quality` | `available_at` is | Use it for |
|---|---|---|
| `official_release` | the publisher's own release timestamp | real-time and revision research |
| `retrieval_time` | when an operator actually fetched the file | real-time research, conservatively |
| `inferred_upper_bound` | when the file entered the immutable archive | **not** a real-time claim |

All three err in the same, safe direction. Retrieval and archive times are *later* than true
availability, so an as-of query sees less than a researcher really could have seen, never more. A
bound that errs this way cannot manufacture look-ahead.

`outputs/source_provenance_worklist.csv` names, per vintage, which fields are still missing and what
each one costs.

`raw.source_provenance.snapshot_policy` makes the use restriction machine-readable:

- A vintage whose acquisition is not fully documented is `legacy_current_snapshot_only`.
- A new hash is labelled `verified_current_snapshot` or `release_history` only once its acquisition
  record is complete.
- The policy is independent of engineering rebuilds. Running the same bytes through newer code does
  not create a statistical vintage.

`config/acquisition_contracts.csv` is the forward operating contract for each source. It states:

- the expected cadence and acquisition method;
- the official landing page;
- the retention rule and mandatory provenance;
- the rights status, with allowed and prohibited uses;
- the owner and the effective date.

Blank landing-page fields and an unverified licence status are open acquisition tasks, not defaults
to permission.

**`available_at` is never derived from the reference period.** Inferring availability from the
period a figure describes is precisely the look-ahead the column exists to prevent, and no code path
does it.

`source_files.publication_date` is read from the filename or the content. It states which period the
bulletin covers, not when anyone could read it, and it is only ever a fallback.

## The procedure

Run this on each publication cycle, per source.

### 1. Before downloading, record where you are

Open the publisher's own release page, not a bookmarked file URL. Note three things:

- the page URL;
- the release identifier or title as printed;
- the release date or timestamp the publisher states.

### 2. Download, and hash immediately

```sh
shasum -a 256 "<downloaded file>"
```

**If the hash matches a row already in `config/source_vintages.csv`,** the publisher has re-posted
identical bytes:

- That is not a new vintage.
- It *is* a new acquisition event, and evidence that the figures were unchanged as of that date.
- Record the event, but do not create a second vintage.

**If the hash is new,** this is a new vintage, even if the filename is identical. Publishers change
filenames freely; the hash is what identifies the file.

### 3. Record the acquisition before ingesting

Add a row to `config/source_vintages.csv`:

| Column | What to write |
|---|---|
| `source_id`, `sha256` | the join key; both required |
| `original_filename` | exactly as downloaded, accents and all |
| `official_release_date` | the date the publisher states. Leave blank if it states none |
| `official_url` | the release page, or the direct file URL if that is what the publisher offers |
| `release_identifier` | the publisher's own name for the issue |
| `retrieved_at` | ISO 8601 UTC, e.g. `YYYY-MM-DDTHH:MM:SSZ` |
| `retrieval_method` | how: `manual_download`, `scheduled_fetch`, `archive_ingest_upper_bound` |
| `availability_quality` | one of the three values above |
| `license`, `evidence` | terms, and a sentence a stranger could check |

You do not fill in `available_at`; it is derived. It is the official release date when one is
recorded, and the retrieval time otherwise. Recording both and letting the rule choose keeps the
quality flag honest.

### 4. Put the file in place and run the update

```sh
cp "<file>" input/current/<source_id>/
./update_database.sh --scope=none
```

The run archives the file immutably under `input_archive/<source_id>/<sha256>.<ext>` before parsing
it, so the bytes are preserved whatever the parser then does with them. A build that ends blocked
leaves the published database untouched and keeps its candidate for inspection.

### 5. Read the revision report

A source's second vintage is the first time revision detection has anything to compare. After the
run, read `outputs/update_report.md`, then:

```r
source("scripts/05_query_helpers.R")
con <- open_macro_database()
series_revision_history(con)   # every value that changed, with both vintages
```

Expect revisions. If a new vintage produces zero revision rows and zero new observations, check that
the parser actually read the new file. Do not conclude that the publisher changed nothing.

### 6. Check the as-of interface answers

```r
series_as_of(con, "<a date before the new release>", series_id = "<a revised series>")
series_as_of(con, "<a date after it>",               series_id = "<the same series>")
```

The first must return the old value and the second the new one. If both return the new value,
`available_at` is wrong or missing on the new vintage. Stop and fix it before citing anything.

## IMF SDMX

Seven IMF sources can be acquired from the IMF SDMX 2.1 API instead of the portal export:
`imf_cpi`, `imf_er`, `imf_eer`, `imf_ctot`, `imf_bop`, `imf_mfs_ir` and `imf_wpfxi`. Their
dataflow, version, dimension order, Paraguay key and observation-level attributes are recorded in
`config/imf_sdmx_contracts.csv`. The downloader refuses `imf_wpfxi` (`download_enabled = FALSE`,
product terms pending review) and has no override. The parser still accepts a WPFXI SDMX file that
an operator obtained and recorded by other means.

The IMF terms do not allow bulk download by automated means without permission. The tool therefore
sends one targeted request for Paraguay per dataflow, with a pause of at least two seconds between
requests. It runs only when an operator starts it; it is never scheduled and never run in CI.

**Download into staging.** From the project root:

```sh
Rscript acquire_imf_sdmx.R                               # every source with download_enabled TRUE
Rscript acquire_imf_sdmx.R --source imf_cpi,imf_eer      # selected sources
Rscript acquire_imf_sdmx.R --dest <folder> --pause 10    # default dest input/acquisition_candidates/imf_sdmx/, pause 5
```

For each source it writes the response bytes unmodified as `<registry file name>.sdmx.csv`, for
example `Consumer Price Index (CPI).sdmx.csv`, and a sidecar `<file>.acquisition.csv` holding one
row in the columns of `config/source_vintages.csv`. It refuses a destination inside
`input/current/` or `config/`, refuses to overwrite any file, and checks every requested source
before it sends the first request. A response that is empty or does not begin with the SDMX-CSV
header `DATAFLOW,` fails, and nothing is staged for that source. Base R does not expose the HTTP status
code or Content-Type of a successful transfer, so the sidecar evidence says so and records the
Accept header sent. An HTTP error status stops the download.

**Step 3, record.** Review the sidecar and copy its row into `config/source_vintages.csv`. It
fills `official_url` with the exact request URL, `retrieval_method` with `imf_sdmx_api`,
`availability_quality` with `retrieval_time`, and `license` with the response's `LICENSE` attribute
when it is the same on every record (otherwise `see IMF terms`). `official_release_date` and
`release_identifier` are left blank because the API states neither. `retrieved_at` is the UTC
retrieval **date** only, not the timestamp that step 3 asks for. `available_at` derived from it is
midnight UTC of that day, which can be earlier than the actual request. Treat as-of claims within
that day accordingly.

**Step 4, place.** Copy the `.sdmx.csv` file into `input/current/IMF_Data/` and run the update as in
step 4. The registry `file_pattern` of each of these sources accepts both the portal name and the
`.sdmx.csv` name, and the selection rule is `manifest`. If both files are present, the run uses the
one whose SHA-256 is recorded in `config/source_vintages.csv`. If neither hash or both hashes are
recorded, the source fails with `manifest_selection_unresolved`. To switch a source from the portal
export to SDMX, remove the portal file from `input/current/IMF_Data/`. Its archived vintage is kept.
Do not mix the two formats for one source until series-identity continuity between the portal
`SERIES_CODE` and the SDMX key has been verified (see `BACKLOG.md`).

## Rules that must not be relaxed

1. **Immutable before replaceable.** The archive copy is written before parsing, and archived files
   are never edited or deleted. `prune_backups.R` manages database backups only; it does not touch
   `input_archive/`. Raw source vintages are not substitutes for database backups.
2. **A changed file is a new vintage.** Never overwrite a vintage's row to "correct" it.
3. **Never backdate.** If the publisher's release date is unknown, the retrieval time is the answer,
   and `availability_quality` says the evidence is weaker. Guessing earlier is inventing look-ahead.
4. **Partial acquisition fails closed.** A truncated or empty download must not be ingested as a
   vintage. On every run, the archive integrity check re-hashes every retained vintage against its
   archived bytes.
5. **Reconstructed history is labelled.** A genuine historical release recovered later from an
   official archive may be imported. That is allowed only where its authenticity and release timing
   can be established, and it must stay distinguishable from a vintage captured at the time.

## Scheduling it

The procedure is manual because the acquisition decisions are judgments: is this the same issue,
does the publisher state a date? What can be scheduled is the reminder and the check:

- Set a reminder for each publisher's usual release day, for the annex and bulletin sources.
- After each run, read `outputs/source_provenance_worklist.csv`. A source that reappears there with
  `available_at` missing has a vintage that cannot support a point-in-time claim.
- `outputs/build_manifest.json` records the checksum of the database a result was computed from.
  Freeze it with the result.
