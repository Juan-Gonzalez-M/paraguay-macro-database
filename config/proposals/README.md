# Drafted reviews awaiting human signature

Files in this folder are **proposals**: unreviewed drafts that require human review before they
can enter a governed register. They are not signatures and never count as human verification.

In this public repository every proposal file is a **template**: it keeps the exact header of the
working file and carries two clearly synthetic rows (identifiers prefixed `example_`, placeholder
SHA-256 values). Replace them with your own drafts.

Since schema 41 the pipeline may read a series, canonical-series or membership proposal as
evidence for a separately labelled `rule_certified` decision. It does so only under the versioned
rules in `config/certification_rules.csv`, and it never copies an automated decision into a human
review register. Proposals with low or medium confidence, open questions, incomplete semantics,
positional identities, unreconciled sheets or unsigned methodology dependencies remain inert.

Preparing evidence and deciding on it are two different acts. Every decision carries a reviewer,
a date, a citation and a rationale, and no field is filled with a guess to make a gate pass. A
draft that already carries a reviewer's name is not a draft; a draft with no name cannot enter a
register that requires one. Hence:

| | drafted in | promoted to |
| --- | --- | --- |
| Series economic review | `config/proposals/series_review.csv` | `config/series_review.csv` |
| Worksheet review | `config/proposals/worksheet_review.csv` (written by `worksheet_review.R`) | expanded into the series-level proposals |
| Cross-source concepts | `config/proposals/canonical_series.csv` | `config/canonical_series.csv` |
| Concept membership | `config/proposals/canonical_series_members.csv` | `config/canonical_series_members.csv` |
| Methodology regimes | `config/proposals/methodology_regimes.csv` | `config/methodology_regimes.csv` |

A proposal has every column of its target register **except** `reviewed_by` and `reviewed_at` —
those are the signature, and `sign_off_reviews.R` is the only thing that writes them — plus six
annotations that stay behind when the row is promoted:

| Column | What it holds |
| --- | --- |
| `proposal_evidence` | the sentence the value rests on: a published title, a footnote, an arithmetic check. Named so it cannot collide with the `evidence` column that some registers carry as a field of the decision itself |
| `source_cell` | where to look: `source_id/sheet!cell`, or the workbook SHA-256 |
| `proposed_by` | who or what drafted it |
| `proposed_at` | when (date, `YYYY-MM-DD`) |
| `confidence` | `high`, `medium` or `low` |
| `open_questions` | what the evidence did **not** settle |

## Signing

```sh
# Read everything first. Writes nothing.
Rscript sign_off_reviews.R

# Sign what you have read.
Rscript sign_off_reviews.R --register=series_review \
    --series=<series_id> \
    --reviewer="Your Name"

# Or all of one register, once you have read all of it.
Rscript sign_off_reviews.R --register=series_review --all --reviewer="Your Name"
```

A proposal with `confidence = low`, or with anything in `open_questions`, is **skipped and
reported** rather than signed. An open question is a reason not to sign; `--force` overrides it
deliberately and nothing overrides it by accident.

Signing writes the row, records the reviewer and the date, and re-validates the whole register
before the file is written — `series_review_problems()` for the review register, key and
completeness checks for the rest. If the result would not be valid, nothing is written.

Then rebuild:

```sh
Rscript -e 'source("run_update.R")'
```

`marts.v_research_series` remains the human-reviewed compatibility surface and becomes non-empty
only for series that have been signed. The schema-41 `research` API additionally exposes
deterministic results with `assurance_level = 'rule_certified'` on every row.

## What signing means

That you have read the source, not that the proposal looked reasonable. Each series should be
compared against the workbook at the beginning, the end, the extrema, the apparent breaks, the
missing episodes and a reproducible random sample, and formula-derived and hidden-row cells should
be reviewed explicitly. A proposal can gather that evidence and put it in front of you; it cannot
do the reading.

High-impact judgements — splices, deflators, seasonal variants, unit corrections, sign conventions
and total/component classifications — need a second reviewer. The register records one name;
record the second in the proposal file before signing.
