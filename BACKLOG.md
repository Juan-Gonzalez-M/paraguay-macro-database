# Backlog

Open work that is known and deliberately not done yet. Each item states why it is not a quick fix.

## IMF SDMX

- **The other seventeen IMF sources.** SDMX contracts exist only for `imf_cpi`,
  `imf_er`, `imf_eer`, `imf_ctot`, `imf_bop`, `imf_mfs_ir` and `imf_wpfxi`, and downloads are
  enabled for the first six (the `imf_wpfxi` download is off while its terms are pending). The remaining registry
  sources still need a portal export: `imf_qnea`, `imf_cpi_wca`, `imf_fsibsis`, `imf_fsic`,
  `imf_fsi_metadata`, `imf_iip`, `imf_il`, `imf_irfcl`, `imf_itg`, `imf_mfs_cbs`, `imf_mfs_dc`,
  `imf_mfs_ma`, `imf_mfs_odc`, `imf_pcps`, `imf_pi_wca`, `imf_qgdp_wca` and `imf_rsui`. Each needs
  its DSD read and a contract row (dimension order, key, observation-level attributes), and its
  `file_pattern` extended. `imf_fsi_metadata` is textual and has no `OBS_VALUE` series.
  The world and aggregate products (`imf_pcps`, `imf_pi_wca`, `imf_qgdp_wca`, `imf_cpi_wca`) may
  not be keyed on a country code at all. Check their DSDs before assuming a `PRY` key.
- **Human-readable labels from the DSD codelists.** SDMX-CSV carries codes only. In the 2026-11-27
  CPI and EER responses `SERIES_NAME` was blank on every record, so series labels fall back to the
  dot-joined key. Labels should come from the codelists of the recorded DSD version, stored as
  governed reference data, not fetched at parse time.
- **Series-identity continuity between portal and SDMX vintages.** The SDMX parser builds
  `SERIES_CODE` as the dimension codes in DSD order joined by `.`, so a series gets the same
  `series_id` as in the portal export only if the portal `SERIES_CODE` is built the same way. This
  has been shown only for synthetic data. Before one source mixes portal and SDMX vintages, compare
  the keys of a real portal export and an SDMX response for the same dataflow version. A source that
  switches format between builds also writes `series_dimension` rows under two bases
  (`published_imf_export`, `published_imf_sdmx`) for the same series, and the primary key on
  (series_id, dimension) makes that build fail. Decide which basis wins before switching.
- **CPI coverage difference.** The CPI SDMX response for Paraguay has 151 distinct keys (150 keyed
  series, one blank-key record) and 21,995 observations. The pinned portal export in
  `config/imf_wide_contracts.csv` has 782 records. The difference is unexplained. Candidates are
  metadata records counted as records in the portal layout, series the portal adds or drops, and a
  different dataflow version. Explain it before treating the two as substitutes.

## Direct-URL sources

- **MEF and INE file names are fixed to 2026.** The `file_pattern` of `mef_central_government`
  (`... 2003-2026 serie mensual.xlsx`) and `ine_ephc` (`Anexo_EPHC_2017-2026.xlsx`) names the 2026
  edition. A 2027 edition will not be found. Widening the pattern alone is not enough: the guard in
  `scripts/03_curate_documented.R` (around line 1834) requires "2017…2026" in the EPHC title.
  Accepting a new edition is a parser repair, with its own accepted region and tests.

## Vintage history

- **As-of history depends on ingestion order.** A tombstone is written by the vintage that omits a
  period, and only for periods the database already held when that vintage was ingested. If a later
  vintage `v2` that omits January is ingested before an earlier vintage `v1` that published it,
  `v2` never records the tombstone for January. When both vintages are published,
  `research.observations_as_of()` can then return January from `v1` at a cutoff where `v2` was
  already available. The current views and the catalogue of a bundle that selects only `v2` are not
  affected. Full per-vintage statements (commit 28fad59) do not close this: the fix is to resolve
  the statement in force at the cutoff, or to rebuild the tombstones with vintages ordered by
  publication, and either one changes what the as-of interface returns for existing history.
  Audit reference: RZ-8.
