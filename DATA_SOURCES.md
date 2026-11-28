# Data sources

This repository ships **code only**. It contains no source workbooks, CSV exports or built database.
To build the database you obtain each publication yourself from its publisher and place it under
`input/current/`. This file lists the 50 sources declared in `config/source_registry.csv`: who
publishes each one, where to find it, which file the pipeline expects, what it parses, and the terms
that apply.

> **Verify the publisher's terms before redistributing.** The notes on terms below summarize what
> could be established about each publisher's terms. They are not legal advice. Some publishers'
> terms could not be verified at all. Nothing in this repository grants any right to redistribute
> source data or anything derived from it.

This project is not an official product of the Banco Central del Paraguay (BCP), and no publisher
listed here endorses it.

## How sources are acquired

| Mode | Sources | What you do |
|---|---|---|
| **BYOF** (bring your own file) | 24 BCP sources | The BCP website does not serve automated clients. Download each workbook by hand from the page given, then copy it into its folder. |
| **Direct URL** | `mef_central_government`, `ine_ephc` | The publisher serves a stable file URL. Download it, by hand or with a script, and save it under the expected name. |
| **IMF portal export** | 24 IMF sources | Export Paraguay's data for each dataflow from the IMF data portal as CSV, under the file name shown. |

All three modes are file-based. For seven IMF sources, an SDMX-CSV file can replace the portal
export, and for six of them an operator-run download (`acquire_imf_sdmx.R`) can stage it; the
WPFXI download is off. See "SDMX alternative for seven
sources" below.

**Folders and file names.** Workbook and CSV names are matched by `file_pattern` in
`config/source_registry.csv`, and there are two cases:

- **Own folder.** A source with its own folder (`input/current/<source_id>/`) accepts any `.xlsx` /
  `.xlsm` (or `.csv`) file in that folder. The names shown for these sources are the publisher's
  usual naming and are for orientation only. Keep exactly one file per folder. If a folder holds two
  candidates, the run stops unless `config/source_vintages.csv` records the SHA-256 of the intended
  one.
- **Exact name.** Sources placed directly in `input/current/` or in `input/current/IMF_Data/` must
  match the exact name pattern.

Placeholders in names: `<YYYY>` is a year, `<YY>` a two-digit year, `<Mon>` a three-letter Spanish
month abbreviation, `<Mes>` a Spanish month name, `<DD_MM_YYYY>` a date.

**Provenance.** Record each file's acquisition in `config/source_vintages.csv`: official URL,
retrieval time, and the publisher's release date where known. `docs/ACQUISITION_RUNBOOK.md`
explains why this matters for any point-in-time claim.

## Terms of use by publisher

| Publisher | Terms established | Attribution to use |
|---|---|---|
| Banco Central del Paraguay (BCP), including the Superintendencia de Bancos and the Superintendencia de Seguros | **Not verified.** The site refuses automated access. Paraguay's access-to-public-information law (Ley 5282/2014) and its regulation (Decreto 4064/2015) cover the BCP. Reuse with attribution is probably permitted, but this has not been confirmed. | "Fuente: Banco Central del Paraguay (BCP)", with the publication title and the date retrieved. |
| Ministerio de Economía y Finanzas (MEF) | **Unclear.** The site footer reads "Todos los derechos reservados". No specific open-data licence was found for this file. Ley 5282/2014 also covers ministries. | "Fuente: Ministerio de Economía y Finanzas (MEF), Situación Financiera", with the date retrieved. |
| Instituto Nacional de Estadística (INE) | Licencia de Uso de la Información Pública (Decreto 4064/2015, Annex II), at <https://www.ine.gov.py/microdatos/license.php>. Reuse is permitted if you cite the source and its update date and do not suggest official endorsement. | "Fuente: Instituto Nacional de Estadística (INE), Encuesta Permanente de Hogares Continua", with the update date. |
| International Monetary Fund (IMF) | IMF Copyright and Usage, "Special Terms for Statistical Data", at <https://www.imf.org/en/About/copyright-and-terms>. Redistribution is permitted with attribution and a statement of any transformation. Commercial use needs permission. Automated bulk download needs permission. Third-party material needs its rights holder's permission. The general terms of the data portal were not separately verified. `imf_rsui` and `imf_wpfxi` are research products whose own terms are pending review. | "Source: International Monetary Fund, <dataset name>", with the retrieval date and a note of any transformation. |

## Banco Central del Paraguay (BYOF)

Every entry in this section is acquired manually (BYOF) and falls under the BCP terms above.

### `bank_reference`: Referencias Bancos y Financieras

- **Publisher:** BCP.
- **Page:** <https://www.bcp.gov.py/web/institucional/boletines-formato-macros>
- **Folder and file:** `input/current/bank_reference/`, e.g. `Referencias_bancos_financieras.xlsx`.
- **Parsed:** the Excel named tables on worksheets `Bancos` and `Financieras` (institution, currency,
  statement-item, ratio, portfolio and activity references). Tables are guarded by
  `config/reference_schema.csv`.
- **Note:** optional. It supplies the semantic dimensions joined onto the bank and finance-company
  panels; without it those panels load with their raw codes only.

### `banks`: Boletín Bancos

- **Publisher:** BCP (Superintendencia de Bancos).
- **Page:** <https://www.bcp.gov.py/web/institucional/boletines-formato-macros>
- **Folder and file:** `input/current/banks/`, e.g. `1.1 Tablas Boletín Bancos <Mon><YY>.xlsx`.
- **Parsed:** `Canales & Person`, `Carteras`, `Categoría Creditos`, `Credito Actividad`,
  `Credito Sector`, `EEFF`, `Inhab`, `Ratios`, `TC`. These are direct panels by institution,
  guarded by `config/direct_schema.csv`.

### `financial`: Boletín Financieras

- **Publisher:** BCP (Superintendencia de Bancos).
- **Page:** <https://www.bcp.gov.py/web/institucional/boletines-formato-macros>
- **Folder and file:** `input/current/financial/`, e.g. `2.1 Tablas Boletín Financieras <Mon><YY>.xlsx`.
- **Parsed:** `Canales&Person`, `Carteras`, `Categoria Creditos`, `Credito Actividad`,
  `Credito Sector`, `EEFF`, `Ratios`, `TC`. These are direct panels by institution.

### `exchange_houses`: Boletín Casas de Cambio

- **Publisher:** BCP (Superintendencia de Bancos).
- **Page:** <https://www.bcp.gov.py/web/institucional/boletines-formato-macros>
- **Folder and file:** `input/current/exchange_houses/`, e.g. `3. Boletín Casa de Cambio <Mon><YY>.xlsm`.
- **Parsed:** semantic tables, including the required sheets `Tablas ref.`, `1. EEFF`, `2. Ratios`
  and `3. Dep y Person`.

### `economic_annex`: Anexo Estadístico del Informe Económico

- **Publisher:** BCP.
- **Page:** <https://www.bcp.gov.py/web/institucional/anexo-estadistico->
- **Folder and file:** `input/current/economic_annex/`, e.g.
  `Anexo_Estadístico_del_Informe_Económico_<DD_MM_YYYY>.xlsx`.
- **Parsed:** every data worksheet (`CUADRO …` / `Cuadro …`). The index sheet is skipped. The
  required sheets are `CUADRO 1`, `CUADRO 6`, `CUADRO 9`, `CUADRO 14`, `CUADRO 21`, `CUADRO 24`,
  `CUADRO 31`, `CUADRO 37`, `Cuadro 43`, `Cuadro 46a`, `CUADRO 56a`, `CUADRO 60a` and `CUADRO 61`.

### `payments`: Boletín Estadístico de Sistemas de Pago

- **Publisher:** BCP.
- **Page:** <https://www.bcp.gov.py/web/institucional/anexo-estadistico-de-pagos>
- **Folder and file:** `input/current/payments/`, e.g.
  `Boletín Estadístico de Sistemas de Pago_<Mes>_<YYYY>.xlsx`.
- **Parsed:** every data worksheet except the index. The required sheets are `SIPAP_01`,
  `SIPAP_04`, `SIPAP_05`, `MIHA 02`, `AFD 02`, `CCC 02`, `OMP 01`, `CCE`, `CCCoop` and
  `BIC E. Bancarias`. The BIC sheet is loaded as a participant dimension.

### `eve`: Encuesta de Expectativas de Variables Económicas

- **Publisher:** BCP.
- **Page:** <https://www.bcp.gov.py/web/institucional/encuesta-de-expectativas-de-variables-economicas-eve->
- **Folder and file:** `input/current/eve/`, e.g. `EVE_Anexo Estadístico_<mes>_<YYYY>.xlsx`.
- **Parsed:** `Exp. Variables Económicas (EVE)`, guarded by `config/specs/eve.yml`.

### `icc`: Índice de Confianza del Consumidor

- **Publisher:** BCP.
- **Page:** <https://www.bcp.gov.py/web/institucional/indice-de-confianza-del-consumidor-icc->
- **Folder and file:** `input/current/icc/`, e.g. `Estadistica ICC.xlsx`.
- **Parsed:** `Índices`, guarded by `config/specs/icc.yml`.

### `credit_survey`: Situación General del Crédito

- **Publisher:** BCP.
- **Page:** <https://www.bcp.gov.py/web/institucional/situacion-general-del-credito-sgc->
- **Folder and file:** `input/current/credit_survey/`, e.g.
  `Estadística Situación General del Crédito.xlsx`.
- **Parsed:** `%` and `Índices`.

### `fx_operations`: Histórico Operaciones Cambiarias

- **Publisher:** BCP.
- **Page:** <https://www.bcp.gov.py/web/institucional/operaciones-cambiarias-del-bcp1>
- **Folder and file:** `input/current/fx_operations/`, e.g.
  `Histórico - Operaciones Cambiarias.xlsx`.
- **Parsed:** `Datos`, guarded by `config/specs/fx_operations.yml`.

### `liquidity_facility`: Administración de Liquidez de Corto Plazo

- **Publisher:** BCP.
- **Page:** <https://www.bcp.gov.py/web/institucional/administracion-de-liquidez-de-corto-plazo>
- **Folder and file:** `input/current/liquidity_facility/`, e.g.
  `administracion-de-liquidez-web.xlsx`.
- **Parsed:** `ADM- LIQ- DEPOSITO`, as event rows.

### `direct_investment`: Inversión Directa

- **Publisher:** BCP.
- **Page:** <https://www.bcp.gov.py/web/institucional/-inversion-directa-id->
- **Folder and file:** `input/current/direct_investment/`, e.g.
  `Anexo estadístico de Inversión Directa (ID) 1995 - <YYYY>.xlsx`.
- **Parsed:** every data worksheet except the index. The required sheets are `Cuadro 1`,
  `Cuadro 2`, `Cuadro 4` and `Cuadro 7`. `Cuadro 5` and `Cuadro 7` are country panels.

### `insurance_annex`: Anexo Estadístico de Seguros

- **Publisher:** BCP (Superintendencia de Seguros).
- **Page:** <https://www.bcp.gov.py/web/institucional/anexo-estadistico>
- **Folder and file:** `input/current/insurance_annex/`, e.g. `Anexo_estadístico_<YYYY>.xlsx`.
- **Parsed:** the numbered data worksheets. The required sheets are `1.1`, `1.28`, `1.38`, `2.1`
  and `2.3`. The cover and index sheets are skipped. Periods are insurance fiscal years.

### `bcp_fx_daily`: Compra y Venta de Divisas del BCP

- **Publisher:** BCP.
- **Page:** <https://www.bcp.gov.py/web/institucional/compra-y-venta-de-divisas-del-bcp>
- **Folder and file:** `input/current/bcp_fx_daily/`, e.g.
  `Compra_Venta de Divisas del BCP_<YYYY>.xlsx`.
- **Parsed:** one `OpDivisas<YYYY>(DatosDiarios)` worksheet per year.

### `exchange_rates`: Cotizaciones de Monedas

- **Publisher:** BCP.
- **Page:** <https://www.bcp.gov.py/web/institucional/cotizacion-minorista-del-tipo-de-cambio-nominal>
- **Folder and file:** `input/current/exchange_rates/`, e.g. `Cotizaciones - <Mes> <YYYY>.xlsx`.
- **Parsed:** `Cotizaciones Diarias`, `USD Fin Mes`, `USD Prom`, `EURO Fin Mes`, `REAL Fin Mes`
  and `PESO Fin Mes`.

### `corporate_bond_curves`: Curvas de Bonos Corporativos

- **Publisher:** BCP.
- **Page:** <https://www.bcp.gov.py/web/institucional/curva-bonos-corporativos->
- **Folder and file:** `input/current/corporate_bond_curves/`, e.g. `Curvas Bonoc Corporativos.csv`.
- **Parsed:** the whole delimited file, guarded by an exact header signature in
  `config/long_csv_contracts.csv`. Every row is either accepted or rejected with a declared reason.

### `banking_indicators`: Indicadores de Bancarización

- **Publisher:** BCP.
- **Page:** <https://www.bcp.gov.py/web/institucional/indicadores-relevantes-para-inclusion-financiera->
- **Folder and file:** `input/current/banking_indicators/`, e.g. `IDB_<MON><YY>.xlsx`.
- **Parsed:** worksheets `1` to `7`. The cover and index sheets are skipped.

### `financial_indicators`: Indicadores Financieros

- **Publisher:** BCP.
- **Page:** <https://www.bcp.gov.py/web/institucional/anexo-estadistico-indicadores-financieros>
- **Folder and file:** `input/current/financial_indicators/`, e.g.
  `Ind. Financieros web-<Mes> <YYYY>.xlsx`.
- **Parsed:** `1.1`, `1.2`, `2.1`, `2.2`, `3.1`, `3.2`, `4`, `5`, `6`, `7` and `8`.

### `interbank_market`: Mercado Interbancario

- **Publisher:** BCP.
- **Page:** <https://www.bcp.gov.py/web/institucional/mercado-interbancario>
- **Folder and file:** `input/current/interbank_market/`, e.g. `mercado-interbancario.xlsx`.
- **Parsed:** `Datos`, `Datos (+ de 1 día)` and `Mdo Secundario`.

### `securities_trades`: Negociaciones Bursátiles

- **Publisher:** BCP.
- **Page:** <https://www.bcp.gov.py/web/institucional/portal-de-datos-del-mercado-de-valores-y-productos>
- **Folder and file:** `input/current/securities_trades/`, e.g. `Negociaciones_Bursatiles.csv`.
- **Parsed:** the whole delimited file at transaction grain, guarded by
  `config/long_csv_contracts.csv`. Every row is either accepted or rejected with a declared reason.

### `lrm_auctions`: Subastas de Letras de Regulación Monetaria

- **Publisher:** BCP.
- **Page:** <https://www.bcp.gov.py/web/institucional/historico>
- **Folder and file:** `input/current/lrm_auctions/`, e.g. `Subasta de LRM_WEB.xlsx`.
- **Parsed:** one `Subastas <YYYY>` worksheet per year, read under a two-level-header contract.

### `compensatory_fx_sales`: Ventas Compensatorias y Complementarias

- **Publisher:** BCP.
- **Page:** <https://www.bcp.gov.py/web/institucional/operaciones-compensatorias-y-complementarias->
- **Folder and file:** `input/current/compensatory_fx_sales/`, e.g.
  `Ventas Compensatorias_Ventas Complementarias_<YYYY>.xlsx`.
- **Parsed:** `Ventas(DatosMensuales)`.

### `cda_curve`: Curva de Certificados de Depósitos de Ahorro

- **Publisher:** BCP.
- **Page:** <https://www.bcp.gov.py/web/institucional/curva-de-dep%C3%B3sitos-cda> (the curve by
  type of institution).
- **File:** exactly `input/current/Curva_CDA.xlsx`.
- **Parsed:** the monthly worksheets `CDA_ML_<MMYYYY>`, `OPERACIONES_VOLUMEN_ML_<MMYYYY>`,
  `CDA_ME_<MMYYYY>` and `OPERACIONES_VOLUMEN_ME_<MMYYYY>`. Each sheet has one published `Datos al …`
  date, maturities down the rows, and institution/measure columns across.

### `tcn_referential_daily`: Tipo de Cambio Nominal Referencial Diario

- **Publisher:** BCP.
- **Page:** <https://www.bcp.gov.py/webapps/web/cotizacion/referencial-fluctuante/anual>
- **File:** exactly `input/current/TCN_Referencial_Diario.xlsx`.
- **How to obtain:** the BCP publishes one referential exchange-rate file per year, and this workbook
  is not itself a BCP publication. Compile the annual files into one workbook with a `<YYYY>_Compra`
  and a `<YYYY>_Venta` worksheet per year. Keep each year's layout as published: months across the
  columns, day numbers down the rows.
- **Parsed:** the `<YYYY>_Compra` and `<YYYY>_Venta` annual grids. `ND` cells are kept as raw
  evidence only.

## Ministerio de Economía y Finanzas (direct URL)

### `mef_central_government`: Estado de Operaciones del Gobierno, Administración Central

- **Publisher:** Ministerio de Economía y Finanzas (MEF).
- **Page:** <https://www.mef.gov.py/es/situfin>
- **Direct URL:** `https://www.mef.gov.py/sites/default/files/<YYYY-MM>/MEFP%202001%20ADMINISTRACI%C3%93N%20CENTRAL%202003-<YYYY>%20serie%20mensual.xlsx`.
  The `<YYYY-MM>` upload folder changes with each monthly update, so take the current link from the
  landing page.
- **File:** `input/current/MEFP 2001 ADMINISTRACIÓN CENTRAL 2003-<YYYY> serie mensual.xlsx`.
  The registry pattern currently pins the end year to 2026. Update `file_pattern` when the publisher
  extends the range.
- **Parsed:** `Serie` (GFSM 2001 central-government operations, monthly).
- **Terms:** see MEF above.

## Instituto Nacional de Estadística (direct URL)

### `ine_ephc`: Anexo Encuesta Permanente de Hogares Continua

- **Publisher:** Instituto Nacional de Estadística (INE).
- **Page:** <https://www.ine.gov.py/publicacion/>
- **Direct URL:** `https://www.ine.gov.py/Publicaciones/Biblioteca/documento/328/Anexo_EPHC_2017-2026.xlsx`.
- **File:** `input/current/Anexo_EPHC_2017-<YYYY>.xlsx`. The registry pattern currently pins the
  end year to 2026.
- **Parsed:** `Tasas`, `CARACTERÍSTICAS_OCU`, `SECTORECONÓMICO`, `CATEGORÍAOCUPACIONAL`,
  `TAMAÑODEEMPRESA`, `HORASHABITUALES`, `TIEMPOEXPERIENCIA`, `PROMEDIODEAÑODEESTUDIO`,
  `INGRESOS_CATE`, `INGRESOSPORHORAS`, `INGRESOS_SECTOR`, `INGRESOS_OCUP`, `Población Total`,
  `FORMALIDAD` and `PROMEDIO DE HORAS`.
- **Terms:** see INE above.

## International Monetary Fund (portal export)

Every IMF source shares these fields:

- **Publisher:** International Monetary Fund.
- **Page:** <https://data.imf.org/>
- **Mode:** a manual CSV export of Paraguay's data in the portal's wide layout (one row per
  series, periods across).
- **Folder:** `input/current/IMF_Data/`, under the exact file name shown.
- **Parsed:** the whole wide CSV. Every record is preserved losslessly. The dataflow, the version
  and the record, series and observation counts are checked against
  `config/imf_wide_contracts.csv`; a newer export with different counts stops the build until
  that contract row is updated deliberately.
- **Terms:** see IMF above.

IMF sources enter the catalogue and exploratory layers only. None is admitted to the research layer.

| source_id | Dataflow | Expected file name | Status |
|---|---|---|---|
| `imf_cpi` | IMF.STA:CPI | `Consumer Price Index (CPI).csv` | provisional |
| `imf_er` | IMF.STA:ER | `Exchange Rates (ER).csv` | provisional |
| `imf_eer` | IMF.STA:EER | `Effective Exchange Rate (EER).csv` | provisional |
| `imf_qnea` | IMF.STA:QNEA | `National Economic Accounts (NEA), Quarterly Data.csv` | provisional |
| `imf_ctot` | IMF.RES:CTOT | `Commodity Terms of Trade (CTOT).csv` | provisional |
| `imf_bop` | IMF.STA:BOP | `Balance of Payments (BOP).csv` | provisional |
| `imf_cpi_wca` | IMF.STA:CPI_WCA | `Consumer Price Index (CPI), World and Country Aggregates (CPI_WCA).csv` | provisional |
| `imf_fsibsis` | IMF.STA:FSIBSIS | `Financial Soundness Indicators (FSI), Balance Sheet, Income Statement and Memorandum Series.csv` | provisional |
| `imf_fsic` | IMF.STA:FSIC | `Financial Soundness Indicators (FSI), Core and Additional Indicators.csv` | provisional |
| `imf_fsi_metadata` | IMF.STA:FSI_COUNTRY_METADATA_TABLE_2 | `Financial Soundness Indicators (FSI), Country Metadata Table 2.csv` | textual metadata, never numeric |
| `imf_iip` | IMF.STA:IIP | `International Investment Position (IIP).csv` | provisional |
| `imf_il` | IMF.STA:IL | `International Liquidity (IL).csv` | provisional |
| `imf_irfcl` | IMF.STA:IRFCL | `International Reserves and Foreign Currency Liquidity (IRFCL).csv` | provisional |
| `imf_itg` | IMF.STA:ITG | `International Trade in Goods (ITG).csv` | provisional |
| `imf_mfs_cbs` | IMF.STA:MFS_CBS | `Monetary and Financial Statistics (MFS), Central Bank Data.csv` | provisional |
| `imf_mfs_dc` | IMF.STA:MFS_DC | `Monetary and Financial Statistics (MFS), Depository Corporations.csv` | provisional |
| `imf_mfs_ir` | IMF.STA:MFS_IR | `Monetary and Financial Statistics (MFS), Interest Rate.csv` | provisional |
| `imf_mfs_ma` | IMF.STA:MFS_MA | `Monetary and Financial Statistics (MFS), Monetary Aggregates.csv` | provisional |
| `imf_mfs_odc` | IMF.STA:MFS_ODC | `Monetary and Financial Statistics (MFS), Other Depository Corporations.csv` | provisional |
| `imf_pcps` | IMF.RES:PCPS | `Primary Commodity Price System (PCPS).csv` | global factor |
| `imf_pi_wca` | IMF.STA:PI_WCA | `Production Indexes, World and Country Group Aggregates.csv` | staff aggregate |
| `imf_qgdp_wca` | IMF.STA:QGDP_WCA | `Quarterly Gross Domestic Product (GDP), World and Country Aggregates.csv` | staff aggregate |
| `imf_rsui` | IMF.WHD:RSUI | `Reported Social Unrest Index (RSUI).csv` | experimental research index; product terms pending review |
| `imf_wpfxi` | IMF.STA:WPFXI | `Working Paper Foreign Exchange Intervention (WPFXI) A Dataset of Public Data and Proxies.csv` | research proxy dataset; product terms pending review |

The exact dataflow versions each parser accepts are recorded in `config/imf_wide_contracts.csv`.
Bilateral trade by partner country (IMTS) is deliberately not registered.

### SDMX alternative for seven sources

For `imf_cpi`, `imf_er`, `imf_eer`, `imf_ctot`, `imf_bop`, `imf_mfs_ir` and `imf_wpfxi`, an SDMX-CSV
response from the IMF SDMX 2.1 API (<https://api.imf.org/external/sdmx/2.1>) is an alternative to
the portal export. It goes in the same folder under the same name with `.sdmx.csv` in place of
`.csv`, for example `Consumer Price Index (CPI).sdmx.csv`. The parser recognises the format from the
first header field (`DATAFLOW`). It checks the dataflow, version, dimension order and Paraguay key
against `config/imf_sdmx_contracts.csv`. It accounts for every record as an observation, a keyed
record with a blank value, or a record with a blank dimension code.

`Rscript acquire_imf_sdmx.R` downloads these responses into a staging folder. The procedure is in
`docs/ACQUISITION_RUNBOOK.md`, section "IMF SDMX". WPFXI is off by default: its contract row has
`download_enabled = FALSE` while its product terms are pending, and the downloader has no override.

**Terms for scripted access.** The IMF terms (<https://www.imf.org/en/About/copyright-and-terms>,
verified 2026-11-27) prohibit bulk download by automated technology without permission. The
downloader therefore makes one targeted request for Paraguay per dataflow, with a pause between
requests. It runs only when an operator starts it and is never scheduled or run in CI.

**Attribution form:** "Source: International Monetary Fund, <Dataset name>, <link>", for example
"Source: International Monetary Fund, Consumer Price Index (CPI), https://data.imf.org/", with a
note of any transformation.
