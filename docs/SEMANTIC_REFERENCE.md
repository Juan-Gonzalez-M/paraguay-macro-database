# Bank and finance semantic reference

## Source and contract

The reference workbook (`Referencias_bancos_financieras.xlsx`; see `DATA_SOURCES.md`) is ingested as the optional `bank_reference` source. It is processed before the bank and finance-company panels, whose documented views depend on its dimensions. Without it those panels load with their raw codes only.

The parser reads Excel named tables rather than fixed cell coordinates. `config/reference_schema.csv` defines, for each expected table, the worksheet, display-name hint, role, entity type and exact column list.

Tables are resolved by worksheet plus column signature first. A display name is consulted only when signatures are ambiguous. A missing, ambiguous or structurally changed table fails the source transaction.

## Reference contents

| Semantic object | Purpose |
|---|---|
| Institution records | Bank and finance-company identities, including system totals |
| Currency codes | Bulletin currency codes with separate origin and unit (see below) |
| Financial-statement items | Statement hierarchy per institution family |
| Financial-statement account mappings | Underlying accounts per statement item; exact duplicate rows are deduplicated |
| Ratios | Published ratio definitions per institution family |
| Portfolio items | Credit-portfolio concepts per institution family |
| Portfolio account mappings | Bank portfolio-account composition |
| Detailed credit activities | Activity code/description to bulletin sector |
| Credit sectors | Derived stable dimension shared by aggregate-sector and detailed-activity views |
| Named-table load records | Source-table inventory and signatures, one per table per vintage |

Minimum row counts per table are enforced as acceptance checks, and the full named-table structure is enforced exactly.

## Mapping rules

- Entity joins require both `entity_type` and numeric-equivalent entity code.
- Currency joins use numeric-equivalent bulletin currency code.
- EEFF joins use institution family, normalized published label and report code.
- Ratio joins use institution family and normalized published label.
- Portfolio joins use institution family and normalized portfolio label.
- Detailed activities join on normalized description; the reference’s activity code and bulletin sector are appended.
- Semantic normalization lowercases, trims, collapses whitespace and removes Latin diacritics so source spellings such as `GANADERIA` match the verified `GANADERÍA`. It does not perform fuzzy matching.

## Currency semantics

The source label and measurement unit are separate facts:

| Code | Bulletin label | `currency_of_origin` | `unit_currency` | Interpretation |
|---|---|---|---|---|
| 6900 | MN | PYG | PYG | Operations in guaraníes, reported in guaraníes |
| 6200 | ME | FX | PYG | Foreign-currency operations converted to guaraníes at the month-end exchange rate |
| 6100 | USD | FX | USD | Future rule for values actually reported in foreign currency |

The bank and finance bulletins publish 6900 and 6200, not 6100. A hard validation requires any description containing “convertidos a Gs.” to have `unit_currency = PYG`.

Account identifiers are forced to text during ingestion. `account_number_raw` preserves the official spacing/sign, while `account_number` contains digits only for joins. Scientific notation is rejected.

Underlying account mappings are separate one-to-many bridge tables. They are not joined directly to observation views because that would multiply each published observation by its component accounts.

## Mapping assurance

`validate_documented_financial_source()` requires complete entity/currency coverage and at least 99.9% hierarchy/activity coverage. Coverage below 95% is an error; smaller shortfalls are warnings. `outputs/documented_financial_coverage_latest.csv` reports row counts and mapped counts for all ten documented views.

A row that cannot be classified, such as a published label with no report code or a ratio label absent from the reference, keeps its raw columns with null semantic keys. It is never discarded and never matched by guesswork.

## Version behavior

Every distinct reference workbook is archived and receives a `vintage_id`. Snapshot tables preserve the parsed reference rows for that vintage. Current dimensions replace attributes for matching semantic keys while retaining each key’s original `first_vintage_id`.
