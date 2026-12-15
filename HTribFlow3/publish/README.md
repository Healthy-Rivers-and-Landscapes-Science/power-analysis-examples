# publish/ - metadata and EML for the acoustic telemetry sample size lookup table

Structured like the HRL EDI template
(https://github.com/FlowWest/hrl-edi-template; steps in the hrl-docs
"Publishing data to EDI" quickstart) and modeled on the `edi-redd` project's
`publish/` folder. **Draft content is filled in** (methods, abstract, keywords,
personnel, license, attribute dictionary); it needs review.

The data package is one table, `acoustic_telemetry_sample_size_lu.csv`: the
lookup table from `data/raw/HRL_power_analysis_lookup_tables.docx` (Cyril Michel),
read by `ingest/read-data.R`, written to `data/clean/` by `clean/clean-data.R`
and checked by `qc/qc-data.R`.

## Draft decisions / things to check

- **EDI package id is not set.** `edi_number` is `edi.XXXX.1` in `make-eml.R` and
  `publish-data.R` (both stop until it is set). `publish-data.R` uses
  `publish_type = "new"` and the `staging` environment.
- **Personnel** (`personnel.txt`, `personnel/personnel.csv`, same people): Cyril
  Michel as creator, PI, and contact (EMLassemblyline requires at least one
  contact, so he is listed for that role too; change it if someone else should be
  the contact). Taken from the documentation: affiliation is "University of
  California, Santa Cruz" (the documentation also lists NOAA Fisheries); no
  ORCID. Funding agency/number are blank.
- **Geographic coverage** is the Central Valley, California (`geographic_coverage.txt`).
  The bounding box (N 40.6, S 35.0, E -118.5, W -122.6) is an approximate box
  around the valley; adjust it if you want something tighter. **Temporal coverage
  is left out on purpose**: the data are simulation results with no date range
  (EMLassemblyline lists it as optional).
- **Title and maintenance statement** (arguments in `make-eml.R`) are drafts.
- **Methods** are adapted from `data/raw/HRL Telemetry Sample Size Power Analysis_documentation.docx`.
  `methods.docx` has no headings on purpose: EML does not accept Word headings
  inside methods.
- **Attribute names**: the source document's column definitions say `_lcl`/`_ucl`
  but the table headers (and the data) use `_lci`/`_uci`; the dictionary follows
  the data.
- **Units**: survival rates use the EML unit `dimensionless`; counts use `number`
  (both in the EML dictionary, so `custom_units.txt` is empty).
- **Float noise in the clean CSV** (e.g. `0.15600000000000003`): the source values
  have three decimals. Consider rounding in `clean/clean-data.R` before publishing.
- Taxonomic coverage lists only the scientific name (authority columns blank).
  The taxonomy lookup in `make_eml()` needs internet access.

## Where things live

| Path | Holds |
|------|-------|
| `metadata/abstract.txt` | abstract |
| `metadata/methods.docx` | methods |
| `metadata/keywords.txt` | keywords (must include `Healthy Rivers and Landscapes`) |
| `metadata/personnel.txt`, `metadata/personnel/personnel.csv` | creators / contacts / funding |
| `metadata/taxonomic_coverage.txt` | Chinook salmon |
| `metadata/intellectual_rights.txt` | license (CC BY 4.0) |
| `metadata/custom_units.txt` | units outside the EML dictionary (none) |
| `metadata/attributes/attributes_acoustic_telemetry_sample_size_lu.csv` | data dictionary for the table |
| `eml/` | generated EML |
| `make-eml.R`, `publish-data.R` | build and submit |

`make-eml.R` copies the table from `data/clean/` into `data/publish/`, converts the
attributes and personnel CSVs to the tab-separated `.txt` files EMLassemblyline
reads, and writes `eml/<edi_number>.xml`. It does not call
`hrlpub::make_eml_edi()` because that function expects `publish/` and `data/clean/`
at the project root and a `date` column in every table. Evaluate the EML with
`publish-data.R` in staging first.

## Steps

1. Run `ingest/read-data.R` (called by `clean/clean-data.R`), then
   `clean/clean-data.R` and `qc/qc-data.R`.
2. Review and edit the metadata files above.
3. Set `edi_number` and run `make-eml.R` (needs `EDI_USER_ID`).
4. Run `publish-data.R` against staging, then production.
