# HTribFlow3: acoustic telemetry sample size lookup table

Power analysis for hypothesis **HTribFlow3** of the Healthy Rivers and Landscapes
(HRL) Science Plan:

> Pulse flows provided during spring months will increase survival of downstream
> migrating juvenile Chinook salmon, as indicated by an increase in the survival
> rate of juvenile outmigration associated with pulse flow releases.

This folder holds the simulation lookup table that Science Committee members can use
to decide how many fish to tag when planning a pulse flow and an acoustic telemetry
study of its effect on survival. The data are published on EDI:

**[edi.2538.1 - Acoustic telemetry sample size lookup table for juvenile salmon survival power analysis](https://portal.edirepository.org/nis/mapbrowse?packageid=edi.2538.1)**

## What the data are

`acoustic_telemetry_sample_size_lu.csv` has 1,710 rows, one for each combination of

- control (baseline) survival, `control_surv_simul`: 0.05 to 0.9 in steps of 0.05
- impact survival, `impact_surv_simul`: 0.1 to 0.95 in steps of 0.05 (always above control)
- release group size, `samplesize` (fish per release group): 100, 200, 300, 400, 500, 600, 800, 1000, 1500, 3000

For each combination, 100 sets of encounter histories were simulated for a two-reach
system with a detection efficiency of 0.95 at both detection gates and a survival of
0.95 in the reach between the gates. Survival of each release group was estimated with
a Cormack-Jolly-Seber model (R package `marked`). A simulation counts as detecting a
significant increase when the lower 95% confidence limit of the treatment effect is
above zero.

| Column | Description |
|--------|-------------|
| `control_surv_simul` | Control survival used to simulate the data |
| `impact_surv_simul` | Impact survival used to simulate the data |
| `samplesize` | Fish released per release group |
| `num_signif_simuls` | Simulations that detected a significant increase in the impact group |
| `num_simuls` | Total simulations run (100) |
| `control_surv_est`, `_lci`, `_uci` | Mean, 0.025 and 0.975 percentiles of estimated control survival |
| `impact_surv_est`, `_lci`, `_uci` | Mean, 0.025 and 0.975 percentiles of estimated impact survival |

Power is `num_signif_simuls / num_simuls`.

## Using the table

Suppose existing telemetry data suggest a control survival of about 0.5 and a flow
action may raise survival to 0.65. Filter to those two values and read power by release
group size:

```r
library(tidyverse)

lu <- read_csv("HTribFlow3/data/clean/acoustic_telemetry_sample_size_lu.csv")

lu |>
  filter(control_surv_simul == 0.5, impact_surv_simul == 0.65) |>
  mutate(power = num_signif_simuls / num_simuls) |>
  select(samplesize, power)
```

Power is 0.53 with 100 fish per release group and 0.90 with 200, so a single control
and a single impact release group should each have at least 200 tagged fish (400 total).

## Folder contents

| Folder | Purpose |
|--------|---------|
| `scripts/` | Cyril Michel's original simulation code (`marked` CJS models) that produced the results |
| `data/raw/` | Source Word documents: the lookup tables and the methods documentation |
| `ingest/read-data.R` | Reads the 18 tables (one per control survival value) out of the Word document |
| `clean/clean-data.R` | Stacks them into one table and writes `data/clean/acoustic_telemetry_sample_size_lu.csv` |
| `qc/qc-data.R` | Structural checks and exploratory plots of the clean table |
| `publish/` | Metadata, EML and scripts used to publish to EDI (see `publish/README.md`) |

## Reproducing the workflow

Run from the repository root (paths use `here::here()`), in this order:

1. `HTribFlow3/clean/clean-data.R` (sources `ingest/read-data.R`)
2. `HTribFlow3/qc/qc-data.R`
3. `HTribFlow3/publish/make-eml.R` (needs the `EMLassemblyline` package and `EDI_USER_ID`)
4. `HTribFlow3/publish/publish-data.R` (needs the `hrlpub` package and EDI credentials)

## Citation and contact

Michel, C. 2026. Acoustic telemetry sample size lookup table for juvenile salmon
survival power analysis. Environmental Data Initiative.
https://portal.edirepository.org/nis/mapbrowse?packageid=edi.2538.1
(add the DOI from the EDI package page when citing).

Creator, contact and PI: Cyril Michel, University of California, Santa Cruz
(cyril.michel@noaa.gov).

The data are released under CC BY 4.0.
