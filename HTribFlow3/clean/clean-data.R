# cleans data

library(tidyverse)

source(here::here("HTribFlow3", "ingest", "read-data.R"))

acoustic_telemetry_sample_size_lu <- lookup_tables |>
  select(-table_number) |>
  glimpse()

write_csv(acoustic_telemetry_sample_size_lu, here::here("HTribFlow3", "data", "clean", "acoustic_telemetry_sample_size_lu.csv"))
