# Make the EML for the acoustic telemetry sample size lookup table data package
# (EMLassemblyline workflow). Adapted from the edi-redd project's make-eml.R and
# hrlpub::make_eml_edi() (template: https://github.com/FlowWest/hrl-edi-template).
#
# hrlpub::make_eml_edi() is not called directly because it
#   - looks for publish/metadata and data/clean at the project root (here()),
#     but this project keeps them under HTribFlow3/, and
#   - reads a `date` column from every data table (this simulation lookup table
#     has no dates).
# The steps below are the same as that function's.
#
# Needs the EDI_USER_ID environment variable (your EDI user id, e.g. in .Renviron).
# Run ingest/read-data.R, clean/clean-data.R and qc/qc-data.R first.

library(tidyverse)
library(here)
library(EMLassemblyline)

path_metadata <- here("HTribFlow3", "publish", "metadata")
path_data     <- here("HTribFlow3", "data", "publish")   # files that get published
path_eml      <- here("HTribFlow3", "publish", "eml")

edi_number <- "edi.2538.1"  #package id for this new data package (scope.identifier.revision)
title <- "Acoustic telemetry sample size lookup table for juvenile salmon survival power analysis"  # TODO: confirm title
maintenance <- "Complete. These simulation results are not expected to be updated."  # TODO: confirm

if (grepl("X", edi_number)) stop("Set edi_number at the top of make-eml.R.", call. = FALSE)

### Tables ----
# one data file + one attributes file (metadata/attributes/) per table
tables <- tribble(
  ~file,                                   ~name,                                 ~description,
  "acoustic_telemetry_sample_size_lu.csv", "Acoustic telemetry sample size lookup", "Simulation results for the number of fish needed per release group to detect an increase in juvenile salmon survival between a control and an impact release group, for combinations of control survival (0.05-0.9), impact survival (0.1-0.95), and release group sample size (100-3000), with 100 simulations per combination. Assumes a dual receiver gate at the end of the reach, a detection efficiency of 0.95 at both gates, and a survival of 0.95 between the gates."
)

# the clean table is published as is: copy it into the publish folder
# (EMLassemblyline reads every data table from one folder)
dir.create(path_data, showWarnings = FALSE, recursive = TRUE)
file.copy(here("HTribFlow3", "data", "clean", tables$file),
          file.path(path_data, tables$file), overwrite = TRUE)

missing_files <- setdiff(tables$file, list.files(path_data))
if (length(missing_files) > 0) {
  stop("Not in ", path_data, " (clean/clean-data.R writes these to data/clean): ",
       paste(missing_files, collapse = ", "), call. = FALSE)
}

### Metadata text files EMLassemblyline reads ----
# attributes_<table>.csv (edited by hand) -> attributes_<table>.txt (tab separated)
walk(tables$file, function(file_name) {
  attributes_name <- paste0("attributes_", tools::file_path_sans_ext(file_name))
  # read everything as text and keep "NA" as the text "NA" (the missing value code)
  read_csv(file.path(path_metadata, "attributes", paste0(attributes_name, ".csv")),
           col_types = cols(.default = "c"), na = character()) |>
    write.table(file = file.path(path_metadata, paste0(attributes_name, ".txt")),
                sep = "\t", row.names = FALSE, quote = FALSE, na = "")
})
# personnel/personnel.csv (edited by hand) -> personnel.txt
read_csv(file.path(path_metadata, "personnel", "personnel.csv"), show_col_types = FALSE) |>
  write.table(file = file.path(path_metadata, "personnel.txt"),
              sep = "\t", row.names = FALSE, quote = FALSE, na = "")

### Make the EML ----
# No temporal coverage: the data are simulation results that are not tied to a date
# range. Geographic coverage (Central Valley, California) comes from
# metadata/geographic_coverage.txt.
make_eml(
  path = path_metadata,
  data.path = path_data,
  eml.path = path_eml,
  dataset.title = title,
  maintenance.description = maintenance,
  data.table = tables$file,
  data.table.name = tables$name,
  data.table.description = tables$description,
  user.id = Sys.getenv("EDI_USER_ID"),
  user.domain = "EDI",
  package.id = edi_number
)

print("If issues are found, use EMLassemblyline::issues() for more information.")
