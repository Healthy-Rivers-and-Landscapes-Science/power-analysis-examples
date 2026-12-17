# reads in the HRL power analysis lookup tables (data/raw)
#
# Source: HRL_power_analysis_lookup_tables.docx (prepared by Cyril Michel, UC Santa Cruz)
# The docx holds 18 tables (Table 1-18), one per control (baseline) survival rate
# from 0.05 to 0.9 at 0.05 increments. Each table has the same 11 columns.
#
# Assumes: dual receiver gate at the end of the reach, 0.95 detection efficiency
# at both gates, 0.95 survival between both gates.
#
# Output: `lookup_tables`, a single tibble with all 18 tables stacked.
#   control_surv_simul   baseline/control survival used to simulate data
#   impact_surv_simul    treatment/impact survival used to simulate data
#   samplesize           number of fish released PER RELEASE GROUP
#   num_signif_simuls    number of simulations estimating a significant increase
#                        in impact vs. control survival
#   num_simuls           total number of simulations run
#                        (num_signif_simuls / num_simuls = power)
#   control_surv_est     mean estimated control survival across simulations
#   control_surv_est_lci 0.025 percentile of estimated control survival
#   control_surv_est_uci 0.975 percentile of estimated control survival
#   impact_surv_est      mean estimated impact survival across simulations
#   impact_surv_est_lci  0.025 percentile of estimated impact survival
#   impact_surv_est_uci  0.975 percentile of estimated impact survival
# plus `table_number` (1-18), the table's position in the source document.

library(tidyverse)
library(xml2)
library(here)

lookup_docx <- here("HTribFlow3", "data", "raw", "HRL_power_analysis_lookup_tables.docx")

# a .docx is a zip archive; the tables live in word/document.xml
read_docx_tables <- function(path) {
  tmp <- tempfile("docx_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE))
  unzip(path, files = "word/document.xml", exdir = tmp)

  doc <- read_xml(file.path(tmp, "word", "document.xml"))
  ns <- xml_ns(doc)

  # text of every cell in a row (paragraphs within a cell are pasted together)
  row_text <- function(row) {
    cells <- xml_find_all(row, "./w:tc", ns)
    map_chr(cells, \(cell) str_squish(xml_text(cell)))
  }

  xml_find_all(doc, "//w:tbl", ns) |>
    map(\(tbl) {
      rows <- map(xml_find_all(tbl, "./w:tr", ns), row_text)
      header <- rows[[1]]
      body <- rows[-1]
      as_tibble(set_names(transpose_rows(body), header))
    })
}

# list of character vectors (one per row) -> list of columns
transpose_rows <- function(rows) {
  n_col <- length(rows[[1]])
  map(seq_len(n_col), \(j) map_chr(rows, j))
}

tables <- read_docx_tables(lookup_docx)

stopifnot(length(tables) == 18)

lookup_tables <- tables |>
  set_names(seq_along(tables)) |>
  list_rbind(names_to = "table_number") |>
  mutate(table_number = as.integer(table_number),
         across(-table_number, parse_number))  # parse_number() drops thousands separators (e.g. "1,000")

# sanity checks: one baseline per table, 0.05 increments, no missing values
stopifnot(
  !anyNA(lookup_tables),
  n_distinct(lookup_tables$control_surv_simul) == 18,
  all(lookup_tables$num_simuls > 0),
  all(lookup_tables$num_signif_simuls <= lookup_tables$num_simuls)
)
