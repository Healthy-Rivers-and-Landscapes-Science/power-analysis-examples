# Publish the data package to EDI (template: https://github.com/FlowWest/hrl-edi-template)
# Run make-eml.R first.
#
# Needs the hrlpub package and your EDI credentials (see the hrl-docs
# "Publishing data to EDI" quickstart). Evaluate in staging before production.

library(hrlpub)
library(here)

edi_number <- "edi.XXXX.1"  # TODO: must match make-eml.R

if (grepl("X", edi_number)) stop("Set edi_number at the top of publish-data.R.", call. = FALSE)

publish_data_edi(publish_type = "new",  # TODO: "update" for later versions of this package
                 edi_number = edi_number,
                 publish_environment = "staging",  # TODO: "production" after the staging evaluation passes
                 # hrlpub's default looks in publish/eml at the project root
                 path_eml_file = here("HTribFlow3", "publish", "eml", paste0(edi_number, ".xml")))
