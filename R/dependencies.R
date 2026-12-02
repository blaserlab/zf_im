# Packages used by the manuscript scripts.
suppressPackageStartupMessages({
  library(ggplot2)
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(purrr)
  library(stringr)
  library(cowplot)
})

# Attach the processed manuscript data before globals.R derives shared objects.
if (!requireNamespace("zfcht.cellcounter.datapkg", quietly = TRUE)) {
  stop(
    "Install zfcht.cellcounter.datapkg from the manuscript data tarball ",
    "as described in README.md, then source R/dependencies.R again.",
    call. = FALSE
  )
}
projectData::data_attach("zfcht.cellcounter.datapkg", replace = TRUE)
