# Reproduce the zebrafish CHT cell-counting figures

This R project regenerates the computational panels of manuscript Figures 2–6 and Supplementary Figures S1–S2 from the processed data. Each PDF preserves the manuscript layout, including spaces for microscopy images and artwork added during figure assembly. Figure 1 is assembled separately. The figure build requires neither raw images nor model weights.

## 1. Get the code and processed data

Extract the manuscript review bundle. It contains the `zf_im/` project and the matching **`zfcht.cellcounter.datapkg_0.0.0.9047.tar.gz`** alongside it. If you received only the Git checkout, request this exact tarball from the corresponding author at bradley.blaser@osumc.edu. The data-package source checkout links to lab storage. The tarball contains the 49 datasets used by the analysis and related reporting workflows.

Open `zf_im/zf_im.Rproj` in RStudio, or start a fresh R session in the directory containing `zf_im.Rproj`. Run the following commands from that directory. The build was tested on Linux with R 4.6.2 and `projectData` 0.1.0.

## 2. Install the figure dependencies and the data package

Run once in R. The figure packages come from CRAN and Bioconductor. For Figure 4, use an R 4.6 installation with the corresponding Bioconductor release. [SummarizedHeatmap installation instructions](https://bioconductor.org/packages/release/bioc/html/SummarizedHeatmap.html)

```r
install.packages(c(
  "BiocManager", "projectData", "conflicted", "cowplot", "dplyr", "dr4pl", "fs", "ggplot2",
  "ggtext", "here", "patchwork", "purrr", "RColorBrewer", "readr", "scales",
  "stringr", "tibble", "tidyr"
), repos = "https://cloud.r-project.org")
BiocManager::install("SummarizedHeatmap", ask = FALSE, update = FALSE)

# If you saved the tarball elsewhere, change this path.
tarball <- "../zfcht.cellcounter.datapkg_0.0.0.9047.tar.gz"
install.packages(tarball, repos = NULL, type = "source")

pkg <- "zfcht.cellcounter.datapkg"
stopifnot(
  as.character(packageVersion(pkg)) == "0.0.0.9047",
  "full_pipeline_validation_inst_metrics" %in% utils::data(package = pkg)$results[, "Item"]
)
```

The SHA-256 of the manuscript data tarball is `bcf00529978f585604188e41b73ac6a2247cd64e8d71f890d9e7e1b6eb895e76`.

## 3. Attach the data and generate the figures

From a fresh R session in the project root, run this block in order.

```r
source("R/dependencies.R")  # Loads plotting packages and attaches the data collection.
source("R/globals.R")       # Sets themes, derives shared objects and loads the save helpers.
set.seed(1)                 # Makes the jittered point positions repeatable across full builds.
source("R/make_all_figs.R")
list.files(figs_out, pattern = "[.]pdf$")
```

The first line runs `projectData::data_attach("zfcht.cellcounter.datapkg", replace = TRUE)`. This makes the installed datasets available by name before `R/globals.R` uses them. To inspect a dataset after setup, run `head(full_pipeline_validation_inst_metrics)`.

Seven PDFs are written to **`outputs/figures/`**. To rebuild only one figure, run the first three setup lines above, then source its script from the table below.

| Manuscript figure | Computational content | Script under `R/figs/composition/` | Output PDF |
|---|---|---|---|
| 2 | Generalist model performance and image rescaling | `fig_2_panel.R` | `fig_2_panel.pdf` |
| 3 | CHT segmentation, cell detection and count agreement | `fig_3_panel.R` | `fig_3_panel.pdf` |
| 4 | Dataset similarity and F1 across preprocessing variants | `fig_4_panel.R` | `fig_4_panel.pdf` |
| 5 | Ibrutinib dose response and performance on an external dataset | `fig_5_panel.R` | `fig_5_panel.pdf` |
| 6 | GPU cost and inference latency versus F1 | `fig_6_panel.R` | `fig_6_panel.pdf` |
| S1 | Image dimensions and the CHT preprocessing cutoff | `fig_S1_panel.R` | `sup_cht_train.pdf` |
| S2 | Training loss, instance diameter and inference timing | `fig_S2_panel.R` | `sup_hspc_train.pdf` |

For example, `source("R/figs/composition/fig_3_panel.R")` rebuilds Figure 3. Composition scripts call the panel-building scripts in `R/figs/staging/` and the exporters in `R/helper_fxns/`. The historical package inventories in `library_catalogs/` describe the original analysis machines.

## Optional supplementary tables

Tables S1–S5 and S7–S11 use additional packages. Install these once. Word export uses Pandoc (bundled with RStudio), and PNG export requires Chrome or Chromium accessible to `webshot2`. If browser discovery fails, set `CHROMOTE_CHROME` to the full path of the browser executable.

```r
install.packages(c("gt", "officer", "rmarkdown", "webshot2"),
                 repos = "https://cloud.r-project.org")
```

After sourcing `R/dependencies.R` and `R/globals.R`, run `source("R/make_all_tables.R")`. The build writes 12 Word files and 12 PNGs to `outputs/tables/`, including S3a–c. To rebuild a single table, source its script, for example `source("R/tables/sup_table_1.R")`. Table S6 was prepared in Excel.

To change either output location, define `figs_out` or `tables_out` in an optional `R/local_configs.R` before sourcing `R/globals.R`. The defaults work in a clean checkout. The export helpers also accept configured rclone destinations.

## Related repositories

- Processed-data documentation and preparation scripts. [zfcht.cellcounter.datapkg](https://github.com/blaserlab/zfcht.cellcounter.datapkg)
- Cell counting on new microscopy images. [zf_cht_cell_counter](https://github.com/blaserlab/zf_cht_cell_counter)
- Model training and benchmarking. [zf_cht_cell_counter_project](https://github.com/blaserlab/zf_cht_cell_counter_project)
