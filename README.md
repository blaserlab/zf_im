# zf_im

`zf_im` is an R package for generating figures and summary tables for the Zebrafish CHT Cell Counter project.

This repository contains the figure-generation and reporting code used in the associated analysis. Model training, inference, and the core cell-counting pipeline are maintained separately in `zf_cht_cell_counter_project`.

## Data dependency

The curated datasets used by the figure scripts are maintained in the [`zfcht.cellcounter.datapkg`](https://github.com/blaserlab/zfcht.cellcounter.datapkg) R package. This separation keeps the figure-generation code independent from the underlying data objects.

After installing the data package, individual datasets can be loaded with:

``` r
library(zfcht.cellcounter.datapkg)

data(
  "full_pipeline_validation_inst_metrics",
  package = "zfcht.cellcounter.datapkg"
)
```

## Generating staging figures

Run the staging entry point from the root of this repository after loading the required project data:

``` r
source("R/configs.R")
source("R/figs/source_staging.R")

source_figs <- source_staging_figures()
```

`source_staging_figures()` uses `here` to locate the staging directory and sources each script exactly once. Provider scripts are sourced before scripts that depend on their functions or plot objects.

Staging scripts should not be sourced by walking the directory alphabetically because some figures depend on objects created by other staging scripts.

## Generating and saving combined figures

To generate and save all combined figures, run the following from the repository root:

``` r
source("R/figs/save_all_bio_info_upd.R")
```

This entry point sources the individual figure panels in:

``` text
R/figs/comp_bioinfo_upd/
```

and then assembles and saves the combined figures.
