# `zf_im`: manuscript figures and tables

`zf_im` is an R project (not an installable package) containing the R analysis and reporting code used to generate figures and tables for the zebrafish CHT cell-counting manuscript. Related repositories provide:

-   [zf_cht_cell_counter](https://github.com/x-vesco/zf_cht_cell_counter): the core cell-counting pipeline.

-   [zf_cht_cell_counter_project](https://github.com/x-vesco/zf_cht_cell_counter_project): model training, generalist model benchmarking, and inference workflows.

-   [zfcht.cellcounter.datapkg](https://github.com/x-vesco/zfcht.cellcounter.datapkg): curated analysis objects used in manuscript reporting.

The current manuscript outputs are defined by:

-   `R/figs/composition/` for main and supplementary figures; and

-   `R/tables/` for supplementary tables.

`R/figs/make_all_figs.R` sources every figure composition script. Tables are built by sourcing the individual `R/tables/sup_table_*.R` scripts.

## Repository structure

``` text
zf_im/
├── R/
│   ├── dependencies.R               # R packages and external data-package loading
│   ├── globals.R                    # shared themes, labels, palettes, and analysis config;
│   │                                #   also sources the gt table helper
│   ├── local_configs.R              # local paths/settings; git-ignored; change for your own file paths
│   ├── figs/
│   │   ├── make_all_figs.R          # sources every figure composition script
│   │   ├── composition/             # multipanel figure assembly scripts
│   │   └── staging/                 # analysis and panel-building scripts
│   ├── tables/                      # supplementary table scripts (sup_table_*.R)
│   └── helper_fxns/                 # saving and plotting helpers (mysave, save_table_outputs, ...)
├── library_catalogs/                # package-library snapshots from analysis systems
└── zf_im.Rproj                      # RStudio project
```

### How the manuscript build is organized

The scripts form three layers:

1.  **Staging scripts** in `R/figs/staging/` transform data-package objects into individual plots or `gt` tables.
2.  **Composition scripts** in `R/figs/composition/` (figures) and `R/tables/` (tables) source the staging scripts they need, arrange or format the resulting objects, and save the finished output.
3.  **Shared setup** in `R/dependencies.R`, `R/globals.R`, and `R/helper_fxns/` provides packages, data, styling, and export helpers.

The composition and table scripts are the source of truth for the manuscript as it currently stands. Staging scripts should normally be reached through them rather than run as an independent batch.

## Current manuscript outputs

### Figures

`R/figs/composition/` contains the composition scripts for main Figures 2-6 and the supplementary CHT-training (`sup_cht_train.R`) and HSPC-training (`sup_hspc_train.R`) figures. Each script defines a `make_*()` function, sources its required staging panels, builds the final layout, and calls `mysave()`.

### Tables

`R/tables/` contains Supplementary Tables S1-S5 and S7-S11 as `sup_table_*.R` scripts. Each defines a `make_sup_table_*()` function that sources its staging script(s) and calls `save_table_outputs()`. Supplementary Table S6 is intentionally absent: it was built in Excel.

By default, tables are saved as Word (`.docx`) and PNG through `default_gt_formats` in `R/globals.R`.

## Data dependency

The curated datasets used here are maintained separately in the [`zfcht.cellcounter.datapkg`](https://github.com/blaserlab/zfcht.cellcounter.datapkg) repository. Keeping the data package separate from this repository makes the division of responsibility explicit:

-   the **data-package repository** owns curated data objects; and
-   **`zf_im`** owns manuscript analyses, visual styling, figure composition, and table export.

`R/dependencies.R` currently loads the data package from a lab filesystem path with `blaseRdata::project_data()`. On another system, make the data-package checkout available locally and update that path for the current environment. The scripts expect the data objects to be loaded before `R/globals.R` evaluates its analysis-wide derived objects.

### Installing the data package from GitHub

If the data package is not already installed, install it directly from the linked GitHub repository with `remotes`:

``` r
install.packages("remotes") # needed only if remotes is not already installed
remotes::install_github("blaserlab/zfcht.cellcounter.datapkg")
```

After installing the data package, individual datasets can be loaded with: The repository is available at [github.com/blaserlab/zfcht.cellcounter.datapkg](https://github.com/blaserlab/zfcht.cellcounter.datapkg).

``` r
library(zfcht.cellcounter.datapkg)

data(
  "full_pipeline_validation_inst_metrics",
  package = "zfcht.cellcounter.datapkg"
)
```

## Reproducing the manuscript outputs

### 1. Open the project

Open `zf_im.Rproj`. Composition and staging scripts use paths relative to the project root.

### 2. Prepare dependencies and data

Install the packages loaded by `R/dependencies.R` and make the separate data package available at the location passed to `project_data()`. The files in `library_catalogs/` record the package environments used on the original analysis systems and can be consulted when exact package versions are needed.

### 3. Set local output paths

`R/globals.R` creates and sources the git-ignored file `R/local_configs.R` at the end of configuration. Define machine-specific output directories there so they do not enter version control:

``` r
figs_out <- "/absolute/path/to/manuscript/figures"
tables_out <- "/absolute/path/to/manuscript/tables"
```

## Generating and saving outputs

### 4. Run the build

From the repository root, load the shared setup, then run the figure compositions:

``` r
source("R/dependencies.R")
source("R/globals.R")
source("R/helper_fxns/mysave.R")

# all figures
source("R/figs/make_all_figs.R")

# all tables
purrr::walk(fs::dir_ls("R/tables", regexp = "sup_table_\\d+\\.R$"), source)
```

The setup scripts

1.  load packages and data through `R/dependencies.R`;
2.  apply global and local configuration from `R/globals.R` (which also loads `save_table_outputs()`); and
3.  `mysave.R` loads the figure export helper.

Composition scripts save their products as they are sourced, so these calls do not return an R object. Finished files appear under `figs_out` and `tables_out`.

## Want to recreate one output?

Run the shared setup above, then source the relevant script:

``` r
# Rebuild only manuscript Figure 3
source("R/figs/composition/fig_3_panel.R")

# Or rebuild only Supplementary Table S1
source("R/tables/sup_table_1.R")
```

To change a figure or table, follow the composition or table script to the staging script(s) it sources. Shared manuscript appearance (fonts, palette, labels, method ordering) belongs in `R/globals.R`; reusable export behavior belongs in `R/helper_fxns/`.

## Scope

-   Generated PDFs, PNGs, local configuration, and `.rda` outputs are ignored by Git. Dataset ordering and color objects now live in and are reproducible from the companion data package.
