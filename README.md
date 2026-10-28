# `zf_im`: manuscript figures and tables

`zf_im` is an R project (not an installable package) containing the R analysis and reporting code used to generate figures and tables for the zebrafish CHT cell-counting manuscript. Related repositories provide:

-   [zf_cht_cell_counter](https://github.com/blaserlab/zf_cht_cell_counter): the core cell-counting pipeline.

-   [zf_cht_cell_counter_project](https://github.com/blaserlab/zf_cht_cell_counter_project): model training, generalist model benchmarking, and inference workflows.

-   [zfcht.cellcounter.datapkg](https://github.com/blaserlab/zfcht.cellcounter.datapkg): curated analysis objects used in manuscript reporting.

The current manuscript outputs are defined by:

-   `R/figs/composition/` for main and supplementary figures; and

-   `R/tables/` for supplementary tables.

`R/make_all_figs.R` sources every figure composition script, and `R/make_all_tables.R` sources every `R/tables/sup_table_*.R` script.

## Repository structure

``` text
zf_im/
├── R/
│   ├── dependencies.R               # R packages and data-package installation/attachment
│   ├── globals.R                    # shared themes, labels, palettes, and analysis config;
│   │                                #   also sources the saving helpers (mysave, save_table_outputs)
│   ├── local_configs.R              # output paths/settings; git-ignored; change for your own paths
│   ├── make_all_figs.R              # sources every figure composition script
│   ├── make_all_tables.R            # sources every sup_table_*.R script
│   ├── figs/
│   │   ├── composition/             # multipanel figure assembly scripts
│   │   └── staging/                 # analysis and panel-building scripts
│   ├── tables/                      # supplementary table scripts (sup_table_*.R) and
│   │                                #   supporting table utilities
│   └── helper_fxns/                 # saving and plotting helpers (mysave, deliver_file,
│                                    #   save_table_outputs, stack_aligned, ...)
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

`R/tables/` contains Supplementary Tables S1-S5 and S7-S11 as `sup_table_*.R` scripts. Each defines and calls a `make_sup_table_*()` function that sources its staging script(s) and calls `save_table_outputs()`. Supplementary Table S6 is intentionally absent: it was built in Excel.

`R/tables/` also holds two supporting scripts that are not part of the `sup_table_*` build: `sup_gen_train_hyperparam_table.R` (extracts generalist-model training settings) and `keyence_chem_screen_detection_metrics.R` (interhuman detection-agreement summaries, not currently used by any figure or table).

Output destinations (`figs_out`, `tables_out`) may be a local directory or an rclone remote (e.g. `myremote:path/to/dir`); see `R/helper_fxns/deliver_file.R`.

By default, tables are saved as Word (`.docx`) and PNG through `default_gt_formats` in `R/globals.R`.

## Data dependency

The curated datasets used here are maintained separately in the [`zfcht.cellcounter.datapkg`](https://github.com/blaserlab/zfcht.cellcounter.datapkg) repository. Keeping the data package separate from this repository makes the division of responsibility explicit:

-   the **data-package repository** owns curated data objects; and
-   **`zf_im`** owns manuscript analyses, visual styling, figure composition, and table export.

`R/dependencies.R` installs the data package with `blaseRtemplates::install_one_package("zfcht.cellcounter.datapkg")` (the latest cached version; a commented alternative installs from a tarball with `pak::pak()`), then attaches its objects with `projectData::data_attach()`. On another system, install the data package yourself (see below) and adjust that section of `R/dependencies.R`. The data objects must be attached before `R/globals.R` evaluates its analysis-wide derived objects.

### Installing the data package from GitHub

If the data package is not already installed, install it directly from the linked GitHub repository with `remotes`:

``` r
install.packages("remotes") # needed only if remotes is not already installed
remotes::install_github("blaserlab/zfcht.cellcounter.datapkg")
```

After installing the data package, individual datasets can be loaded with:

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

Install the packages loaded by `R/dependencies.R` (including the lab packages `blaseRtools`, `blaseRdata`, `blaseRtemplates`, `projectData`, and `SummarizedHeatmap`) and install the separate data package. The files in `library_catalogs/` record the package environments used on the original analysis systems and can be consulted when exact package versions are needed.

### 3. Set local output paths

At the end of configuration, `R/globals.R` sources the git-ignored file `R/local_configs.R` if it exists. Create it and define machine-specific output destinations there so they do not enter version control (a local directory or an rclone remote):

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

# all figures
source("R/make_all_figs.R")

# all tables
source("R/make_all_tables.R")
```

The setup scripts

1.  load packages and data through `R/dependencies.R`; and
2.  apply global and local configuration from `R/globals.R`, which also loads the export helpers `mysave()` and `save_table_outputs()`.

Composition scripts save their products as they are sourced, so these calls do not return an R object. Finished files appear under `figs_out` and `tables_out`.

## Want to recreate one output?

Run the shared setup above (`R/dependencies.R` and `R/globals.R`), then source the relevant script:

``` r
# Rebuild only manuscript Figure 3
source("R/figs/composition/fig_3_panel.R")

# Or rebuild only Supplementary Table S1
source("R/tables/sup_table_1.R")
```

To change a figure or table, follow the composition or table script to the staging script(s) it sources. Shared manuscript appearance (fonts, palette, labels, method ordering) belongs in `R/globals.R`; reusable export behavior belongs in `R/helper_fxns/`.

## Scope

-   Generated PDFs and PNGs, `R/local_configs.R`, and `.rda` files are ignored by Git. Dataset ordering and color objects live in, and are reproducible from, the companion data package.
