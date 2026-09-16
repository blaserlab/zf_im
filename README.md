# `zf_im`: manuscript figures and tables

`zf_im` is an R package for generating figures and summary tables for the Zebrafish CHT Cell Counter project.

`zf_im` contains the R analysis and reporting code used to generate figures and tables for the zebrafish CHT cell-counting manuscript. Related repositories provide:

-   [zf_cht_cell_counter](https://github.com/x-vesco/zf_cht_cell_counter): the core cell-counting pipeline.

-   [zf_cht_cell_counter_project](https://github.com/x-vesco/zf_cht_cell_counter_project): model training, generalist model benchmarking, and inference workflows.

-   [zfcht.cellcounter.datapkg](https://github.com/x-vesco/zfcht.cellcounter.datapkg): curated analysis objects used in manuscript reporting.

The current manuscript outputs are defined by:

-   `R/figs/figs_composition/` for main and supplementary figures; and

-   `R/figs/tables_composition/` for supplementary tables.

`R/figs/save_all_figs_and_tables.R` loads the project dependencies and configuration, then sources every current figure composition and the explicitly listed table compositions.

## Repository structure

``` text
zf_im/
├── R/
│   ├── dependencies.R               # R packages and external data-package loading
│   ├── configs.R                    # shared themes, labels, palettes, and analysis config
│   ├── local_configs.R              # local paths/settings; git-ignored; change for your own file paths
│   ├── pptx_configs.R               # PowerPoint-specific output settings for thesis
│   ├── figs/
│   │   ├── save_all_figs_and_tables.R  # manuscript build entry point
│   │   ├── figs_composition/        # CURRENT manuscript figure assembly scripts
│   │   ├── tables_composition/      # CURRENT manuscript table assembly scripts
│   │   ├── staging/                 # analysis and panel-building scripts
│   │   ├── helper_fxns/             # figure/table sourcing and saving helpers
│   │   ├── staging_retired/         # superseded analyses retained for provenance
│   │   ├── poster/                  # poster-specific output scripts
│   │   └── thesis_composition/      # thesis-specific figure layouts
│   └── stats/
│       ├── functions/               # reusable analysis and export functions
│       ├── annotations/             # exploratory/annotation analyses
│       └── intermed_files/          # small tracked intermediate objects
├── library_catalogs/                # package-library snapshots from analysis systems
├── *_training_settings.csv          # exported model/training metadata used by tables
└── zf_im.Rproj                      # RStudio project
```

### How the manuscript build is organized

The scripts form three layers:

1.  **Staging scripts** in `R/figs/staging/` transform data-package objects into individual plots or `gt` tables.
2.  **Composition scripts** in `figs_composition/` and `tables_composition/` source the staging scripts they need, arrange or format the resulting objects, and save the finished output.
3.  **The entry point**, `save_all_figs_and_tables.R`, sources the shared setup and runs all current composition scripts.

Consequently, the composition directories—not `staging_retired/`, `poster/`, or `thesis_composition/`—are the source of truth for the manuscript as it currently stands. The staging directory remains important implementation detail, but its scripts should normally be reached through a composition script rather than run alphabetically as an independent batch.

## Current manuscript outputs

### Figures

`R/figs/figs_composition/` contains the composition scripts for main Figures 2–6 and the supplementary CHT-training and HSPC-training figures. Each script defines a `make_*()` function, sources its required staging panels, builds the final layout, and calls `mysave()`.

### Tables

`R/figs/tables_composition/` contains Supplementary Tables S1–S5 and S7–S11. The build entry point lists these files explicitly so their inclusion and order are visible in one place. Supplementary Table S6 is intentionally absent: it was build on Excel.

By default, table compositions request Word (`.docx`) and PNG outputs through `default_gt_formats` in `R/configs.R`.

## Data dependency

The curated datasets used here are maintained separately in the [`zfcht.cellcounter.datapkg`](https://github.com/blaserlab/zfcht.cellcounter.datapkg) repository. Keeping the data package separate from this repository makes the division of responsibility explicit:

-   the **data-package repository** owns curated data objects; and
-   **`zf_im`** owns manuscript analyses, visual styling, figure composition, and table export.

`R/dependencies.R` currently loads the data package from a lab filesystem path with `blaseRdata::project_data()`. On another system, make the data-package checkout available locally and update that path for the current environment. The scripts expect the data objects to be loaded before `R/configs.R` evaluates its analysis-wide derived objects.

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

Open `zf_im.Rproj`. Composition and staging scripts assume this location.

### 2. Prepare dependencies and data

Install the packages loaded by `R/dependencies.R` and make the separate data package available at the location passed to `project_data()`. The files in `library_catalogs/` record the package environments used on the original analysis systems and can be consulted when exact package versions are needed.

### 3. Set local output paths

`R/configs.R` creates and sources the git-ignored file `R/local_configs.R` at the end of configuration. Define machine-specific output directories there so they do not enter version control:

``` r
figs_out <- "/absolute/path/to/manuscript/figures"
tables_out <- "/absolute/path/to/manuscript/tables"
```

## Generating and saving combined figures

### 4. Run the canonical build

From the repository root:

``` r
source("R/figs/save_all_figs_and_tables.R")
```

This script

1.  loads packages and data through `R/dependencies.R`;
2.  applies global and local configuration from `R/configs.R`;
3.  loads the figure and table export helpers;
4.  runs every `.R` file in `R/figs/figs_composition/`; and
5.  runs the current scripts in `R/figs/tables_composition/`.

Composition scripts save their products as they are sourced locally, so this does not return an R object. Finished files appear under `figs_out` and `tables_out`.

## Want to recreate one output?

Source the shared setup and then the relevant composition script.

For example:

``` r
source("R/dependencies.R")
source("R/configs.R")
source("R/figs/helper_fxns/source_gt_helper.R")
source("R/figs/helper_fxns/mysave.R")

# Rebuild only manuscript Figure 3
source("R/figs/figs_composition/fig_3_panel.R")

# Or rebuild only Supplementary Table S1
source("R/figs/tables_composition/sup_table_1.R")
```

To change a figure or table, follow the `comp` script to the staging script(s) it sources. Shared manuscript appearance—fonts, palette, labels, method ordering, and related settings—belongs in `R/configs.R`; reusable export behavior belongs in `R/figs/helper_fxns/` or `R/stats/functions/`.

## Scope

-   `staging_retired/` is not part of the current manuscript.
-   `poster/` and `thesis_composition/` produce alternate presentation layouts and are not the manuscript source of truth.
-   The root training-setting CSV files document model configurations used in the reporting workflow; they are not raw image data.
-   Generated PDFs, PNGs, local configuration, and general `.rda` outputs are ignored by Git. The small `.Rda` objects already tracked in `R/stats/intermed_files/` support consistent dataset ordering and colors.
-   Several scripts in `R/stats/annotations/` preserve lab-specific filesystem paths. They document upstream analysis steps but are not in the manuscript build.
