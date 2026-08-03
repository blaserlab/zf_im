# zf_im

R package for generating figures and summary tables for the Zebrafish CHT Cell Counter project.

This repo is **figure-focused** (plotting + reporting). Model training/inference is in zf_cht_cell_counter_project.

## Data dependency

Figure  scripts use curated metadata loaded from:

- `zfcht.cellcounter.datapkg`

Example:

```r
library(zfcht.cellcounter.datapkg)
data("stardist_combined_train", package = "zfcht.cellcounter.datapkg")
```
