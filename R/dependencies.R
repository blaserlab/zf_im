# package loading ----------------------------------------------------

suppressPackageStartupMessages(library("conflicted"))
suppressPackageStartupMessages(library("blaseRtools"))
suppressPackageStartupMessages(library("blaseRdata"))
suppressPackageStartupMessages(library("tidyverse"))
suppressPackageStartupMessages(library("monocle3"))
suppressPackageStartupMessages(library("circlize"))
suppressPackageStartupMessages(library("ComplexHeatmap"))
suppressPackageStartupMessages(library("cowplot"))
suppressPackageStartupMessages(library("RColorBrewer"))
suppressPackageStartupMessages(library("ggrepel"))
suppressPackageStartupMessages(library("ggpubr"))
suppressPackageStartupMessages(library("ggtext"))
suppressPackageStartupMessages(library("fs"))
suppressPackageStartupMessages(library("gt"))
suppressPackageStartupMessages(library("patchwork"))
suppressPackageStartupMessages(library("projectData"))
suppressPackageStartupMessages(library("SummarizedHeatmap"))
suppressPackageStartupMessages(library("dr4pl"))
suppressPackageStartupMessages(library("jsonlite"))


# conflicts ---------------------------------------------------------------
# resolve conflicting function names here

conflict_prefer("filter", "dplyr")
conflict_prefer("lag", "dplyr")
conflict_prefer("select", "dplyr")
conflict_prefer("rename", "dplyr")
conflict_prefer("filter", "dplyr")
conflict_prefer("count", "dplyr")
conflict_prefer("setdiff", "base")
conflict_prefer("intersect", "base")
conflict_prefer("first", "dplyr")
conflict_prefer("slice", "dplyr")
conflict_prefer("path", "fs")
conflicted::conflicts_prefer(cowplot::align_plots)


# install the data package -----------------------------
# blaseRtemplates::install_one_package("~/network/X/Labs/Blaser/share/resources/datapkg/zfcht_ai_imaging_datapkg/zfcht.cellcounter.datapkg_0.0.0.9040.tar.gz")

# get the latest cached version -----------------------
blaseRtemplates::install_one_package("zfcht.cellcounter.datapkg")

# alternatively install with ----------------------------
# pak::pak("<path/to/tarball>")

# attach data to your session -------------------------
data_attach("zfcht.cellcounter.datapkg", replace = TRUE)
data_collections()
