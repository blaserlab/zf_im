# package installation ----------------------------------------------------

suppressPackageStartupMessages(library("conflicted"))
suppressPackageStartupMessages(library("blaseRtools"))
suppressPackageStartupMessages(library("blaseRtemplates"))
suppressPackageStartupMessages(library("blaseRdata"))
suppressPackageStartupMessages(library("tidyverse"))
suppressPackageStartupMessages(library("monocle3"))
suppressPackageStartupMessages(library("circlize"))
suppressPackageStartupMessages(library("ComplexHeatmap"))
suppressPackageStartupMessages(library("lazyData"))
suppressPackageStartupMessages(library("cowplot"))
suppressPackageStartupMessages(library("RColorBrewer"))
suppressPackageStartupMessages(library("ggrepel"))
suppressPackageStartupMessages(library("ggpubr"))
suppressPackageStartupMessages(library("ggtext"))
suppressPackageStartupMessages(library("fs"))
suppressPackageStartupMessages(library("gt"))
suppressPackageStartupMessages(library("patchwork"))

# load and attach packages ------------------------------------------------

library("blaseRtemplates")
library("blaseRtools")
library("conflicted")
library("tidyverse")
library("gert")

# load, install, and/or update the project data -----------------------------
project_data("~/network/X/Labs/Blaser/share/resources/datapkg/zfcht_ai_imaging_datapkg")
