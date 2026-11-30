# Step 4. Setup shared by the whole paper: packages, folders, options and the ARC chart and table style. Sourced first by the paper
# (report_skin_disease.qmd). All paths are relative to the analysis folder (Quarto and RStudio run the chunks of a document in the folder of the
# document). Reads R/arc_style.R; writes nothing except the empty output folders.

# ---- packages: stop with the install call if one is missing ---------------------------------------------------------
.pkgs <- c("bit64", "lubridate", "svglite", "dplyr", "tidyr", "stringr", "forcats", "ggplot2", "scales", "patchwork", "ggrepel", "gt", "tibble", "data.table",
           "writexl", "knitr", "jsonlite", "sf", "rmapshaper")
.miss <- .pkgs[!vapply(.pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(.miss)) stop("Install first: install.packages(c(", toString(dQuote(.miss, FALSE)), "))")
# sf and rmapshaper are used through pkg:: in the province map (R/arc_map.R); the others are attached
invisible(lapply(setdiff(.pkgs, c("writexl", "knitr", "jsonlite", "sf", "rmapshaper")),
                 function(p) suppressPackageStartupMessages(library(p, character.only = TRUE))))

# ---- options and folders ------------------------------------------------------------------------------------------------
options(scipen = 999, OutDec = ".", knitr.kable.NA = "-")
LANG <- "EN"                                          # the file suffix of the companion workbook and of the province map
OUT_DIR <- "outputs"                                  # numbers behind every exhibit (csv), the workbook, the map and the register of numbers
dir.create(file.path(OUT_DIR, "tables"), recursive = TRUE, showWarnings = FALSE)
if (!dir.exists("data")) stop("Missing the folder data/ next to this file (see README.md).")

# ---- ARC house style: theme_arc() for charts, gt_arc() for tables, figures drawn at the width they are shown ----------------
source("R/arc_style.R")
arc_fig_width(8)
