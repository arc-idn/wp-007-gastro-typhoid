# Step 1. Setup shared by the whole paper: packages, folders, options and the ARC chart and table style.
# Sourced first by report_gastro_typhoid_EN.qmd. All paths are relative to the analysis folder (Quarto runs the chunks of a document in
# the folder of the document). Reads R/arc_style.R; writes nothing except the empty output folders.

# ---- packages: stop with the install call if one is missing ----------------------------------------------------------
.pkgs <- c("dplyr", "tidyr", "tibble", "stringr", "ggplot2", "scales", "patchwork", "knitr", "jsonlite", "svglite", "writexl")
.miss <- .pkgs[!vapply(.pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(.miss)) stop("Install first: install.packages(c(", toString(dQuote(.miss, FALSE)), "))")
invisible(lapply(c("dplyr", "tidyr", "tibble", "stringr", "ggplot2", "scales", "patchwork"),
                 function(p) suppressPackageStartupMessages(library(p, character.only = TRUE))))

# ---- Python draws the result figures (py/figures.py); ARC_FIGURE_PYTHON names the interpreter -------------------------------
PY <- Sys.getenv("ARC_FIGURE_PYTHON", Sys.getenv("QUARTO_PYTHON", "python3"))
.ok <- system2(PY, c("-c", shQuote("import numpy, pandas, matplotlib")), stdout = FALSE, stderr = FALSE)
if (.ok != 0) stop("Python '", PY, "' lacks numpy, pandas or matplotlib: set ARC_FIGURE_PYTHON (see py/requirements.txt).")

# ---- options and folders ----------------------------------------------------------------------------------------------------
options(scipen = 999, OutDec = ".", knitr.kable.NA = "-")
OUT_DIR <- "outputs"                       # one csv per result (the numbers behind each exhibit), figures, workbook, register of numbers
dir.create(file.path(OUT_DIR, "figures"), recursive = TRUE, showWarnings = FALSE)

# ---- ARC house style: theme_arc() for charts, centre palette by name --------------------------------------------------------
source("R/arc_style.R")
arc_fig_width(8)
