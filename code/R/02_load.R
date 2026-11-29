# Step 2. Load the aggregate cells of the analysis (data/*.csv), the display text of each result and the province names.
# The cells are the frozen output of R/00_extract.R (the database step, run once by an authorised person, never by the render).
# Reads data/*.csv, data/provenance.json, data/display-context.json, data/reference/province-names.csv; writes nothing.
if (!dir.exists("data")) stop("The folder data/ is missing: render from inside the project folder.")
.files <- list.files("data", pattern = "[.]csv$", full.names = TRUE)
D <- setNames(lapply(.files, read.csv, check.names = FALSE), sub("[.]csv$", "", basename(.files)))
META <- jsonlite::fromJSON("data/provenance.json")
CONTEXT <- jsonlite::fromJSON("data/display-context.json", simplifyVector = FALSE)
PROVINCE_NAMES <- read.csv("data/reference/province-names.csv", colClasses = c("character", "character", "character"))
stopifnot(identical(as.integer(sort(unique(D$annual_claims$yr))), 2015:2024))     # the window of the analysis
