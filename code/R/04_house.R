# Step 4. House look of the exhibits and the helpers that turn a result into a figure and a companion table of the paper.
# Centre palette (INF, teal) by name, chart theme for the framework diagram, disease names for the shorthand codes (rd), and the
# helpers fig_ex() (a figure with its caption), tab_ex() (a companion table with its caption) and tab() (a text table).
# Reads R/arc_style.R (through R/01_setup.R) and the results of R/03_results.R; writes nothing by itself.

TEAL <- arc_palette("INF", "lead"); TINT <- arc_palette("INF", "tint"); GOLD <- ARC_FIX[["gold"]]; RUST <- ARC_FIX[["rust"]]
SLATE <- "#81939F"; INK <- ARC_INK

# ---- Disease names in place of the shorthand codes (the same rules as py/reader_language.py, which names them in the figures) ----
rd <- function(s) {
  s <- as.character(s)
  s <- gsub("A01: typhoid(?: and |/)paratyphoid(?: codes)?(?:,? without laboratory confirmation)?[.;]?", "", s, perl = TRUE)
  s <- gsub("A09: unspecified gastroenteritis[.;]?", "", s, perl = TRUE)
  s <- gsub("A01-served (people|persons)", "\\1 served for typhoid and paratyphoid fever", s, perl = TRUE)
  s <- gsub("A01-(positive|priority)", "typhoid and paratyphoid fever", s, perl = TRUE)
  s <- gsub("A01-first group", "typhoid-first group", s, fixed = TRUE)
  s <- gsub("A01 includes typhoid and paratyphoid;", "Claims do not establish laboratory confirmation;", s, fixed = TRUE)
  s <- gsub("A01 includes typhoid and paratyphoid.", "Claims do not establish laboratory confirmation.", s, fixed = TRUE)
  s <- gsub("A01 (typhoid/paratyphoid)", "Typhoid and paratyphoid fever", s, fixed = TRUE)
  s <- gsub("enteric: A01-A09", "enteric: intestinal infections excluding cholera", s, fixed = TRUE)
  s <- gsub("A01-A09 overlap", "overlap with unspecified gastroenteritis", s, fixed = TRUE)
  s <- gsub("A01-A09", "enteric infections", s, fixed = TRUE)
  s <- gsub("A01.1-A01.4", "paratyphoid subcodes", s, fixed = TRUE)
  s <- gsub("A01.0", "typhoid-specific code", s, fixed = TRUE)
  s <- gsub("A02-A08: other specified enteric", "Other specified intestinal infections", s, fixed = TRUE)
  s <- gsub("A02-A08", "other specified intestinal infections", s, fixed = TRUE)
  s <- gsub("\\bA00\\b", "cholera", s, perl = TRUE)
  s <- gsub("\\bA09\\b(?!\\.csv)", "unspecified gastroenteritis", s, perl = TRUE)
  s <- gsub("\\bA01\\b(?!\\.csv)", "typhoid and paratyphoid fever", s, perl = TRUE)
  s <- gsub("typhoid/paratyphoid", "typhoid and paratyphoid fever", s, fixed = TRUE)
  s <- gsub("typhoid and paratyphoid fever: typhoid and paratyphoid fever", "Typhoid and paratyphoid fever", s, fixed = TRUE)
  s <- gsub("unspecified gastroenteritis: unspecified gastroenteritis", "Unspecified gastroenteritis", s, fixed = TRUE)
  s <- gsub("any-typhoid and paratyphoid fever", "typhoid and paratyphoid fever", s, fixed = TRUE)
  s <- gsub(" {2,}", " ", trimws(s))
  s <- gsub("^(.)", "\\U\\1", s, perl = TRUE)
  s
}
# category labels from the aggregate cells: en dashes would break the house rule, so they become hyphens
# plain words for the series names of the companion tables (the figures use the same words)
SERIES_WORDS <- c(any_a01 = "Any typhoid or paratyphoid code", a01_main = "Typhoid or paratyphoid code in the main fields", a010 = "Typhoid-specific code",
                  broad = "Any diagnosis field", first_field = "First diagnosis field", unknown_age = "Age unclassified", unknown_sex = "Sex unclassified",
                  unknown_segment = "Membership unclassified", unknown_province = "Province unclassified", missing_weight = "Weight missing")
relab <- function(x) { x <- gsub("[–—]", "-", x); hit <- tolower(x) %in% names(SERIES_WORDS); x[hit] <- SERIES_WORDS[tolower(x[hit])]; x }

# ---- Chart palette of the framework diagram -------------------------------------------------------------------------------
th <- function(b = 12) theme_arc(b)

# ---- One figure of the paper: the figure drawn by py/figures.py (outputs/figures/<id>.svg), inlined, in a cross-referenced box -------
# The caption is written in R/07_figures.R (title, then the unit, the limit and the source of the result).
draw_all <- function() {
  st <- system2(PY, c("py/figures.py", "--all"), stdout = FALSE)
  if (st != 0) stop("py/figures.py failed")
  invisible(TRUE)
}
fig_ex <- function(id) {
  f <- file.path(OUT_DIR, "figures", paste0(id, ".svg"))
  if (!file.exists(f)) stop("figure not drawn: ", id)
  s <- readLines(f, warn = FALSE, encoding = "UTF-8")
  st <- which(grepl("^<svg", s))[1]
  cat(sprintf("::: {#fig-%s}\n\n```{=html}\n<div class=\"research-figure\">\n%s\n</div>\n```\n\n%s\n\n:::\n\n", id, paste(s[st:length(s)], collapse = "\n"), fig_caption(id)))
}

# ---- Companion table of one result ------------------------------------------------------------------------------------------
person_ids <- c("F01", "F03", "T11", "T12", "T13", "T14", "A01", "B02", "B03", "D05", "I01", "I02", "I03", "I04", "I05", "Q01", "Q02", "Q03", "Q04", "Q07")
col_labels <- function(id) {
  labels <- colmap
  labels["n"] <- if (id %in% person_ids) "Observed people (n)" else "Observed records (n)"
  labels["weighted"] <- if (id %in% person_ids) "Weighted people" else "Weighted records"
  if (id == "Q07") { labels["n"] <- "Observed members (n)"; labels["weighted"] <- "Weighted members" }
  if (id == "D04") labels["n"] <- "Current inpatient records (n)"
  if (id == "A04") { labels["value"] <- "Weighted contacts per person"; labels["raw_ratio"] <- "Unweighted contacts per person" }
  if (id %in% c("F02", "F04")) labels["value"] <- "Observed hospital records (n)"
  labels["series"] <- if (id %in% c("T12", "T13", "T14", "B04", "C04")) "Diagnosis group" else "Series"
  labels
}
tab_ex <- function(id) {
  d <- RES[[id]]$data; labels <- col_labels(id); ctx <- CONTEXT[[id]]
  disp <- d
  disp[] <- lapply(disp, function(v) {
    if (is.character(v)) rd(relab(v)) else v })
  if (id == "I01") disp$label <- PROVINCE_NAMES$name_en[match(d$label, PROVINCE_NAMES$code)]
  na_text <- if (id %in% c("Q07", "I05")) "Unavailable" else "Withheld"
  align <- ifelse(vapply(d, is.numeric, logical(1)), "r", "l")
  disp[] <- lapply(disp, function(v) if (is.numeric(v)) ifelse(is.na(v), na_text, format(round(v, 3), big.mark = ",", trim = TRUE, scientific = FALSE)) else ifelse(is.na(v), na_text, v))
  if ("yr" %in% names(d)) disp[["yr"]] <- as.character(d$yr)
  if (id == "Q07") disp[["available"]] <- ifelse(d$available == 1, "Yes", "No")
  names(disp) <- ifelse(names(disp) %in% names(labels), labels[names(disp)], names(disp))
  names(disp) <- rd(names(disp))
  cat(sprintf("::: {#tbl-%s}\n\n%s\n\n**Numbers behind @fig-%s.** %s.\n\n:::\n\n", id,
              paste(knitr::kable(disp, format = "pipe", align = align, row.names = FALSE), collapse = "\n"), id, rd(RES[[id]]$title)))
  note <- paste0(rd(ctx$population), ".")
  if (nzchar(ctx$note)) note <- paste(note, rd(ctx$note))
  if (anyNA(d) && !id %in% c("Q07", "I05")) note <- paste(note, "Withheld cells come from source strata of fewer than 10 records and are not zero.")
  if (id %in% c("Q07", "I05")) note <- paste(note, "Unavailable means that the annual member file is absent; the cell is neither zero nor a withheld small cell.")
  cat(sprintf("*Note.* %s\n\n", note))
}

# ---- A text table of the paper: a knitr pipe table, numeric columns right-aligned ---------------------------------------------
tab <- function(x, align = NULL, ...) {
  x <- as.data.frame(x, check.names = FALSE)
  if (is.null(align)) align <- ifelse(vapply(x, is.numeric, logical(1)), "r", "l")
  knitr::kable(x, format = "pipe", align = align, ...)
}
