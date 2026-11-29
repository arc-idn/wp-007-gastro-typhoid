# Step 8. Companion workbook: one sheet per result with the numbers behind the exhibit, in the order of the paper, and an index.
# Reads RES (R/03_results.R); writes outputs/INF-F-01_Data_Tables.xlsx (and outputs/INDEX.csv, outputs/results.json).
write_workbook <- function() {
  index <- dplyr::bind_rows(lapply(RES, function(z) data.frame(ID = z$id, Title = z$title, Unit = z$unit, Table = paste0(z$id, ".csv"))))
  utils::write.csv(index, file.path(OUT_DIR, "INDEX.csv"), row.names = FALSE)
  jsonlite::write_json(lapply(RES, function(z) z[setdiff(names(z), "data")]), file.path(OUT_DIR, "results.json"), auto_unbox = TRUE, pretty = TRUE)
  writexl::write_xlsx(c(list(INDEX = index), lapply(RES, function(z) z$data)), file.path(OUT_DIR, "INF-F-01_Data_Tables.xlsx"))
  invisible(index)
}
