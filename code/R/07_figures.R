# Step 7. Captions of the figures and the conceptual diagram. The result figures are drawn by py/figures.py from the tables of
# R/03_results.R (draw_all() in R/04_house.R); the title of each figure is written here and the unit, the limit and the source
# come from the result itself. Reads RES (R/03_results.R) and CONTEXT (R/02_load.R); writes outputs/framework_fig1.csv.

fig_titles <- c(
  F01 = "People served for an enteric infection per year, 2015-2024",
  F02 = "Hospital records with an enteric code: all diagnosis fields against the first field, by year",
  F03 = "People served for typhoid and paratyphoid fever in 2024 under three definitions",
  F04 = "Hospital records with typhoid and paratyphoid codes, by subcode and year",
  T11 = "Diagnosis groups among the people served in 2024",
  A01 = "People served for typhoid and paratyphoid fever per year, 2015-2024",
  A02 = "Contacts per year by care setting, 2015-2024",
  A03 = "Contacts for typhoid and paratyphoid fever by care setting, 2015-2024",
  A04 = "Contacts per person served, by year",
  A05 = "Diagnostic mix of hospital records, by year",
  A06 = "Contacts by care setting as an index of 2019",
  T12 = "Age composition within each diagnosis group, 2024",
  T13 = "Sex composition within each diagnosis group, 2024",
  T14 = "Membership segment within each diagnosis group, 2024",
  I01 = "Provinces of residence of the people served for typhoid and paratyphoid fever, 2024",
  I04 = "Inpatient contact among the people served for typhoid and paratyphoid fever, by province, 2024",
  B01 = "Diagnostic mix of primary-care records, by year",
  B02 = "Care levels used by the people served for an enteric infection in 2024",
  B03 = "Care levels used by the people served for typhoid and paratyphoid fever in 2024",
  B04 = "Hospital records with a recorded link to primary care, by diagnosis group",
  D05 = "Repeat contacts among the people served for typhoid and paratyphoid fever in 2024",
  I02 = "Inpatient contact among the people served for typhoid and paratyphoid fever, by age group, 2024",
  I03 = "Inpatient contact among the people served for typhoid and paratyphoid fever, by membership segment, 2024",
  C01 = "Inpatient records per year by diagnosis group",
  C02 = "Severity category of admissions for typhoid and paratyphoid fever, 2015-2024",
  C03 = "Severity category of enteric admissions, by year",
  C04 = "Ownership of the hospitals that recorded enteric care, 2015-2024",
  D01 = "Mean length of stay by diagnosis group, 2015-2024",
  D02 = "Mean length of stay for typhoid and paratyphoid fever, by year",
  D03 = "Length of stay in admissions for typhoid and paratyphoid fever, 2015-2024",
  D04 = "Interval since the preceding enteric discharge, admissions for typhoid and paratyphoid fever, 2015-2024",
  E01 = "Case fatality in hospital for typhoid and paratyphoid fever, by year",
  E02 = "Case fatality in hospital by diagnosis group, 2015-2024",
  E03 = "Case fatality in hospital for typhoid and paratyphoid fever, by age group, 2015-2024",
  E04 = "Case fatality in hospital for typhoid and paratyphoid fever, by severity category, 2015-2024",
  E05 = "Case fatality in hospital for typhoid and paratyphoid fever, by membership segment, 2015-2024",
  G01 = "Conditions recorded with typhoid and paratyphoid fever on hospital records, 2015-2024",
  G02 = "Conditions recorded on hospital records of typhoid and paratyphoid fever and of all enteric infections, 2015-2024",
  H01 = "Hospital payment for enteric infections, by year",
  H02 = "Hospital payment for typhoid and paratyphoid fever, by year",
  H03 = "Hospital payment by care setting, 2024",
  H04 = "Hospital payment by diagnosis group, 2024",
  H05 = "Mean payment per hospital record for typhoid and paratyphoid fever, by year",
  H06 = "Mean payment per hospital record for typhoid and paratyphoid fever, by care setting, 2024",
  H07 = "Change in hospital payment for typhoid and paratyphoid fever from 2019 to 2024: record volume and mean payment",
  Q01 = "Dispersion of the sample weights, by year",
  Q02 = "People served for typhoid and paratyphoid fever in 2024 under caps on the weights",
  Q03 = "Diagnosis shares in 2024 under caps on the weights",
  Q04 = "Agreement of the largest and the smallest weight of a person-year",
  Q05 = "Records with a missing characteristic, by year",
  Q06 = "Hospital records without a positive payment, by year",
  Q07 = "Years with a member file",
  I05 = "People served for typhoid and paratyphoid fever per 100,000 registered members, 2021-2024",
  Q08 = "Difference between the new and the earlier count of records"
)
stopifnot(setequal(names(fig_titles), names(RES)))

# caption of one figure: bold title, unit of the result, the limit that goes with it, link to the companion table, source
fig_caption <- function(id) {
  r <- RES[[id]]; ctx <- CONTEXT[[id]]
  sentence <- function(x) { x <- rd(x); if (!grepl("[.]$", x)) paste0(x, ".") else x }
  paste0("**", fig_titles[[id]], ".** ", sentence(r$unit), " ", sentence(r$limit), " Companion: @tbl-", id, ". Source: BPJS Kesehatan Sample Data, regular sample, ", ctx$period, ".")
}

# ---- Conceptual framework diagram: the pathway from exposure to a claim, what claims record at each step, what lies outside claims ----
f_framework <- function() {
  wrap <- function(x, w = 19) vapply(x, function(s) paste(strwrap(s, w), collapse = "\n"), "")
  step <- c("Exposure and infection", "Illness and care seeking", "Testing, diagnosis and admission", "A covered service is coded and paid")
  seen <- c("Not recorded: water, food, hygiene and flooding", "Membership segment, province; first contact in primary care or hospital",
            "Diagnosis code in up to five fields; level of care; severity category; stay", "Outcome at discharge; verified hospital amount; weight of the record")
  hyp  <- c("H7", "H1, H2", "H3, H6", "H4, H5")
  xmin <- 1 + (0:3) * 24.8; w <- 22.5
  top  <- data.frame(x0 = xmin, x1 = xmin + w, y0 = 46, y1 = 66, lab = wrap(step), tag = hyp)
  mid  <- data.frame(x0 = xmin, x1 = xmin + w, y0 = 16, y1 = 38, lab = wrap(seen, 24))
  out  <- data.frame(x0 = 1, x1 = 99, y0 = 1, y1 = 10,
    lab = "Outside claims: people who are ill but not served, care outside JKN, laboratory results, date of onset, deaths after discharge, household costs")
  utils::write.csv(rbind(data.frame(row = "pathway", label = step), data.frame(row = "recorded in claims", label = seen), data.frame(row = "outside claims", label = out$lab)),
                   file.path(OUT_DIR, "framework_fig1.csv"), row.names = FALSE)
  sz <- 3.5
  ggplot2::ggplot() +
    ggplot2::geom_rect(data = top, ggplot2::aes(xmin = x0, xmax = x1, ymin = y0, ymax = y1), fill = "white", colour = "black", linewidth = 0.5) +
    ggplot2::geom_text(data = top, ggplot2::aes(x = (x0 + x1) / 2, y = (y0 + y1) / 2, label = lab), size = sz, lineheight = 0.95, colour = "black") +
    ggplot2::geom_text(data = top, ggplot2::aes(x = (x0 + x1) / 2, y = 69.5, label = tag), size = sz, fontface = "bold", colour = ARC_INK) +
    ggplot2::geom_segment(data = top[-4, ], ggplot2::aes(x = x1, xend = x1 + 2.3, y = 56, yend = 56), colour = "black", linewidth = 0.5,
                          arrow = grid::arrow(length = grid::unit(2.2, "mm"), type = "closed")) +
    ggplot2::geom_segment(data = top, ggplot2::aes(x = (x0 + x1) / 2, xend = (x0 + x1) / 2, y = y0, yend = 38), colour = "black", linewidth = 0.4, linetype = "22") +
    ggplot2::geom_rect(data = mid, ggplot2::aes(xmin = x0, xmax = x1, ymin = y0, ymax = y1), fill = "white", colour = "black", linewidth = 0.5) +
    ggplot2::geom_text(data = mid, ggplot2::aes(x = (x0 + x1) / 2, y = (y0 + y1) / 2, label = lab), size = sz, lineheight = 0.95, colour = "black") +
    ggplot2::geom_rect(data = out, ggplot2::aes(xmin = x0, xmax = x1, ymin = y0, ymax = y1), fill = "white", colour = "black", linewidth = 0.5, linetype = "22") +
    ggplot2::geom_text(data = out, ggplot2::aes(x = (x0 + x1) / 2, y = (y0 + y1) / 2, label = vapply(lab, function(s) paste(strwrap(s, 105), collapse = "\n"), "")),
                       size = sz, lineheight = 0.95, colour = "black") +
    ggplot2::scale_x_continuous(limits = c(0, 100), expand = c(0, 0)) + ggplot2::scale_y_continuous(limits = c(0, 72), expand = c(0, 0)) +
    ggplot2::theme_void() + ggplot2::theme(plot.background = ggplot2::element_rect(fill = "white", colour = NA), plot.margin = ggplot2::margin(4, 4, 4, 4))
}
