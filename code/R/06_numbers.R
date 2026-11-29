# Step 6. The register of every number quoted in the text. Each number is computed once, here, from the result tables (RES), the
# aggregate cells (D) and the provenance record (META), and registered with num(key, value, text); the text prints `r N$key$text`.
# Figures from other studies and from the World Bank are constants with their source on the same line. A key that is not registered
# stops the render. Reads RES, D, META (R/02_load.R, R/03_results.R); writes nothing (R/05_text_helpers.R writes the register).

r <- function(id) RES[[id]]$data
v <- function(d, ..., col) { f_ <- list(...); for (n in names(f_)) d <- d[d[[n]] == f_[[n]] & !is.na(d[[n]]), , drop = FALSE]; d[[col]] }
chg <- function(x) ifelse(x < 0, paste0(f(abs(x), 1), "% lower"), paste0(f(x, 1), "% higher"))
ch  <- function(a, b) 100 * (a / b - 1)
cnt <- function(x) f(x, 0)
each_named <- function(x, fn) invisible(lapply(names(x), function(k) fn(k, x[[k]])))   # loop over a named vector with its names
mon <- format(as.Date(substr(META$extracted_at, 1, 10)), "%d %B %Y"); mon <- sub("^0", "", mon)

# ---- other studies and sources (read 19 November 2026) ------------------------------------------------------------------------
num("gbd_cases", 14.3e6, "14.3 million");  num("gbd_cfr", 0.95, "0.95%")                          # GBD 2017 typhoid and paratyphoid
num("ochiai_inc", 180.3, "180.3");  num("ochiai_share", 57, "57%")                                 # DOMI study, Indonesia site; 273 of 475 isolates at 5 to 15 years
num("punjabi_cases", 296, "296");  num("punjabi_pop", 160261, "160,261");  num("punjabi_typhoid", 75, "75%")
num("punjabi_typhoid_inc", 140, "140")                                                             # 1.4 per 1,000 people a year = 140 per 100,000
num("mujiyanto_cases", 57468, "57,468")
num("antillon_sens", 0.59, "0.59 (95% confidence interval 0.54 to 0.64)")
num("nurm_conf", 16.6, "16.6%");  num("nurm_n", 301, "301")
num("march_cfr", 0.9, "0.9%");  num("march_comp", 26.3, "26.3%")
num("shakya_eff", 79.0, "79.0% (95% confidence interval 61.9 to 88.5)")
num("poulos_cost", 432, "432");  num("fatimah_reg", 95, "95%");  num("nugraheni_fall", 27.8, "27.8%")
num("wb_pop_2023", 281190067, "281.2 million");  num("wb_pop_2024", 283487931, "283.5 million")      # World Bank, SP.POP.TOTL

# ---- provenance ----------------------------------------------------------------------------------------------------------------------
num("extract_date", mon, mon)
num("rec_hosp", META$hospital_records, cnt(META$hospital_records));  num("rec_prim", META$primary_records, cnt(META$primary_records))
num("rec_all", META$all_records, cnt(META$all_records));  num("rec_persons", META$unique_persons, cnt(META$unique_persons))

# ---- F: people served per year, definition ---------------------------------------------------------------------------------------
F01 <- r("F01"); w <- function(y) v(F01, yr = y, col = "weighted")
for (y in c(2015, 2019, 2021, 2022, 2023, 2024)) num(paste0("f01_", y), w(y), mil(w(y)))
num("f01_fall", 100 * (1 - w(2021) / w(2019)), pct(100 * (1 - w(2021) / w(2019))))
num("f01_n_2019", v(F01, yr = 2019, col = "n"), cnt(v(F01, yr = 2019, col = "n")));  num("f01_n_2024", v(F01, yr = 2024, col = "n"), cnt(v(F01, yr = 2024, col = "n")))
F02 <- r("F02"); b24 <- v(F02, yr = 2024, series = "broad", col = "value"); f24 <- v(F02, yr = 2024, series = "first_field", col = "value")
num("f02_2024", b24, cnt(b24)); num("f02_first_2024", f24, cnt(f24)); num("f02_first_share", 100 * f24 / b24, pct(100 * f24 / b24))
sh <- sapply(2017:2024, function(y) 100 * v(F02, yr = y, series = "first_field", col = "value") / v(F02, yr = y, series = "broad", col = "value"))
num("f02_first_min", min(sh), pct(min(sh)));  num("f02_first_max", max(sh), pct(max(sh)))
F03 <- r("F03"); fa <- v(F03, label = "Any A01", col = "n"); fe <- v(F03, label = "Exclusive A01", col = "n"); fb <- v(F03, label = "A01 and A09", col = "n")
num("f03_any", fa, cnt(fa)); num("f03_excl", fe, cnt(fe)); num("f03_both", fb, cnt(fb))
num("f03_excl_share", 100 * fe / fa, pct(100 * fe / fa)); num("f03_both_share", 100 * fb / fa, pct(100 * fb / fa))
F04 <- r("F04"); g4 <- function(s, y) v(F04, yr = y, series = s, col = "value")
num("f04_any", g4("any_a01", 2024), cnt(g4("any_a01", 2024))); num("f04_a010", g4("a010", 2024), cnt(g4("a010", 2024)))
num("f04_para", g4("paratyphoid", 2024), cnt(g4("paratyphoid", 2024))); num("f04_main", g4("a01_main", 2024), cnt(g4("a01_main", 2024)))
num("f04_a010_share", 100 * g4("a010", 2024) / g4("any_a01", 2024), pct(100 * g4("a010", 2024) / g4("any_a01", 2024)))
num("f04_para_share", 100 * g4("paratyphoid", 2024) / g4("any_a01", 2024), pct(100 * g4("paratyphoid", 2024) / g4("any_a01", 2024)))
num("f04_main_share", 100 * g4("a01_main", 2024) / g4("any_a01", 2024), pct(100 * g4("a01_main", 2024) / g4("any_a01", 2024)))
pp <- 100 * sum(F04$value[F04$series == "paratyphoid"]) / sum(F04$value[F04$series == "any_a01"]); num("f04_para_pooled", pp, pct(pp))

# ---- A01 and T11 ---------------------------------------------------------------------------------------------------------------------------
A01 <- r("A01"); a <- function(y) v(A01, yr = y, col = "weighted")
for (y in c(2015, 2019, 2021, 2024)) num(paste0("a01_", y), a(y), mil(a(y)))
num("a01_vs2019", ch(a(2024), a(2019)), chg(ch(a(2024), a(2019))))
T11 <- r("T11")
each_named(c(a01 = "A01", a09 = "A09", a02 = "A02-A08"), function(.nm, g) { num(paste0("t11_", .nm), v(T11, label = g, col = "share"), pct(v(T11, label = g, col = "share")))
  num(paste0("t11_", .nm, "_raw"), v(T11, label = g, col = "raw_share"), pct(v(T11, label = g, col = "raw_share"))) })

# ---- A: contacts ----------------------------------------------------------------------------------------------------------------------------------
A02 <- r("A02"); a2 <- function(s, y) v(A02, yr = y, series = s, col = "weighted")
for (y in c(2019, 2021, 2024)) { num(paste0("a02_inp_", y), a2("Inpatient", y), cnt(a2("Inpatient", y))); num(paste0("a02_out_", y), a2("Outpatient", y), cnt(a2("Outpatient", y)))
  num(paste0("a02_pc_", y), a2("Primary care", y), cnt(a2("Primary care", y))) }
fl <- 100 * (1 - a2("Inpatient", 2020) / a2("Inpatient", 2019)); num("a02_inp_fall2020", fl, pct(fl))
A06 <- r("A06"); a6 <- function(s, y) v(A06, yr = y, series = s, col = "index")
for (y in c(2021, 2024)) { num(paste0("a06_inp_", y), a6("Inpatient", y), f(a6("Inpatient", y), 1)); num(paste0("a06_out_", y), a6("Outpatient", y), f(a6("Outpatient", y), 1))
  num(paste0("a06_pc_", y), a6("Primary care", y), f(a6("Primary care", y), 1)) }
A03 <- r("A03"); a3 <- function(s, y) v(A03, yr = y, series = s, col = "weighted")
for (y in c(2019, 2021, 2024)) { num(paste0("a03_inp_", y), a3("Inpatient", y), cnt(a3("Inpatient", y))); num(paste0("a03_out_", y), a3("Outpatient", y), cnt(a3("Outpatient", y)))
  num(paste0("a03_pc_", y), a3("Primary care", y), cnt(a3("Primary care", y))) }
each_named(c(inp = "Inpatient", out = "Outpatient", pc = "Primary care"), function(k, s) { cc <- ch(a3(s, 2024), a3(s, 2019)); num(paste0("a03_", k, "_vs"), cc, chg(cc)) })
num("a03_inp_pct", abs(ch(a3("Inpatient", 2024), a3("Inpatient", 2019))), pct(abs(ch(a3("Inpatient", 2024), a3("Inpatient", 2019)))))
A04 <- r("A04"); for (y in c(2015, 2017, 2024)) num(paste0("a04_", y), v(A04, yr = y, col = "value"), f(v(A04, yr = y, col = "value"), 2))
A05 <- r("A05"); a5 <- function(s, y, col) v(A05, yr = y, series = s, col = col)
for (y in c(2019, 2024)) { num(paste0("a05_a01_", y), a5("A01", y, "share"), pct(a5("A01", y, "share"))); num(paste0("a05_a09_", y), a5("A09", y, "share"), pct(a5("A09", y, "share")))
  num(paste0("a05_a01_w", y), a5("A01", y, "weighted"), cnt(a5("A01", y, "weighted"))); num(paste0("a05_a09_w", y), a5("A09", y, "weighted"), cnt(a5("A09", y, "weighted"))) }
num("a05_a01_vs", ch(a5("A01", 2024, "weighted"), a5("A01", 2019, "weighted")), chg(ch(a5("A01", 2024, "weighted"), a5("A01", 2019, "weighted"))))
num("a05_a09_vs", ch(a5("A09", 2024, "weighted"), a5("A09", 2019, "weighted")), chg(ch(a5("A09", 2024, "weighted"), a5("A09", 2019, "weighted"))))

# ---- T: who -----------------------------------------------------------------------------------------------------------------------------------------
T12 <- r("T12"); t12 <- function(g, l) v(T12, series = g, label = l, col = "share")
each_named(c("1859" = "18-59", "517" = "5-17", "60" = "60+", "14" = "1-4", "u1" = "<1"), function(.nm, l) num(paste0("t12_", .nm), t12("A01", l), pct(t12("A01", l))))
num("t12_a09_517", t12("A09", "5-17"), pct(t12("A09", "5-17"))); num("t12_a09_60", t12("A09", "60+"), pct(t12("A09", "60+")))
T13 <- r("T13"); each_named(c(a01 = "A01", a09 = "A09", a02 = "A02-A08"), function(.nm, g) num(paste0("t13_f_", .nm), v(T13, series = g, label = "Female", col = "share"), pct(v(T13, series = g, label = "Female", col = "share"))))
T14 <- r("T14"); t14 <- function(g, l) v(T14, series = g, label = l, col = "share")
each_named(c(sal = "Salaried", pbin = "PBI national", pbir = "PBI regional", self = "Self-paying", non = "Non-worker"), function(.nm, l) num(paste0("t14_", .nm), t14("A01", l), pct(t14("A01", l))))
num("t14_pbi", t14("A01", "PBI national") + t14("A01", "PBI regional"), pct(t14("A01", "PBI national") + t14("A01", "PBI regional")))
num("t14_a09_pbi", t14("A09", "PBI national") + t14("A09", "PBI regional"), pct(t14("A09", "PBI national") + t14("A09", "PBI regional"))); num("t14_a09_sal", t14("A09", "Salaried"), pct(t14("A09", "Salaried")))
I01 <- r("I01"); tot <- sum(I01$weighted); ps <- function(code) 100 * I01$weighted[I01$label == code] / tot
each_named(c(wj = "32", cj = "33", ej = "35", ns = "12", jkt = "31", aceh = "11"), function(.nm, k) num(paste0("i01_", .nm), ps(k), pct(ps(k))))
num("i01_java3", ps("32") + ps("33") + ps("35"), pct(ps("32") + ps("33") + ps("35")))
I04 <- r("I04"); ip <- function(n) v(I04, label = n, col = "inpatient_pct")
num("i04_ns", ip("North Sumatra"), pct(ip("North Sumatra"))); num("i04_aceh", ip("Aceh"), pct(ip("Aceh"))); num("i04_ej", ip("East Java"), pct(ip("East Java"))); num("i04_ntb", ip("West Nusa Tenggara"), pct(ip("West Nusa Tenggara")))
num("i04_ess_min", min(I04$ess), f(min(I04$ess), 1))

# ---- B: care levels ----------------------------------------------------------------------------------------------------------------------------------
B01 <- r("B01"); b1 <- function(s, y) v(B01, yr = y, series = s, col = "share")
num("b01_a09_2024", b1("A09", 2024), pct(b1("A09", 2024))); num("b01_a01_2024", b1("A01", 2024), pct(b1("A01", 2024))); num("b01_a02_2024", b1("A02-A08", 2024), pct(b1("A02-A08", 2024)))
num("b01_a01_2015", b1("A01", 2015), pct(b1("A01", 2015))); num("b01_a01_2023", b1("A01", 2023), pct(b1("A01", 2023)))
B02 <- r("B02"); b2 <- function(l) v(B02, label = l, col = "share")
num("b02_primary", b2("Primary only"), pct(b2("Primary only"))); num("b02_hosp_only", b2("Hospital only"), pct(b2("Hospital only"))); num("b02_both", b2("Both levels"), pct(b2("Both levels")))
num("b02_hosp", b2("Hospital only") + b2("Both levels"), pct(b2("Hospital only") + b2("Both levels")))
B03 <- r("B03"); b3 <- function(l) v(B03, label = l, col = "share")
num("b03_primary", b3("Primary only"), pct(b3("Primary only"))); num("b03_hosp_only", b3("Hospital only"), pct(b3("Hospital only"))); num("b03_both", b3("Both levels"), pct(b3("Both levels")))
num("b03_hosp", b3("Hospital only") + b3("Both levels"), pct(b3("Hospital only") + b3("Both levels")))
B04 <- r("B04"); b4 <- function(g) v(B04, series = g, label = "Link recorded", col = "share")
num("b04_a01", b4("A01"), pct(b4("A01"))); num("b04_a09", b4("A09"), pct(b4("A09"))); num("b04_a02", b4("A02-A08"), pct(b4("A02-A08")))
num("b04_a01_n", v(B04, series = "A01", label = "Link recorded", col = "n"), cnt(v(B04, series = "A01", label = "Link recorded", col = "n")))
num("b04_a01_tot", sum(B04$n[B04$series == "A01"]), cnt(sum(B04$n[B04$series == "A01"])))
D05 <- r("D05"); d5 <- function(l, col) v(D05, label = l, col = col)
num("d05_one", d5("1 contact", "person_share"), pct(d5("1 contact", "person_share"))); num("d05_one_c", d5("1 contact", "contact_share"), pct(d5("1 contact", "contact_share")))
num("d05_five", d5("5+ contacts", "person_share"), pct(d5("5+ contacts", "person_share"))); num("d05_five_c", d5("5+ contacts", "contact_share"), pct(d5("5+ contacts", "contact_share")))
pa <- D$people_age_band[D$people_age_band$group == "A01", ]
num("i02_all", 100 * sum(pa$inpatient_w) / sum(pa$weighted), pct(100 * sum(pa$inpatient_w) / sum(pa$weighted)))
I02 <- r("I02"); num("i02_14", v(I02, label = "1-4", col = "inpatient_pct"), pct(v(I02, label = "1-4", col = "inpatient_pct"))); num("i02_60", v(I02, label = "60+", col = "inpatient_pct"), pct(v(I02, label = "60+", col = "inpatient_pct")))
I03 <- r("I03"); each_named(c(non = "Non-worker", self = "Self-paying", pbir = "PBI regional", sal = "Salaried", pbin = "PBI national"), function(.nm, l) num(paste0("i03_", .nm), v(I03, label = l, col = "inpatient_pct"), pct(v(I03, label = l, col = "inpatient_pct"))))

# ---- C, D: admissions ---------------------------------------------------------------------------------------------------------------------------------
C01 <- r("C01"); c1 <- function(g, y) v(C01, yr = y, series = g, col = "weighted")
for (y in c(2019, 2024)) { num(paste0("c01_a01_", y), c1("A01", y), cnt(c1("A01", y))); num(paste0("c01_a09_", y), c1("A09", y), cnt(c1("A09", y))) }
num("c01_a01_vs", ch(c1("A01", 2024), c1("A01", 2019)), chg(ch(c1("A01", 2024), c1("A01", 2019)))); num("c01_a09_vs", ch(c1("A09", 2024), c1("A09", 2019)), chg(ch(c1("A09", 2024), c1("A09", 2019))))
num("c01_a01_n_2024", v(C01, yr = 2024, series = "A01", col = "n"), cnt(v(C01, yr = 2024, series = "A01", col = "n")))
C02 <- r("C02"); num("c02_n", sum(C02$n), cnt(sum(C02$n)))
num("c02_mild", v(C02, label = "Mild (I)", col = "share"), pct(v(C02, label = "Mild (I)", col = "share"))); num("c02_mod", v(C02, label = "Moderate (II)", col = "share"), pct(v(C02, label = "Moderate (II)", col = "share")))
num("c02_sev", v(C02, label = "Severe (III)", col = "share"), pct(v(C02, label = "Severe (III)", col = "share")))
C03 <- r("C03"); c3 <- function(s, y) v(C03, yr = y, series = s, col = "share")
num("c03_sev_2015", c3("Severe (III)", 2015), pct(c3("Severe (III)", 2015))); num("c03_sev_2024", c3("Severe (III)", 2024), pct(c3("Severe (III)", 2024)))
num("c03_mild_2015", c3("Mild (I)", 2015), pct(c3("Mild (I)", 2015))); num("c03_mild_2024", c3("Mild (I)", 2024), pct(c3("Mild (I)", 2024)))
C04 <- r("C04"); c4 <- function(g, l) v(C04, series = g, label = l, col = "share")
num("c04_priv", c4("A01", "Private"), pct(c4("A01", "Private"))); num("c04_pub", c4("A01", "Public"), pct(c4("A01", "Public"))); num("c04_a09_priv", c4("A09", "Private"), pct(c4("A09", "Private")))
D01 <- r("D01"); each_named(c(a01 = "A01", a02 = "A02-A08", a09 = "A09"), function(.nm, g) num(paste0("d01_", .nm), v(D01, label = g, col = "mean_days"), f(v(D01, label = g, col = "mean_days"), 2)))
D02 <- r("D02"); num("d02_2015", v(D02, yr = 2015, col = "mean_days"), f(v(D02, yr = 2015, col = "mean_days"), 2)); num("d02_2024", v(D02, yr = 2024, col = "mean_days"), f(v(D02, yr = 2024, col = "mean_days"), 2))
D03 <- r("D03"); d3 <- function(l) v(D03, label = l, col = "share")
num("d03_13", d3("1-3 days"), pct(d3("1-3 days"))); num("d03_47", d3("4-7 days"), pct(d3("4-7 days"))); num("d03_same", d3("Same day"), pct(d3("Same day")))
num("d03_814", d3("8-14 days"), pct(d3("8-14 days"))); num("d03_15", d3("15-365 days"), pct(d3("15-365 days")))
D04 <- r("D04"); tt <- sum(D04$n); d4 <- function(l) v(D04, label = l, col = "n")
num("d04_tot", tt, cnt(tt)); num("d04_none", d4("No previous dated discharge"), cnt(d4("No previous dated discharge"))); num("d04_none_share", 100 * d4("No previous dated discharge") / tt, pct(100 * d4("No previous dated discharge") / tt))
num("d04_over90", d4("Over 90 days"), cnt(d4("Over 90 days"))); num("d04_3190", d4("31-90 days"), cnt(d4("31-90 days"))); num("d04_030", d4("0-30 days"), cnt(d4("0-30 days")))
num("d04_030_share", 100 * d4("0-30 days") / tt, pct(100 * d4("0-30 days") / tt))

# ---- E, G: outcomes and conditions -------------------------------------------------------------------------------------------------------------------
E01 <- r("E01"); for (y in c(2015, 2017, 2021, 2024)) num(paste0("e01_", y), v(E01, yr = y, col = "cfr"), pct(v(E01, yr = y, col = "cfr"), 2))
num("e01_min", min(E01$cfr), pct(min(E01$cfr), 2)); num("e01_max", max(E01$cfr), pct(max(E01$cfr), 2)); num("e01_dmin", min(E01$deaths), cnt(min(E01$deaths))); num("e01_dmax", max(E01$deaths), cnt(max(E01$deaths)))
E02 <- r("E02")
each_named(c(a01 = "A01", a02 = "A02-A08", a09 = "A09"), function(k, g) { num(paste0("e02_", k), v(E02, label = g, col = "cfr"), pct(v(E02, label = g, col = "cfr"), 2))
  num(paste0("e02_", k, "_deaths"), v(E02, label = g, col = "deaths"), cnt(v(E02, label = g, col = "deaths"))); num(paste0("e02_", k, "_n"), v(E02, label = g, col = "n"), cnt(v(E02, label = g, col = "n"))) })
num("e02_a01_w", v(E02, label = "A01", col = "weighted_cfr"), pct(v(E02, label = "A01", col = "weighted_cfr"), 2))
E03 <- r("E03"); each_named(c("60" = "60+", "1859" = "18-59", "517" = "5-17", "14" = "1-4"), function(.nm, l) num(paste0("e03_", .nm), v(E03, label = l, col = "cfr"), pct(v(E03, label = l, col = "cfr"), 2)))
num("e03_60_deaths", v(E03, label = "60+", col = "deaths"), cnt(v(E03, label = "60+", col = "deaths"))); num("e03_60_n", v(E03, label = "60+", col = "n"), cnt(v(E03, label = "60+", col = "n")))
num("e03_u1_n", v(E03, label = "<1", col = "n"), cnt(v(E03, label = "<1", col = "n")))
E04 <- r("E04"); each_named(c(sev = "Severe (III)", mod = "Moderate (II)", mild = "Mild (I)"), function(.nm, l) num(paste0("e04_", .nm), v(E04, label = l, col = "cfr"), pct(v(E04, label = l, col = "cfr"), 2)))
num("e04_sev_deaths_share", 100 * v(E04, label = "Severe (III)", col = "deaths") / sum(E04$deaths), pct(100 * v(E04, label = "Severe (III)", col = "deaths") / sum(E04$deaths)))
E05 <- r("E05"); each_named(c(non = "Non-worker", pbin = "PBI national", self = "Self-paying", pbir = "PBI regional", sal = "Salaried"), function(.nm, l) num(paste0("e05_", .nm), v(E05, label = l, col = "cfr"), pct(v(E05, label = l, col = "cfr"), 2)))
G01 <- r("G01"); g1 <- function(l) v(G01, label = l, col = "pct")
num("g01_n", G01$a01_n[1], cnt(G01$a01_n[1])); num("g01_htn", g1("Hypertension (I10-I15)"), pct(g1("Hypertension (I10-I15)"), 2)); num("g01_dm", g1("Diabetes (E10-E14)"), pct(g1("Diabetes (E10-E14)"), 2))
num("g01_elec", g1("Electrolyte disorder (E87)"), pct(g1("Electrolyte disorder (E87)"), 2)); num("g01_dehyd", g1("Dehydration (E86)"), pct(g1("Dehydration (E86)"), 2))
stopifnot(all(G01$pct[!G01$label %in% c("Hypertension (I10-I15)", "Diabetes (E10-E14)", "Electrolyte disorder (E87)", "Dehydration (E86)")] < 0.4))
num("g01_below", 0.4, pct(0.4))
G02 <- r("G02"); gd <- v(G02, label = "Dehydration (E86)", series = "All enteric records", col = "pct")
num("g02_dehyd_all", gd, pct(gd, 2)); num("g02_dehyd_ratio", gd / g1("Dehydration (E86)"), f(gd / g1("Dehydration (E86)"), 1))

# ---- H: payment ------------------------------------------------------------------------------------------------------------------------------------------
H01 <- r("H01"); for (y in c(2015, 2019, 2021, 2024)) num(paste0("h01_", y), v(H01, yr = y, col = "trillion"), tril(v(H01, yr = y, col = "trillion")))
num("h01_vs2019", ch(v(H01, yr = 2024, col = "trillion"), v(H01, yr = 2019, col = "trillion")), chg(ch(v(H01, yr = 2024, col = "trillion"), v(H01, yr = 2019, col = "trillion"))))
H02 <- r("H02"); for (y in c(2019, 2021, 2024)) num(paste0("h02_", y), v(H02, yr = y, col = "trillion"), tril(v(H02, yr = y, col = "trillion")))
num("h02_vs2019", ch(v(H02, yr = 2024, col = "trillion"), v(H02, yr = 2019, col = "trillion")), chg(ch(v(H02, yr = 2024, col = "trillion"), v(H02, yr = 2019, col = "trillion"))))
H03 <- r("H03"); num("h03_inp", v(H03, label = "Inpatient", col = "share"), pct(v(H03, label = "Inpatient", col = "share"))); num("h03_out", v(H03, label = "Outpatient", col = "share"), pct(v(H03, label = "Outpatient", col = "share")))
num("h03_inp_tn", v(H03, label = "Inpatient", col = "trillion"), tril(v(H03, label = "Inpatient", col = "trillion"))); num("h03_out_tn", v(H03, label = "Outpatient", col = "trillion"), tril(v(H03, label = "Outpatient", col = "trillion")))
H04 <- r("H04"); each_named(c(a01 = "A01", a09 = "A09", a02 = "A02-A08"), function(.nm, g) num(paste0("h04_", .nm), v(H04, label = g, col = "share"), pct(v(H04, label = g, col = "share"))))
H05 <- r("H05"); for (y in c(2015, 2019, 2021, 2023, 2024)) num(paste0("h05_", y), v(H05, yr = y, col = "million"), mrp(v(H05, yr = y, col = "million")))
H06 <- r("H06"); num("h06_inp", v(H06, label = "Inpatient", col = "million"), mrp(v(H06, label = "Inpatient", col = "million"))); num("h06_out", v(H06, label = "Outpatient", col = "million"), mrp(v(H06, label = "Outpatient", col = "million")))
num("h06_ratio", v(H06, label = "Inpatient", col = "million") / v(H06, label = "Outpatient", col = "million"), f(v(H06, label = "Inpatient", col = "million") / v(H06, label = "Outpatient", col = "million"), 1))
H07 <- r("H07"); hv <- v(H07, label = "Record volume", col = "billion"); hp <- v(H07, label = "Mean payment", col = "billion")
num("h07_vol", hv, paste0(ifelse(hv < 0, "a fall of ", "a rise of "), bil(abs(hv)))); num("h07_pay", hp, paste0(ifelse(hp < 0, "a fall of ", "a rise of "), bil(abs(hp)))); num("h07_net", hv + hp, bil(hv + hp))

# ---- Q, I05: reliability --------------------------------------------------------------------------------------------------------------------------------
Q01 <- r("Q01"); q1 <- function(y, col) v(Q01, yr = y, col = col)
num("ess_2015", q1(2015, "ess_pct"), pct(q1(2015, "ess_pct"))); num("ess_2024", q1(2024, "ess_pct"), pct(q1(2024, "ess_pct"))); num("ess_min", min(Q01$ess_pct), pct(min(Q01$ess_pct)))
num("w_med_2015", q1(2015, "median_w"), f(q1(2015, "median_w"), 1)); num("w_med_2024", q1(2024, "median_w"), f(q1(2024, "median_w"), 1))
num("w_p99_2015", q1(2015, "p99_w"), cnt(q1(2015, "p99_w"))); num("w_p99_2024", q1(2024, "p99_w"), cnt(q1(2024, "p99_w"))); num("w_max_2019", q1(2019, "max_w"), cnt(q1(2019, "max_w")))
Q02 <- r("Q02"); num("q02_p99", v(Q02, label = "Cap at p99", col = "relative_pct"), pct(v(Q02, label = "Cap at p99", col = "relative_pct")))
num("q02_p95", v(Q02, label = "Cap at p95", col = "relative_pct"), pct(v(Q02, label = "Cap at p95", col = "relative_pct")))
num("q02_fall99", 100 - v(Q02, label = "Cap at p99", col = "relative_pct"), pct(100 - v(Q02, label = "Cap at p99", col = "relative_pct")))
Q03 <- r("Q03"); q3 <- function(l) v(Q03, label = l, series = "A01", col = "share")
num("q03_unc", q3("Uncapped"), pct(q3("Uncapped"))); num("q03_p99", q3("Cap at p99"), pct(q3("Cap at p99"))); num("q03_p95", q3("Cap at p95"), pct(q3("Cap at p95")))
Q05 <- r("Q05"); q22 <- v(Q05, yr = 2022, series = "unknown_age", col = "pct")
num("q05_2022", q22, pct(q22)); num("gap_2022", q22, pct(q22)); num("q05_2022_n", v(Q05, yr = 2022, series = "unknown_age", col = "missing"), cnt(v(Q05, yr = 2022, series = "unknown_age", col = "missing")))
num("q05_2022_tot", v(Q05, yr = 2022, series = "unknown_age", col = "n"), cnt(v(Q05, yr = 2022, series = "unknown_age", col = "n")))
mo <- max(Q05$pct[Q05$yr != 2022]); num("q05_other_max", mo, pct(mo, 2))
Q07 <- r("Q07"); num("member_2021", v(Q07, yr = 2021, col = "weighted"), mil(v(Q07, yr = 2021, col = "weighted"), 1)); num("member_2024", v(Q07, yr = 2024, col = "weighted"), mil(v(Q07, yr = 2024, col = "weighted"), 1))
I05 <- r("I05"); for (y in 2021:2024) num(paste0("i05_", y), v(I05, yr = y, col = "rate_per_100k"), f(v(I05, yr = y, col = "rate_per_100k"), 1))
num("i05_rise", ch(v(I05, yr = 2024, col = "rate_per_100k"), v(I05, yr = 2021, col = "rate_per_100k")), pct(ch(v(I05, yr = 2024, col = "rate_per_100k"), v(I05, yr = 2021, col = "rate_per_100k"))))
rr <- v(I05, yr = 2024, col = "rate_per_100k") / N$punjabi_typhoid_inc$value; num("rate_ratio", rr, f(rr, 1))
num("recon_cells", nrow(r("Q08")), as.character(nrow(r("Q08")))); stopifnot(all(r("Q08")$change == 0))
