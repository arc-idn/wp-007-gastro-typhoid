# Step 3. Every result of the analysis as a table: one block of R for each result, taken from the aggregate cells in D.
# A block builds the table d of one result and registers it with res(): the table goes to outputs/<id>.csv and the drawing
# instructions to outputs/<id>.figure.json (read by py/figures.py). Withheld cells (source strata of fewer than 10 records)
# stay NA and are never read as zero. Reads D (R/02_load.R); writes outputs/<id>.csv and outputs/<id>.figure.json.
fmt0 <- function(x) format(round(x), big.mark = ",", scientific = FALSE, trim = TRUE)
RES <- list()
# column names that a result table may keep, with the heading shown in the companion table
colmap <- c(national_share='Share of national served population (%)',raw_inpatient_pct='Unweighted inpatient-contact fraction (%)',inpatient_w='Weighted people with inpatient contact',missing='Missing or unclassified records',yr='Year',label='Category',series='Series',n='Observed records or persons',weighted='Weighted count',share='Share (%)',pct='Percentage',value='Value',mean_days='Mean days',cfr='Unweighted fatality (%)',weighted_cfr='Weighted fatality (%)',trillion='IDR trillion',million='IDR million',billion='IDR billion',raw_billion='Raw IDR billion',raw_share='Raw share (%)',events_a01='A01 co-code records',a01_n='A01 hospital records',deaths='Death-coded records',inpatient_pct='Inpatient contact (%)',inpatient_n='Persons with inpatient contact',person_share='Person share (%)',contact_share='Contact share (%)',relative_pct='Relative to uncapped (%)',ess='Kish effective size',ess_pct='Kish size / observed (%)',available='Denominator available',a01_weighted='Weighted typhoid/paratyphoid-served people',member_weighted='Weighted registered members',rate_per_100k='Recorded served people per 100,000 members',change='New minus previous count',discordant='Discordant weights',discordant_pct='Discordant weights (%)',weighted_min='Minimum-weight count',median_w='Median weight',p99_w='99th percentile weight',max_w='Maximum weight',old_raw='Previous count',new_raw='Current count',los_n='Valid stays',valid_stays='Valid stays',positive_cost='Positive payment',missing_cost='Missing payment',zero_cost='Zero payment',negative_cost='Negative payment',raw_ratio='Raw contacts/person',raw_mean_million='Raw mean IDR million',index='Index (2019=100)')
res <- function(id, d, title, unit, y, kind, x = "label", series = NULL, finding = "", limit = "", mark = "") {
  keep <- unique(c(x, series, intersect(names(d), names(colmap)), y))
  if (id != "I04") keep <- setdiff(keep, "inpatient_w")
  d <- as.data.frame(d[, keep, drop = FALSE])
  write.csv(d, file.path(OUT_DIR, paste0(id, ".csv")), row.names = FALSE, na = "")
  spec <- list(id = id, title = title, unit = unit, y = y, x = x, kind = kind, series = series, finding = finding, limit = limit, mark = mark)
  jsonlite::write_json(spec, file.path(OUT_DIR, paste0(id, ".figure.json")), auto_unbox = TRUE)
  RES[[id]] <<- c(spec, list(data = d))
  invisible(d)
}
fmt <- fmt0

# ---- result-f01 ----
d <- D$annual_people |> group_by(yr) |> summarise(n=sum(n),weighted=sum(weighted),.groups='drop')
finding <- sprintf('The 2024 enteric-coded served population is %.2f million weighted persons, from %s observed persons.',tail(d$weighted,1)/1e6,fmt(tail(d$n,1)))
res("F01",d,"Cohort size by year","Persons served within each year; PSTV15 weighted","weighted","line",x="yr",series=NULL,finding=finding,limit="Annual served populations are not community incidence.",mark='One contribution per person-year')

# ---- result-f02 ----
d <- D$annual_diagnosis |> mutate(broad=n,first_field=firstfield_enteric) |> select(yr,broad,first_field) |> pivot_longer(-yr,names_to='series',values_to='value')
finding <- 'Diagnosis-field completeness changes the number of hospital records that a narrow definition retains.'
res("F02",d,"Hospital diagnosis fields","Hospital records; unweighted; 2015-2024","value","line",x="yr",series="series",finding=finding,limit="Broader diagnosis capture does not establish causal cost attribution.",mark='Union across recorded diagnosis fields')

# ---- result-f03 ----
d <- D$definition_people |> transmute(`Any A01`=a01_any,`Exclusive A01`=a01_exclusive,`A01 and A09`=a01_a09) |> pivot_longer(everything(),names_to='label',values_to='n')
finding <- sprintf('Excluding people with another enteric code retains %.1f%% of the any-A01 population in 2024.',100*d$n[2]/d$n[1])
res("F03",d,"A01 definition sensitivity","Persons served in 2024; unweighted; definitions overlap","n","bar",x="label",series=NULL,finding=finding,limit="Exclusive A01 is a sensitivity definition, not laboratory confirmation.",mark=sprintf('Exclusive definition retains %.1f%%',100*d$n[2]/d$n[1]))

# ---- result-f04 ----
d <- D$annual_diagnosis |> select(yr,any_a01,a01_main,a010,paratyphoid) |> pivot_longer(-yr,names_to='series',values_to='value')
finding <- 'A01, A01.0 and paratyphoid subcodes define different recorded service populations.'
res("F04",d,"Hospital A01 subcodes","Hospital records; unweighted; overlapping A01 flags","value","line",x="yr",series="series",finding=finding,limit="A01 includes paratyphoid; vaccine benefit cannot be assigned to the entire group.",mark='Subcodes overlap within a record')

# ---- result-t11 ----
d <- D$annual_people |> filter(yr==2024) |> mutate(label=group,share=100*weighted/sum(weighted),raw_share=100*n/sum(n)) |> select(label,n,weighted,share,raw_share)
finding <- sprintf('A01 accounts for %.1f%% of the weighted enteric-coded population served in 2024.',d$share[d$label=='A01'])
res("T11",d,"Diagnostic composition in 2024","Persons served in 2024; weighted percentage of all enteric-coded people","share","bar",x="label",series=NULL,finding=finding,limit="The denominator is served enteric-coded people, not the general population.",mark='Mutually exclusive A01-first groups')

# ---- result-t12 ----
d <- D$people_age_band |> group_by(group) |> mutate(share=100*weighted/sum(weighted)) |> ungroup() |> transmute(label=age_band,series=group,n,weighted,share)
finding <- 'Age composition is compared within each diagnostic group, with unknown age retained.'
res("T12",d,"Age composition by diagnosis","Persons served in 2024; percentage within diagnosis group","share","groupbar",x="label",series="series",finding=finding,limit="Age composition cannot establish age-specific disease risk.",mark='Within-diagnosis denominator')

# ---- result-t13 ----
d <- D$people_sex_label |> group_by(group) |> mutate(share=100*weighted/sum(weighted)) |> ungroup() |> transmute(label=sex_label,series=group,n,weighted,share)
finding <- 'Recorded sex composition is evaluated separately for A01, A09 and other enteric-coded people.'
res("T13",d,"Sex composition by diagnosis","Persons served in 2024; percentage within diagnosis group","share","groupbar",x="label",series="series",finding=finding,limit="Composition differences are descriptive and unadjusted.",mark='Unknown sex remains in denominator')

# ---- result-t14 ----
d <- D$people_segment |> left_join(D$annual_people |> filter(yr==2024) |> select(group,total_weight=weighted),by='group') |> mutate(share=100*weighted/total_weight) |> transmute(label=segment,series=group,n,weighted,share)
finding <- 'Subsidised and other membership categories contribute different shares of the served diagnostic populations.'
res("T14",d,"Membership composition by diagnosis","Persons served in 2024; percentage within diagnosis group","share","groupbar",x="label",series="series",finding=finding,limit="Insurance category is not a household wealth rank.",mark='Administrative category, not income')

# ---- result-a01 ----
d <- D$annual_people |> filter(group=='A01') |> select(yr,n,weighted,weighted_min)
finding <- sprintf('The weighted A01 served count changes by %.1f%% between 2015 and 2024.',100*(tail(d$weighted,1)/d$weighted[1]-1))
res("A01",d,"Annual A01 served population","Persons with any A01 record within each year; weighted","weighted","line",x="yr",series=NULL,finding=finding,limit="Changes in served counts combine utilisation, coding and population coverage.",mark=sprintf('2015 to 2024: %+.1f%%',100*(tail(d$weighted,1)/d$weighted[1]-1)))

# ---- result-a02 ----
d <- D$annual_claims |> group_by(yr,setting) |> summarise(n=sum(n),weighted=sum(weighted),.groups='drop') |> rename(series=setting)
finding <- 'Primary-care contacts, hospital outpatient records and inpatient records are shown on the same annual basis.'
res("A02",d,"Annual contacts by setting","Claim records within year and setting; PSTV15 weighted","weighted","line",x="yr",series="series",finding=finding,limit="Record counts are not necessarily independent clinical episodes.",mark='Contact unit differs by setting')

# ---- result-a03 ----
d <- D$annual_claims |> filter(group=='A01') |> transmute(yr,series=setting,n,weighted)
finding <- 'A01-coded utilisation is separated into primary, outpatient and inpatient settings throughout 2015-2024.'
res("A03",d,"A01 contacts by setting","A01-priority claim records within year; weighted","weighted","line",x="yr",series="series",finding=finding,limit="Setting volumes do not establish transitions between care levels.",mark='A01 at either level is retained')

# ---- result-a04 ----
d <- D$annual_claims |> group_by(yr) |> summarise(claims=sum(weighted),raw_claims=sum(n),.groups='drop') |> left_join(D$annual_people |> group_by(yr) |> summarise(persons=sum(weighted),n=sum(n),.groups='drop'),by='yr') |> mutate(value=claims/persons,raw_ratio=raw_claims/n)
finding <- sprintf('There are %.2f weighted contacts per served person in 2024.',tail(d$value,1))
res("A04",d,"Contacts per served person","Weighted contacts divided by weighted persons served within year","value","line",x="yr",series=NULL,finding=finding,limit="The weighted ratio is not a person-level average or recurrence rate.",mark='Records / served persons in the same year')

# ---- result-a05 ----
d <- D$annual_claims |> filter(setting!='Primary care') |> group_by(yr,group) |> summarise(n=sum(n),weighted=sum(weighted),.groups='drop') |> group_by(yr) |> mutate(share=100*weighted/sum(weighted)) |> ungroup() |> rename(series=group)
finding <- 'The annual hospital mix distinguishes A01 from nonspecific A09 and other specified enteric codes.'
res("A05",d,"Hospital diagnostic mix by year","Hospital claim records; weighted percentage within year","share","line",x="yr",series="series",finding=finding,limit="A09 frequency does not prove over-coding.",mark='Shares depend on the other diagnoses too')

# ---- result-a06 ----
d <- D$annual_claims |> group_by(yr,setting) |> summarise(weighted=sum(weighted),n=sum(n),.groups='drop') |> group_by(setting) |> mutate(index=100*weighted/weighted[yr==2019]) |> ungroup() |> rename(series=setting)
finding <- 'Indexing each setting to 2019 distinguishes pandemic-period contraction from subsequent recorded recovery.'
res("A06",d,"Pandemic-period utilisation contrast","Weighted claim records; 2019=100 within each setting","index","line",x="yr",series="series",finding=finding,limit="The contrast is descriptive; no pandemic causal effect is estimated.",mark='Each setting has its own 2019 baseline')

# ---- result-b01 ----
d <- D$annual_claims |> filter(setting=='Primary care') |> group_by(yr) |> mutate(share=100*weighted/sum(weighted)) |> ungroup() |> rename(series=group)
finding <- 'The primary-care diagnostic mix is estimated independently of the hospital case mix.'
res("B01",d,"Primary-care diagnostic mix","Primary-care records; weighted percentage within year","share","line",x="yr",series="series",finding=finding,limit="Primary and hospital populations are clinically selected in different ways.",mark='Same grouping; different care populations')

# ---- result-b02 ----
d <- D$people_pathway |> group_by(pathway) |> summarise(n=sum(n),weighted=sum(weighted),.groups='drop') |> mutate(share=100*weighted/sum(weighted)) |> rename(label=pathway)
finding <- sprintf('%.1f%% of the weighted 2024 served population appears at both care levels.',d$share[d$label=='Both levels'])
res("B02",d,"Care-level overlap in 2024","Persons served in 2024; weighted percentage; same-year contacts","share","bar",x="label",series=NULL,finding=finding,limit="Same-year overlap does not show order or referral completion.",mark='Both levels means co-observation, not sequence')

# ---- result-b03 ----
d <- D$people_pathway |> filter(group=='A01') |> mutate(share=100*weighted/sum(weighted)) |> rename(label=pathway)
finding <- 'The A01 served population includes primary-only, hospital-only and jointly observed care patterns.'
res("B03",d,"A01 care-level overlap","Persons with any A01 record in 2024; weighted percentage","share","bar",x="label",series=NULL,finding=finding,limit="Person-based A01 grouping can include contacts coded to another enteric condition.",mark='Any A01 assigns the person to A01')

# ---- result-b04 ----
d <- D$hospital_referral |> group_by(group) |> mutate(share=100*n/sum(n)) |> ungroup() |> mutate(label=ifelse(linked_primary==1,'Link recorded','No recorded link')) |> rename(series=group)
finding <- 'A populated primary-care linkage field describes record linkage, rather than referral compliance.'
res("B04",d,"Recorded hospital linkage to primary care","Hospital claim records, 2015-2024; unweighted percentage within diagnosis","share","groupbar",x="label",series="series",finding=finding,limit="An empty linkage field cannot establish bypass or noncompliance.",mark='Theme-specific hospital denominator')

# ---- result-c01 ----
d <- D$annual_inpatient |> transmute(yr,series=group,n,weighted)
finding <- 'The inpatient trajectory separates A01-coded records from A09 and other enteric diagnoses.'
res("C01",d,"Annual inpatient utilisation by diagnosis","Inpatient claim records within year; PSTV15 weighted","weighted","line",x="yr",series="series",finding=finding,limit="An inpatient record is associated with the code, not necessarily caused by it.",mark='Enteric-positive inpatient records')

# ---- result-c02 ----
d <- D$hospital_severity |> filter(group=='A01') |> mutate(share=100*n/sum(n)) |> rename(label=severity_label)
finding <- sprintf('Severe category III comprises %.1f%% of A01-positive inpatient records.',d$share[d$label=='Severe (III)'])
res("C02",d,"Severity distribution in A01 admissions","A01-positive inpatient records, 2015-2024; unweighted percentage","share","bar",x="label",series=NULL,finding=finding,limit="Reimbursement severity is not a clinical severity score.",mark='FKL23: 2=I, 3=II, 4=III')

# ---- result-c03 ----
d <- D$annual_severity |> filter(severity_label!='Other or missing') |> group_by(yr) |> mutate(share=100*n/sum(n)) |> ungroup() |> rename(series=severity_label)
finding <- 'The severity series uses a stable 2/3/4 mapping and excludes other or missing severity from its denominator.'
res("C03",d,"Severity composition over time","Inpatient records with severity I-III; percentage within year","share","line",x="yr",series="series",finding=finding,limit="Known-severity composition is conditional on a recorded category.",mark='Known inpatient severity only')

# ---- result-c04 ----
d <- D$hospital_owner |> left_join(D$annual_claims |> filter(setting!='Primary care') |> group_by(group) |> summarise(total_n=sum(n),.groups='drop'),by='group') |> mutate(share=100*n/total_n) |> transmute(label=owner,series=group,n,share)
finding <- 'Public and private facilities contribute different portions of the enteric-coded hospital record set.'
res("C04",d,"Hospital ownership mix","Hospital claim records, 2015-2024; unweighted percentage within diagnosis","share","groupbar",x="label",series="series",finding=finding,limit="Ownership comparisons are unadjusted and mix inpatient and outpatient records.",mark='Hospital activity, not provider performance')

# ---- result-d01 ----
d <- D$annual_inpatient |> group_by(group) |> summarise(n=sum(n),valid_stays=sum(los_n),days=sum(los_sum),.groups='drop') |> mutate(mean_days=days/valid_stays) |> rename(label=group)
finding <- 'Mean stay is calculated from discharge minus admission dates within each diagnostic group.'
res("D01",d,"Mean stay by enteric diagnosis","Inpatient records with valid stays, 2015-2024; unweighted days","mean_days","bar",x="label",series=NULL,finding=finding,limit="Date-based stays are record-level durations, not validated illness episodes.",mark='Same-day stays contribute zero days')

# ---- result-d02 ----
d <- D$annual_inpatient |> filter(group=='A01') |> mutate(mean_days=los_sum/los_n) |> select(yr,n,los_n,mean_days)
finding <- sprintf('Mean A01 inpatient stay is %.2f days in 2024.',tail(d$mean_days,1))
res("D02",d,"Annual A01 mean length of stay","A01-positive inpatient records with valid stays; unweighted days","mean_days","line",x="yr",series=NULL,finding=finding,limit="A change in stay duration does not establish a treatment effect.",mark='Valid dated A01 records')

# ---- result-d03 ----
d <- D$los_distribution |> filter(group=='A01') |> mutate(share=100*n/sum(n)) |> rename(label=los_band)
finding <- 'The observed A01 distribution contains same-day stays and four duration bands up to 365 days.'
res("D03",d,"A01 duration distribution","A01-positive inpatient records, 2015-2024; unweighted percentage","share","bar",x="label",series=NULL,finding=finding,limit="Withheld small cells cannot be redistributed to visible duration bands.",mark='Five observed duration bands; no invalid or unknown band')

# ---- result-d04 ----
d <- D$readmission_intervals |> filter(group=='A01') |> rename(label=interval) |> select(label,n,weighted)
finding <- 'Intervals refer to the preceding dated enteric discharge, with first observations and overlaps retained.'
res("D04",d,"Intervals between enteric admissions","Current A01-positive inpatient records, 2015-2024; unweighted intervals","n","bar",x="label",series=NULL,finding=finding,limit="Close intervals are not an all-cause 30-day readmission probability.",mark='Current A01; prior enteric-coded discharge')

# ---- result-d05 ----
d <- D$repeat_2024 |> filter(group=='A01') |> mutate(person_share=100*n/sum(n),contact_share=100*visits/sum(visits)) |> rename(label=band)
finding <- 'Contact concentration is described across annual contact-frequency bands.'
res("D05",d,"Repeat contacts among A01-served people","A01-served people and their enteric contact records in 2024; unweighted shares","contact_share","bar",x="label",series=NULL,finding=finding,limit="Repeated contacts do not establish recurrent infection.",mark='Contact share compared with person share')

# ---- result-e01 ----
d <- D$annual_inpatient |> filter(group=='A01') |> mutate(cfr=100*deaths/n,weighted_cfr=100*weighted_deaths/weighted) |> select(yr,n,deaths,cfr,weighted_cfr)
finding <- sprintf('The recorded A01 inpatient case-fatality proportion in 2024 is %.2f%%.',tail(d$cfr,1))
res("E01",d,"A01 annual case-fatality proportion","A01-positive inpatient records; unweighted in-hospital death percentage","cfr","line",x="yr",series=NULL,finding=finding,limit="Conditional hospital fatality is not mortality among all infected people.",mark='Deaths / A01-positive inpatient records')

# ---- result-e02 ----
d <- D$annual_inpatient |> group_by(group) |> summarise(n=sum(n),deaths=sum(deaths),weighted=sum(weighted),weighted_deaths=sum(weighted_deaths),.groups='drop') |> mutate(cfr=100*deaths/n,weighted_cfr=100*weighted_deaths/weighted) |> rename(label=group)
finding <- 'Pooled inpatient fatality differs between A01, A09 and other enteric-coded record groups.'
res("E02",d,"Fatality by diagnostic group","Inpatient records, 2015-2024; unweighted death percentage","cfr","bar",x="label",series=NULL,finding=finding,limit="Pooled group contrasts are unadjusted and can reflect case mix.",mark='Different conditional inpatient populations')

# ---- result-e03 ----
d <- D$hospital_age |> filter(group=='A01') |> mutate(cfr=100*deaths/n) |> transmute(label=age_band,n,deaths,cfr)
finding <- 'A01 inpatient fatality is evaluated within age groups rather than inferred from the age composition of all patients.'
res("E03",d,"A01 fatality by age","A01-positive inpatient records, 2015-2024; unweighted death percentage","cfr","bar",x="label",series=NULL,finding=finding,limit="Sparse events and differing case mix limit age comparisons.",mark='Age-specific inpatient denominators')

# ---- result-e04 ----
d <- D$hospital_severity |> filter(group=='A01') |> mutate(cfr=100*deaths/n) |> transmute(label=severity_label,n,deaths,cfr)
finding <- 'Recorded outcome differences are assessed using the corrected inpatient severity categories.'
res("E04",d,"A01 fatality by severity category","A01-positive inpatient records, 2015-2024; unweighted death percentage","cfr","bar",x="label",series=NULL,finding=finding,limit="Severity and outcome are jointly recorded; the gradient is not causal.",mark='Reimbursement categories, not clinical severity')

# ---- result-e05 ----
d <- D$hospital_segment |> filter(group=='A01') |> mutate(cfr=100*deaths/n) |> transmute(label=segment,n,deaths,cfr)
finding <- 'Membership-specific inpatient outcomes are reported as unadjusted conditional proportions.'
res("E05",d,"A01 fatality by membership","A01-positive inpatient records, 2015-2024; unweighted death percentage","cfr","bar",x="label",series=NULL,finding=finding,limit="Conditional membership contrasts are not population mortality inequalities.",mark='Hospital selection precedes this comparison')

# ---- result-g01 ----
d <- D$co_codes |> mutate(pct=100*events_a01/a01_n) |> transmute(label,a01_n,events_a01,pct)
finding <- 'Co-recorded dehydration, chronic conditions and complication-related codes describe associated hospital-record complexity.'
res("G01",d,"Co-recorded conditions in A01 hospital care","A01-positive hospital records, 2015-2024; unweighted co-code percentage","pct","bar",x="label",series=NULL,finding=finding,limit="A co-code is not a confirmed complication attributable to typhoid.",mark='Conditions recorded on the same hospital record')

# ---- result-g02 ----
d <- D$co_codes |> transmute(label,`A01 records`=100*events_a01/a01_n,`All enteric records`=100*events_all/n) |> pivot_longer(-label,names_to='series',values_to='pct')
finding <- 'A01-positive records are compared with the broader enteric-coded hospital record set, which includes A01.'
res("G02",d,"Co-code proportions across hospital populations","Hospital records, 2015-2024; unweighted percentages in nested populations","pct","groupbar",x="label",series="series",finding=finding,limit="A01 is a subset of all enteric records; the comparison groups overlap.",mark='Nested populations; no independent-group test')

# ---- result-h01 ----
d <- D$annual_claims |> filter(setting!='Primary care') |> group_by(yr) |> summarise(n=sum(n),weighted_cost=sum(weighted_cost),raw_cost=sum(raw_cost),.groups='drop') |> mutate(trillion=weighted_cost/1e12,raw_billion=raw_cost/1e9)
finding <- sprintf('Enteric-associated hospital expenditure is IDR %.2f trillion in 2024.',tail(d$trillion,1))
res("H01",d,"Annual enteric-associated hospital expenditure","Hospital claim records; annual weighted FKL48, IDR trillion, nominal","trillion","line",x="yr",series=NULL,finding=finding,limit="Annual nominal associated expenditure is not attributable or societal cost.",mark='Latest year is the budget headline')

# ---- result-h02 ----
d <- D$annual_claims |> filter(setting!='Primary care',group=='A01') |> group_by(yr) |> summarise(n=sum(n),weighted_cost=sum(weighted_cost),raw_cost=sum(raw_cost),.groups='drop') |> mutate(trillion=weighted_cost/1e12,raw_billion=raw_cost/1e9)
finding <- sprintf('A01-associated hospital expenditure is IDR %.2f trillion in 2024.',tail(d$trillion,1))
res("H02",d,"Annual A01-associated hospital expenditure","A01-positive hospital records; annual weighted FKL48, IDR trillion","trillion","line",x="yr",series=NULL,finding=finding,limit="A01 expenditure cannot be equated with vaccine savings.",mark='A01 includes typhoid and paratyphoid')

# ---- result-h03 ----
d <- D$annual_claims |> filter(yr==2024,setting!='Primary care') |> group_by(setting) |> summarise(n=sum(n),weighted_cost=sum(weighted_cost),.groups='drop') |> mutate(share=100*weighted_cost/sum(weighted_cost),trillion=weighted_cost/1e12) |> rename(label=setting)
finding <- sprintf('Inpatient records account for %.1f%% of 2024 enteric-associated hospital expenditure.',d$share[d$label=='Inpatient'])
res("H03",d,"Hospital expenditure by setting in 2024","2024 hospital expenditure; weighted FKL48 percentage","share","bar",x="label",series=NULL,finding=finding,limit="Primary-care capitation is outside this expenditure denominator.",mark='Hospital spending only; primary capitation excluded')

# ---- result-h04 ----
d <- D$annual_claims |> filter(yr==2024,setting!='Primary care') |> group_by(group) |> summarise(n=sum(n),weighted_cost=sum(weighted_cost),.groups='drop') |> mutate(share=100*weighted_cost/sum(weighted_cost),trillion=weighted_cost/1e12) |> rename(label=group)
finding <- sprintf('A01 accounts for %.1f%% of enteric-associated hospital spending in 2024.',d$share[d$label=='A01'])
res("H04",d,"Diagnostic expenditure composition in 2024","2024 hospital expenditure; weighted percentage by A01-first group","share","bar",x="label",series=NULL,finding=finding,limit="Mutually exclusive spending groups prevent double-counting; they do not prove attribution.",mark='One monetary contribution per hospital record')

# ---- result-h05 ----
d <- D$annual_claims |> filter(group=='A01',setting!='Primary care') |> group_by(yr) |> summarise(n=sum(n),weighted_cost=sum(weighted_cost),weight_cost=sum(weight_cost),raw_cost=sum(raw_cost),cost_n=sum(cost_n),.groups='drop') |> mutate(million=weighted_cost/weight_cost/1e6,raw_mean_million=raw_cost/cost_n/1e6)
finding <- 'The weighted mean payment per A01 record is separated from the unweighted in-sample mean.'
res("H05",d,"A01 weighted hospital cost per record","Positive-cost A01 hospital records; weighted mean FKL48, IDR million","million","line",x="yr",series=NULL,finding=finding,limit="Mean payment is not a fixed treatment price or provider resource cost.",mark='Weighted amount / weighted positive-cost records')

# ---- result-h06 ----
d <- D$annual_claims |> filter(group=='A01',yr==2024,setting!='Primary care') |> mutate(million=weighted_cost/weight_cost/1e6,raw_mean_million=raw_cost/cost_n/1e6) |> transmute(label=setting,n,million,raw_mean_million)
finding <- 'Inpatient and outpatient A01 records have different mean payment levels in the latest year.'
res("H06",d,"A01 payment by setting in 2024","A01-positive hospital records in 2024; weighted mean FKL48, IDR million","million","bar",x="label",series=NULL,finding=finding,limit="The setting contrast is not a causal saving from changing care setting.",mark='Different settings, different selected populations')

# ---- result-h07 ----
z <- D$annual_claims |> filter(group=='A01',setting!='Primary care') |> group_by(yr) |> summarise(v=sum(weight_cost),c=sum(weighted_cost),.groups='drop') |> mutate(u=c/v); a <- filter(z,yr==2019); b <- filter(z,yr==2024); d <- tibble(label=c('Record volume','Mean payment'),billion=c((b$v-a$v)*(a$u+b$u)/2,(b$u-a$u)*(a$v+b$v)/2)/1e9); stopifnot(abs(sum(d$billion)-(b$c-a$c)/1e9)<1e-5)
finding <- 'A symmetric decomposition separates weighted record volume from mean payment in the 2019-2024 expenditure change.'
res("H07",d,"A01 expenditure change decomposition","Change in weighted A01 hospital expenditure, 2019 to 2024, IDR billion","billion","bar",x="label",series=NULL,finding=finding,limit="The decomposition is an identity, not causal attribution.",mark='Components reconcile exactly to observed change')

# ---- result-i01 ----
d <- D$people_prov |> filter(group=='A01') |> transmute(label=as.character(prov),n,weighted) |> arrange(desc(weighted))
finding <- 'Geographic counts describe where A01-served people are recorded, without ranking provincial disease risk.'
res("I01",d,"Geographic distribution of A01-served people","Persons with A01 in 2024; weighted counts by recorded province code","weighted","bar",x="label",series=NULL,finding=finding,limit="Recorded province counts are not population-standardised risks.",mark='Province of residence; no risk ranking')

# ---- result-i02 ----
d <- D$people_age_band |> filter(group=='A01') |> mutate(inpatient_pct=100*inpatient_w/weighted) |> transmute(label=age_band,n,weighted,inpatient_n,inpatient_pct)
finding <- 'The inpatient-contact fraction is conditional on being served with A01 and is compared within age groups.'
res("I02",d,"Inpatient contact among A01-served people","A01-served persons in 2024; percentage with any enteric inpatient record","inpatient_pct","bar",x="label",series=NULL,finding=finding,limit="The indicator does not measure progression from primary care to admission.",mark='Any enteric admission in the same year')

# ---- result-i03 ----
d <- D$people_segment |> filter(group=='A01') |> mutate(inpatient_pct=100*inpatient_w/weighted) |> transmute(label=segment,n,weighted,inpatient_n,inpatient_pct)
finding <- 'Membership-specific inpatient-contact fractions describe the service footprint within the A01-served population.'
res("I03",d,"A01 inpatient contact by membership","A01-served persons in 2024; weighted percentage with enteric inpatient contact","inpatient_pct","bar",x="label",series=NULL,finding=finding,limit="A lower inpatient fraction can reflect access as well as need.",mark='Conditional on A01-served people' )

# ---- result-i04 ----
p4 <- D$people_prov |> filter(group=='A01')
stopifnot(nrow(p4)==34L, !anyNA(p4$weighted), all(p4$inpatient_w<=p4$weighted), !any(p4$suppressed))
p4 <- p4 |> mutate(label=PROVINCE_NAMES$name_en[match(as.character(prov),PROVINCE_NAMES$code)], national_share=100*weighted/sum(weighted), inpatient_pct=100*inpatient_w/weighted, raw_inpatient_pct=100*inpatient_n/n, ess=weighted^2/sum_w2) |> arrange(desc(weighted))
stopifnot(!anyNA(p4$label), abs(sum(p4$national_share)-100)<1e-8)
d <- p4 |> select(label,n,weighted,national_share,inpatient_n,inpatient_w,inpatient_pct,raw_inpatient_pct,ess)
finding <- sprintf('West Java, Central Java and East Java contain %.1f%% of weighted typhoid/paratyphoid service users. Their inpatient-contact fractions are %.1f%%, %.1f%% and %.1f%%, compared with %.1f%% in North Sumatra.',sum(p4$national_share[1:3]),p4$inpatient_pct[p4$prov==32],p4$inpatient_pct[p4$prov==33],p4$inpatient_pct[p4$prov==35],p4$inpatient_pct[p4$prov==12])
res('I04',d,'Provincial inpatient contact among people treated for typhoid or paratyphoid','People served in 2024; weighted percentage with any enteric inpatient contact','inpatient_pct','dot',finding=finding,limit='Conditional on observed service use; unadjusted for case mix or access.',mark='Residence groups; any enteric inpatient contact')

# ---- result-q01 ----
d <- D$annual_weight |> mutate(ess=weighted^2/sum_w2,ess_pct=100*ess/valid_w) |> select(yr,n,weighted,median_w,p99_w,max_w,ess,ess_pct)
finding <- sprintf('The Kish effective-size ratio is %.1f%% of observed weighted persons in 2024.',tail(d$ess_pct,1))
res("Q01",d,"Weight dispersion by year","Person-years; Kish effective-size percentage of valid weighted observations","ess_pct","line",x="yr",series=NULL,finding=finding,limit="Kish size measures weight dispersion, not full survey-design precision.",mark='Weight-only diagnostic; no design-based CI')

# ---- result-q02 ----
d <- D$weight_sensitivity |> filter(group=='A01') |> transmute(label=specification,n,weighted) |> mutate(relative_pct=100*weighted/weighted[label=='Uncapped'])
finding <- sprintf('Capping weights at the pooled 99th percentile changes the A01 served estimate by %.1f%%.',d$relative_pct[d$label=='Cap at p99']-100)
res("Q02",d,"A01 sensitivity to weight caps","A01-served persons in 2024; capped and uncapped weighted counts","weighted","bar",x="label",series=NULL,finding=finding,limit="Caps are not recalibrated; capped counts are sensitivity estimates.",mark='Common cap across diagnostic groups')

# ---- result-q03 ----
d <- D$weight_sensitivity |> group_by(specification) |> mutate(share=100*weighted/sum(weighted)) |> ungroup() |> transmute(label=specification,series=group,n,share)
finding <- 'Diagnostic composition is compared after common weight caps, separately from the absolute served counts.'
res("Q03",d,"Diagnostic shares under alternative weight caps","Persons served in 2024; percentage within each weighting specification","share","groupbar",x="label",series="series",finding=finding,limit="Share stability under caps does not validate the entire sampling design.",mark='Composition can be stable while totals change')

# ---- result-q04 ----
d <- D$annual_weight |> mutate(discordant_pct=100*discordant/n) |> select(yr,n,discordant,discordant_pct,weighted,weighted_min)
finding <- sprintf('The extraction finds %s person-years with differing minimum and maximum observed weights.',fmt(sum(d$discordant)))
res("Q04",d,"Within-year weight consistency","Person-years; percentage with different observed minimum and maximum weights","discordant_pct","line",x="yr",series=NULL,finding=finding,limit="Within-person consistency is different from external weight calibration.",mark='Minimum versus maximum observed annual weight')

# ---- result-q05 ----
d <- D$annual_missingness |> select(yr,n,unknown_age,unknown_sex,unknown_segment,unknown_province,missing_weight) |> pivot_longer(-c(yr,n),names_to='series',values_to='missing') |> mutate(pct=100*missing/n)
q2022 <- d |> filter(yr==2022,series!='missing_weight')
stopifnot(length(unique(q2022$missing))==1L)
finding <- sprintf('Age, sex, membership and province are each unclassified on %.1f%% of 2022 claim records; recorded weights remain complete.',q2022$pct[1])
res("Q05",d,"Recorded characteristic completeness","Claim records; unweighted percentage missing or unclassifiable within year","pct","line",x="yr",series="series",finding=finding,limit="Completeness establishes availability, not correctness.",mark=sprintf('2022: four characteristics overlap at %.1f%%',q2022$pct[1]))

# ---- result-q06 ----
d <- D$annual_cost_quality |> mutate(nonpositive_or_missing=missing_cost+zero_cost+negative_cost,pct=100*nonpositive_or_missing/n) |> select(yr,n,positive_cost,missing_cost,zero_cost,negative_cost,pct)
finding <- 'Payment completeness is checked before restricting expenditure to positive recorded amounts.'
res("Q06",d,"Hospital payment completeness","Hospital claim records; unweighted percentage without a positive FKL48 amount","pct","line",x="yr",series=NULL,finding=finding,limit="Complete payment recording does not establish economic attribution.",mark='Payment availability, not societal-cost coverage')

# ---- result-q07 ----
d <- tibble(yr=2015:2024) |> left_join(D$member_annual,by='yr') |> mutate(available=as.integer(!is.na(n)))
finding <- 'The available annual member extract covers 2021-2024, so a full 2015-2024 membership-rate series is not estimated.'
res("Q07",d,"Membership denominator availability","Calendar years; presence of a deduplicated annual member denominator","available","line",x="yr",series=NULL,finding=finding,limit="A denominator existing on disk is not equivalent to a validated national rate.",mark='Missing years remain missing')

# ---- result-i05 ----
d <- D$annual_people |> filter(group=='A01') |> select(yr,a01_weighted=weighted) |> left_join(D$member_annual |> select(yr,member_weighted=weighted),by='yr') |> mutate(rate_per_100k=100000*a01_weighted/member_weighted) |> select(yr,a01_weighted,member_weighted,rate_per_100k)
finding <- 'For the four years with an annual member denominator, the recorded typhoid/paratyphoid service rate is shown per 100,000 weighted registered members.'
res("I05",d,"Annual recorded typhoid/paratyphoid service rate among registered members","Available years 2021-2024; weighted A01-served people per weighted annual members","rate_per_100k","line",x="yr",series=NULL,finding=finding,limit="Not a calibrated incidence rate; member coverage and coding validity remain unresolved.",mark='Claims numerator / available annual member denominator')

# ---- result-q08 ----
d <- D$legacy_reconciliation |> mutate(change=new_raw-old_raw) |> rename(series=setting) |> select(yr,series,old_raw,new_raw,change)
finding <- sprintf('The aggregate absolute count difference from the earlier extraction is %s records.',fmt(sum(abs(d$change),na.rm=TRUE)))
res("Q08",d,"Record-count reconciliation","Claim records; count from the new extraction minus count from the earlier extraction","change","line",x="yr",series="series",finding=finding,limit="Matching overall counts does not validate subgroup definitions or clinical claims.",mark='Internal count check, not external calibration')
