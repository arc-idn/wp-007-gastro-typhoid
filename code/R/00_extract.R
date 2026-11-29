# R/00_extract.R: the database step of INF-F-01 (BPJS regular sample, schema reguler).
# Run only with authorised database access; the report does NOT need it, it reads the aggregate cells in data/.
#   Set BPJS_DB_NAME, BPJS_DB_HOST, BPJS_DB_PORT, BPJS_DB_USER and the password (BPJS_DB_PASSWORD or PGPASSWORD) in
#   the environment (never in a file), then from the folder analysis/:   Rscript R/00_extract.R .
# What it does: reads the A01-A09 hospital and primary-care records into memory (case definition = diagnosis prefix
# match in the SQL text kept under data/sql/), derives the analysis variables in R, and writes the disclosure-controlled
# aggregate cells (min cell 10) to data/*.csv plus provenance.json and the SQL text it ran to data/sql/.
# ARC_KEEP_RECORDS=1 additionally writes the record-level frame (pseudonymous person key, dates) to data/raw/enteric_records.rds,
# the input a full re-run of the cleaning in R needs (patient-level: stays in this Project Center folder, never on a Hub card).
# INF-F-01: A01-A09 claims extraction and disclosure-controlled aggregation.
# Reads source tables only. Individual records remain in process memory.
# Set BPJS_DB_NAME, BPJS_DB_HOST, BPJS_DB_PORT, BPJS_DB_USER, BPJS_DB_PASSWORD.
suppressPackageStartupMessages({library(DBI);library(RPostgres);library(dplyr);library(tidyr);library(jsonlite)})
args<-commandArgs(TRUE); out<-if(length(args)) args[1] else '.'
dir.create(file.path(out,'data','sql'),showWarnings=FALSE,recursive=TRUE)
con<-dbConnect(RPostgres::Postgres(),dbname=Sys.getenv("BPJS_DB_NAME"),host=Sys.getenv("BPJS_DB_HOST"),port=as.integer(Sys.getenv("BPJS_DB_PORT")),user=Sys.getenv("BPJS_DB_USER"),password=Sys.getenv("BPJS_DB_PASSWORD"))
dbExecute(con,"SET default_transaction_read_only = on")
dbExecute(con,"SET statement_timeout = '20min'")
# Prefix match all four hospital fields independently and use bounded SDX tokens.
norm<-function(f) sprintf("upper(replace(trim(coalesce(\"%s\",'')),'.',''))",f)
flags<-function(fields,sdx=FALSE){
 rx<-c(a01='A01',a09='A09',other='A0[2-8]')
 sapply(rx,function(r)paste(c(sprintf("%s ~ '^%s'",sapply(fields,norm),r),if(sdx)sprintf("upper(coalesce(\"SDX\",'')) ~ '(^|[^A-Z0-9])%s'",r)),collapse=' OR '))
}
f<-flags(c('FKL15A','FKL16','FKL17A','FKL18'),TRUE)
base<-paste(sprintf('(%s)',f),collapse=' OR ')
sql<-sprintf("SELECT (\"PSTV01\"::bigint)::text pid, year::int yr, \"PSTV15\"::numeric w,
 \"PSTV05\"::int sex, year::int-extract(year FROM \"PSTV03\")::int age,
 \"PSTV08\"::int seg, \"PSTV07\"::int entitlement, \"PSTV09\"::int prov,
 CASE WHEN \"FKL10\"=2 THEN 'Inpatient' WHEN \"FKL10\"=1 THEN 'Outpatient' ELSE 'Unknown hospital setting' END setting,
 \"FKL03\" admission, \"FKL04\" discharge, \"FKL48\"::numeric cost,
 \"FKL23\"::int severity, \"FKL14\"::int outcome, \"FKL07\"::int ownership,
 \"FKL09\"::int hospital_type, \"FKL11\"::int clinic,
 CASE WHEN \"FKP02\" IS NOT NULL AND trim(\"FKP02\")<>'' THEN 1 ELSE 0 END linked_primary,
 (%s) a01,(%s) a09,(%s) other,
 (%s ~ '^A01' OR %s ~ '^A01') a01_main,
 (%s ~ '^A010' OR %s ~ '^A010' OR %s ~ '^A010' OR %s ~ '^A010' OR upper(coalesce(\"SDX\",'')) ~ '(^|[^A-Z0-9])A01[.]?0') a010,
 (%s ~ '^A01[1-4]' OR %s ~ '^A01[1-4]' OR %s ~ '^A01[1-4]' OR %s ~ '^A01[1-4]' OR upper(coalesce(\"SDX\",'')) ~ '(^|[^A-Z0-9])A01[.]?[1-4]') paratyphoid,
 (%s ~ '^A0[1-9]') firstfield_enteric,
 \"PSTV15\" IS NULL weight_missing
 FROM reguler.fkrtl WHERE year BETWEEN 2015 AND 2024 AND (%s)",f[1],f[2],f[3],norm('FKL15A'),norm('FKL16'),norm('FKL15A'),norm('FKL16'),norm('FKL17A'),norm('FKL18'),norm('FKL15A'),norm('FKL16'),norm('FKL17A'),norm('FKL18'),norm('FKL15A'),base)
writeLines(sql,file.path(out,'data','sql','hospital-extraction.sql.txt'))
message('Read hospital A01-A09 records')
h<-dbGetQuery(con,sql)
# Patient keys and event dates are used only within this process.
message('Hospital extraction complete; reading primary-care partitions')
tabs<-dbGetQuery(con,"SELECT table_name FROM information_schema.tables WHERE table_schema='reguler' AND table_name ~ '^fktp' ORDER BY table_name")$table_name
pp<-list();sq<-list()
for(t in tabs){
 cols<-dbListFields(con,Id(schema='reguler',table=t)); dx<-intersect(c('FKP14A','FKP15'),cols);if(!length(dx))stop('Missing diagnosis fields')
 g<-flags(dx);rx<-paste(sprintf('(%s)',g),collapse=' OR ')
 s<-sprintf("SELECT (\"PSTV01\"::bigint)::text pid, extract(year FROM date_kap)::int yr, \"PSTV15\"::numeric w, \"PSTV05\"::int sex, extract(year FROM date_kap)::int-extract(year FROM \"PSTV03\")::int age, \"PSTV08\"::int seg, \"PSTV07\"::int entitlement, \"PSTV09\"::int prov, 'Primary care'::text setting, date_kap::date admission, date_kap::date discharge, (%s) a01,(%s) a09,(%s) other FROM reguler.%s WHERE extract(year FROM date_kap) BETWEEN 2015 AND 2024 AND (%s)",g[1],g[2],g[3],t,rx)
 sq[[t]]<-s;pp[[t]]<-dbGetQuery(con,s)
}
writeLines(unlist(sq),file.path(out,'data','sql','primary-extraction.sql.txt'))
p<-bind_rows(pp);rm(pp)
x<-bind_rows(h,p) |> mutate(w=ifelse(is.finite(w)&w>0,w,NA_real_),
 age_band=case_when(age>=0&age<1~'<1',age>=1&age<5~'1-4',age>=5&age<18~'5-17',age>=18&age<60~'18-59',age>=60&age<=110~'60+',TRUE~'Unknown'),
 sex_label=case_when(sex==1~'Male',sex==2~'Female',TRUE~'Unknown'),
 segment=case_when(seg==2~'PBI national',seg==3~'PBI regional',seg==4~'Self-paying',seg==5~'Salaried',seg==1~'Non-worker',TRUE~'Unknown'),
 group=case_when(a01~'A01',a09~'A09',other~'A02-A08',TRUE~'Unclassified'),
 mixed=a01&a09,
 los=as.numeric(discharge-admission),
 severity_label=case_when(severity==2~'Mild (I)',severity==3~'Moderate (II)',severity==4~'Severe (III)',TRUE~'Other or missing'),
 owner=case_when(ownership==9~'Private',ownership>=1&ownership<=8~'Public',TRUE~'Other'),
 death=coalesce(outcome==3,FALSE),
 cost_pos=ifelse(is.finite(cost)&cost>0,cost,NA_real_))
stopifnot(!anyNA(x$pid),all(x$yr%in%2015:2024))
if(nzchar(Sys.getenv('ARC_KEEP_RECORDS'))){dir.create(file.path(out,'data','raw'),showWarnings=FALSE);saveRDS(x,file.path(out,'data','raw','enteric_records.rds'))}
# Safe cubes: all derivatives below re-execute on these cells in the QMD.
C<-list(); scopes<-list()
put<-function(name,z,unit,basis){
 stopifnot(!any(grepl('^(pid|birth|admission|discharge|kab)$',names(z))),nrow(z)<=5000)
 # Small primary counts and all dependent measurements withheld together.
 if('n'%in%names(z)){small<-!is.na(z$n)&z$n<10
   nums<-names(z)[vapply(z,is.numeric,logical(1))];nums<-setdiff(nums,c('yr','prov','threshold'))
   z[small,nums]<-NA_real_;z$suppressed<-small}
 C[[name]]<<-as.data.frame(z);scopes[[name]]<<-data.frame(table=name,unit=unit,basis=basis,rows=nrow(z))
}
claimcube<-function(z,keys){z |> group_by(across(all_of(keys))) |> summarise(n=n(),weighted=sum(w,na.rm=TRUE),valid_w=sum(!is.na(w)),cost_n=sum(!is.na(cost_pos)),raw_cost=sum(cost_pos,na.rm=TRUE),weighted_cost=sum(cost_pos*w,na.rm=TRUE),weight_cost=sum(w[!is.na(cost_pos)],na.rm=TRUE),deaths=sum(death),weighted_deaths=sum(w[death],na.rm=TRUE),los_n=sum(los>=0&los<=365,na.rm=TRUE),los_sum=sum(los[los>=0&los<=365],na.rm=TRUE),.groups='drop')}
put('annual_claims',claimcube(x,c('yr','setting','group')),'Claim records','Annual claim weight PSTV15; A01-priority mutually exclusive groups')
put('annual_inpatient',claimcube(filter(x,setting=='Inpatient'),c('yr','group')),'Inpatient claim records','Annual inpatient-only outcomes and cost')
put('annual_diagnosis',x |> filter(setting!='Primary care') |> group_by(yr) |> summarise(n=n(),any_a01=sum(a01),any_a09=sum(a09),any_other=sum(other),mixed=sum(mixed),a01_main=sum(a01_main),a010=sum(a010),paratyphoid=sum(paratyphoid),firstfield_enteric=sum(firstfield_enteric),.groups='drop'),'Hospital claim records','Unweighted overlapping diagnosis flags')
# One row per person-year; largest observed positive weight is explicit and sensitivity tested.
py<-x |> arrange(pid,yr,admission,setting,age_band,sex_label,segment,prov) |> group_by(pid,yr) |> summarise(w=if(all(is.na(w)))NA_real_ else max(w,na.rm=TRUE),wmin=if(all(is.na(w)))NA_real_ else min(w,na.rm=TRUE),age_band=first(age_band),sex_label=first(sex_label),segment=first(segment),prov=first(prov),any_a01=any(a01),any_a09=any(a09),any_other=any(other),primary=any(setting=='Primary care'),inpatient=any(setting=='Inpatient'),outpatient=any(setting=='Outpatient'),visits=n(),admissions=sum(setting=='Inpatient'),raw_cost=sum(cost_pos,na.rm=TRUE),.groups='drop') |> mutate(group=case_when(any_a01~'A01',any_a09~'A09',TRUE~'A02-A08'),pathway=case_when(primary&(inpatient|outpatient)~'Both levels',primary~'Primary only',TRUE~'Hospital only'))
pcube<-function(z,keys)z |> group_by(across(all_of(keys))) |> summarise(n=n(),weighted=sum(w,na.rm=TRUE),weighted_min=sum(wmin,na.rm=TRUE),valid_w=sum(!is.na(w)),sum_w2=sum(w^2,na.rm=TRUE),inpatient_n=sum(inpatient),inpatient_w=sum(w[inpatient],na.rm=TRUE),visits=sum(visits),admissions=sum(admissions),raw_cost=sum(raw_cost),.groups='drop')
put('annual_people',pcube(py,c('yr','group')),'Person-years','Largest positive observed weight within person-year')
for(v in c('age_band','sex_label','segment','prov','pathway'))put(paste0('people_',v),pcube(filter(py,yr==2024),c('group',v)),'Persons served in 2024','Largest person-year weight; A01-priority group')
put('annual_pathway',pcube(py,c('yr','pathway')),'Person-years','Same-year presence at care levels; no sequence inferred')
put('hospital_age',claimcube(filter(x,setting=='Inpatient'),c('group','age_band')),'Inpatient claim records, 2015-2024','Unweighted fatality and length of stay; weighted utilisation')
put('hospital_severity',claimcube(filter(x,setting=='Inpatient'),c('group','severity_label')),'Inpatient claim records, 2015-2024','FKL23 2/3/4 maps to mild/moderate/severe')
put('hospital_owner',claimcube(filter(x,setting!='Primary care'),c('group','owner')),'Hospital claim records, 2015-2024','Ownership recorded on claim; no case-mix adjustment')
put('hospital_segment',claimcube(filter(x,setting=='Inpatient'),c('group','segment')),'Inpatient claim records, 2015-2024','Membership observed on claim')
put('hospital_referral',claimcube(filter(x,setting!='Primary care'),c('group','linked_primary')),'Hospital claim records, 2015-2024','FKP02 presence; linkage indicator, not referral compliance')
put('annual_severity',claimcube(filter(x,setting=='Inpatient'),c('yr','severity_label')),'Inpatient claim records','Corrected severity coding; annual distribution')
put('annual_cost_quality',x |> filter(setting!='Primary care') |> group_by(yr) |> summarise(n=n(),missing_cost=sum(is.na(cost)),zero_cost=sum(cost==0,na.rm=TRUE),negative_cost=sum(cost<0,na.rm=TRUE),positive_cost=sum(cost>0,na.rm=TRUE),missing_weight=sum(is.na(w)),unknown_setting=sum(setting=='Unknown hospital setting'),.groups='drop'),'Hospital claim records','Unweighted completeness; cost before exclusions')
put('annual_missingness',x |> group_by(yr) |> summarise(n=n(),missing_weight=sum(is.na(w)),unknown_age=sum(age_band=='Unknown'),unknown_sex=sum(sex_label=='Unknown'),unknown_segment=sum(segment=='Unknown'),unknown_province=sum(is.na(prov)),.groups='drop'),'Claim records','Unweighted missingness before complete-case exclusions')
put('annual_weight',py |> group_by(yr) |> summarise(n=n(),weighted=sum(w,na.rm=TRUE),weighted_min=sum(wmin,na.rm=TRUE),sum_w2=sum(w^2,na.rm=TRUE),valid_w=sum(!is.na(w)),median_w=median(w,na.rm=TRUE),p99_w=quantile(w,.99,na.rm=TRUE),max_w=max(w,na.rm=TRUE),discordant=sum(w!=wmin,na.rm=TRUE),.groups='drop'),'Person-years','Weight diagnostics, not design-based standard errors')
# Weight trimming is a sensitivity of 2024 served counts, not a recalibrated estimator.
z<-filter(py,yr==2024); caps<-quantile(z$w,c(.95,.99,1),na.rm=TRUE)
put('weight_sensitivity',bind_rows(lapply(seq_along(caps),function(i)z |> mutate(wcap=pmin(w,caps[i])) |> group_by(group) |> summarise(n=n(),weighted=sum(wcap,na.rm=TRUE),.groups='drop') |> mutate(specification=c('Cap at p95','Cap at p99','Uncapped')[i]))),'Persons served in 2024','Pooled 2024 cap applied to all groups; no recalibration')
put('definition_people',z |> summarise(n=n(),a01_any=sum(any_a01),a09_any=sum(any_a09),other_any=sum(any_other),a01_a09=sum(any_a01&any_a09),a01_exclusive=sum(any_a01&!any_a09&!any_other),weighted_a01=sum(w[any_a01],na.rm=TRUE),weighted_exclusive=sum(w[any_a01&!any_a09&!any_other],na.rm=TRUE)),'Persons served in 2024','Overlapping flags; exclusive definition excludes all other enteric groups')
# Admission intervals calculated within person and disease-positive inpatient records only.
a<-filter(x,setting=='Inpatient',!is.na(admission)) |> arrange(pid,admission,discharge,group,outcome) |> group_by(pid) |> mutate(gap=as.numeric(admission-lag(discharge)),prev_a01=lag(a01)) |> ungroup()
put('readmission_intervals',a |> mutate(interval=case_when(is.na(gap)~'No previous dated discharge',gap<0~'Overlapping dates',gap<=30~'0-30 days',gap<=90~'31-90 days',TRUE~'Over 90 days')) |> group_by(group,interval) |> summarise(n=n(),weighted=sum(w,na.rm=TRUE),.groups='drop'),'Inpatient claim records, 2015-2024','Interval since prior enteric-coded discharge; not all-cause 30-day risk')
put('los_distribution',filter(x,setting=='Inpatient') |> mutate(los_band=case_when(is.na(los)~'Missing dates',los<0~'Negative',los==0~'Same day',los<=3~'1-3 days',los<=7~'4-7 days',los<=14~'8-14 days',los<=365~'15-365 days',TRUE~'Over 365 days')) |> group_by(group,los_band) |> summarise(n=n(),weighted=sum(w,na.rm=TRUE),.groups='drop'),'Inpatient claim records, 2015-2024','Discharge minus admission; inclusive date convention not used')
put('repeat_2024',z |> mutate(band=case_when(visits==1~'1 contact',visits==2~'2 contacts',visits<=4~'3-4 contacts',TRUE~'5+ contacts')) |> group_by(group,band) |> summarise(n=n(),weighted=sum(w,na.rm=TRUE),visits=sum(visits),admissions=sum(admissions),raw_cost=sum(raw_cost),.groups='drop'),'Persons served in 2024','Annual contacts; raw person-linked cost only')
# Return aggregate membership denominators; no member records leave PostgreSQL.
msql<-"WITH m AS (SELECT DISTINCT ON ((\"PSTV01\"::bigint),member_year) (\"PSTV01\"::bigint)::text pid, member_year::int yr, \"PSTV15\"::numeric w FROM reguler.member WHERE member_year ~ '^[0-9]{4}$' AND member_year::int BETWEEN 2015 AND 2024 ORDER BY (\"PSTV01\"::bigint),member_year,\"PSTV15\" DESC NULLS LAST) SELECT yr,count(*)::numeric n,sum(w) FILTER(WHERE w>0)::numeric weighted FROM m GROUP BY yr ORDER BY yr"
writeLines(msql,file.path(out,'data','sql','member-extraction.sql.txt'))
put('member_annual',dbGetQuery(con,msql),'Registered member records deduplicated within year','Largest member weight per person-year; coverage checked before use')
# Denominators for the membership and province rates used in the depth deck.
# They are deduplicated in the same way as member_annual and remain in the JKN
# member frame; no resident-population denominator is substituted.
mseg_sql<-"WITH m AS (SELECT DISTINCT ON ((\"PSTV01\"::bigint),member_year) (\"PSTV01\"::bigint)::text pid, \"PSTV08\"::int seg, \"PSTV15\"::numeric w FROM reguler.member WHERE member_year='2024' ORDER BY (\"PSTV01\"::bigint),member_year,\"PSTV15\" DESC NULLS LAST) SELECT seg,count(*)::numeric n,sum(w) FILTER(WHERE w>0)::numeric weighted FROM m GROUP BY seg ORDER BY seg"
mprov_sql<-"WITH m AS (SELECT DISTINCT ON ((\"PSTV01\"::bigint),member_year) (\"PSTV01\"::bigint)::text pid, \"PSTV09\"::int prov, \"PSTV15\"::numeric w FROM reguler.member WHERE member_year='2024' ORDER BY (\"PSTV01\"::bigint),member_year,\"PSTV15\" DESC NULLS LAST) SELECT prov,count(*)::numeric n,sum(w) FILTER(WHERE w>0)::numeric weighted FROM m GROUP BY prov ORDER BY prov"
writeLines(c('-- Membership denominator by segment, 2024',mseg_sql,'','-- Membership denominator by province of residence, 2024',mprov_sql),file.path(out,'data','sql','member-denominators-2024.sql.txt'))
seg_den<-dbGetQuery(con,mseg_sql) |> mutate(label=case_when(seg==1~'Non-worker',seg==2~'PBI national',seg==3~'PBI regional',seg==4~'Self-paying',seg==5~'Salaried',TRUE~'Unknown')) |> select(label,segment_code=seg,member_n=n,member_weighted=weighted)
prov_labels<-read.csv(file.path(out,'data','reference','province-names.csv'),colClasses=c('character','character','character'))
prov_den<-dbGetQuery(con,mprov_sql) |> mutate(label=prov_labels$name_en[match(as.character(prov),prov_labels$code)],member_n=n,member_weighted=weighted) |> select(label,prov,member_n,member_weighted)
put('member_segment_2024',seg_den,'Registered member records by membership segment, 2024','Largest member weight per person-year; denominator for recorded service rate')
put('member_province_2024',prov_den,'Registered member records by province, 2024','Largest member weight per person-year; denominator for recorded service rate')
# Source reconciliation against the prior archived extract, never presented as external validation.
ov <- read.csv(file.path(out,'data','reference','previous_counts.csv'))
nv <- x |> count(yr,setting,name='new_raw')
put('legacy_reconciliation',full_join(ov,nv,by=c('yr','setting')),'Claim records','Fresh counts compared with the pinned previous aggregate reference')
# Counts only; no patient identifier in provenance.
meta<-list(code='INF-F-01',extracted_at=as.character(Sys.time()),database=Sys.getenv("BPJS_DB_NAME"),schema='reguler',years='2015-2024',hospital_records=nrow(h),primary_records=nrow(p),all_records=nrow(x),unique_persons=n_distinct(x$pid),person_years=nrow(py),tables=c('fkrtl',tabs,'member'),weight='PSTV15',case_definition='Any matching A01-A09 in specified diagnosis fields; A01-priority exclusive groups',minimum_cell=10)
for(n in names(C))write.csv(C[[n]],file.path(out,'data',paste0(n,'.csv')),row.names=FALSE,na='')
write.csv(bind_rows(scopes),file.path(out,'data','manifest.csv'),row.names=FALSE)
write_json(meta,file.path(out,'data','provenance.json'),pretty=TRUE,auto_unbox=TRUE)
writeLines(capture.output(sessionInfo()),file.path(out,'data','R-session.txt'))
sql<-paste(readLines(file.path(out,'data','sql','hospital-extraction.sql.txt')),collapse='\n')
# Expand source CTE only in PostgreSQL; return broad co-code aggregates, never rows.
sql<-sub('FROM reguler.fkrtl',', concat_ws(\'|\',"FKL15A","FKL16","FKL17A","FKL18","SDX") AS all_dx FROM reguler.fkrtl',sql,fixed=TRUE)
rx<-c('Dehydration (E86)'='E86','Electrolyte disorder (E87)'='E87','Malnutrition (E40-E46)'='E4[0-6]','Diabetes (E10-E14)'='E1[0-4]','Hypertension (I10-I15)'='I1[0-5]','Kidney disorder (N17-N19)'='N1[7-9]','Sepsis-related (A41/R65)'='(A41|R65)','Obstruction/peritonitis/GI bleed'='(K56|K65|K92)')
qs<-paste(sprintf("SELECT '%s' label, count(*) n, count(*) FILTER(WHERE a01) a01_n, count(*) FILTER(WHERE upper(all_dx) ~ '(^|[^A-Z0-9])%s') events_all, count(*) FILTER(WHERE a01 AND upper(all_dx) ~ '(^|[^A-Z0-9])%s') events_a01 FROM src",names(rx),rx,rx),collapse=' UNION ALL ')
query<-paste('WITH src AS (',sql,')',qs)
writeLines(query,file.path(out,'data','sql','comorbidity-extraction.sql.txt'))
d<-dbGetQuery(con,query);write.csv(d,file.path(out,'data','co_codes.csv'),row.names=FALSE)
mi<-read.csv(file.path(out,'data','manifest.csv'));mi<-bind_rows(mi,data.frame(table='co_codes',unit='Hospital records, 2015-2024',basis='Same-record co-code aggregates',rows=nrow(d)));write.csv(mi,file.path(out,'data','manifest.csv'),row.names=FALSE)

# In-memory source objects are released without serialisation.
dbDisconnect(con)
message(sprintf('COMPLETE: %s aggregate tables; %s hospital and %s primary-care records',length(C),nrow(h),nrow(p)))
