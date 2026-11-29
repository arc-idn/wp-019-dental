#!/usr/bin/env Rscript
## Patient residence vs serving-facility district, BY ISLAND of residence - a companion
## breakdown to the "Pillar E" / section 6.1 national chart (Treated in residence district /
## Cross-district (same province) / Cross-province), which itself reads a `geo_resfac` object
## that no longer exists in the current dental_jkn_aggregates.rds (the computing script was lost
## at some point - the deposited 2026-07-03 report still shows it, the current Rmd checkout does
## not). This script recomputes the SAME metric, stratified by residence island, straight from
## the source claims database, following this report's own documented case definition and field
## conventions (the pitfalls section of the README).
##
## Case definition: broad (matches the report's own stated methodology - "diagnosis masuk atau
## sekunder FKRTL" includes SDX) - FKL15A/FKL16/FKL17A/FKL18 (single ICD-10 code each) OR SDX
## (semicolon-separated list) contains a K00-K14 code. Verified against the original national E1
## chart's rendered values (decoded from its embedded SVG text, since the original `geo_resfac`
## object itself is gone): this script's broad definition reproduces 68.1/23.2/8.6 vs the
## original 69.2/23.0/7.9 (within ~1pp on every category) - close enough to trust the same
## methodology for a NEW stratification the original never computed.
##
## Fields (see the README): PSTV09/10 = member residence province/kab; FKL05/06 =
## serving-facility province/kab; PSTV15 = weight. Same-kab/cross-kab/cross-province is a simple
## code comparison - PSTV09/PSTV10 and FKL05/FKL06 both use the standard 4-digit BPS kab code
## (verified by sampling: e.g. PSTV10=1173, FKL06=1173, both Kota Jakarta Barat), no crosswalk
## needed.
suppressMessages({library(DBI); library(RPostgres); library(dplyr)})

con<-dbConnect(RPostgres::Postgres(), host = Sys.getenv("BPJS_DB_HOST"), port = as.integer(Sys.getenv("BPJS_DB_PORT")), dbname = Sys.getenv("BPJS_DB_NAME"),
                user = Sys.getenv("BPJS_DB_USER"), password=Sys.getenv("BPJS_DB_PASSWORD"))
q<-"
SELECT
  \"PSTV09\" AS res_prov, \"PSTV10\" AS res_kab,
  \"FKL05\" AS fac_prov, \"FKL06\" AS fac_kab,
  \"PSTV15\" AS wt
FROM reguler.fkrtl
WHERE (left(\"FKL15A\",3) BETWEEN 'K00' AND 'K14')
   OR (left(\"FKL16\",3) BETWEEN 'K00' AND 'K14')
   OR (left(\"FKL17A\",3) BETWEEN 'K00' AND 'K14')
   OR (left(\"FKL18\",3) BETWEEN 'K00' AND 'K14')
   OR (\"SDX\" ~ '(^|;)K(0[0-9]|1[0-4])')
"
d<-dbGetQuery(con, q)
dbDisconnect(con)

d<-d|>filter(!is.na(res_prov),!is.na(res_kab),!is.na(fac_prov),!is.na(fac_kab),!is.na(wt))

## Same island_of() breakpoints used throughout the ARC dental reports (supply-side report's
## extract_svc_prov_detail.R et al.) - standard BPS 2-digit province code ranges. Catch-all label
## ("Tidak diketahui") matches this report's OWN A$geo_island convention (not "Lainnya").
island_of<-function(pc) case_when(
  pc %in% 11:21 ~ "Sumatera", pc %in% 31:36 ~ "Jawa", pc %in% 51:53 ~ "Bali-Nusra",
  pc %in% 61:65 ~ "Kalimantan", pc %in% 71:76 ~ "Sulawesi", pc >= 81 & pc <= 97 ~ "Maluku-Papua",
  TRUE ~ "Tidak diketahui")

d<-d|>mutate(island=island_of(res_prov),
             cat=case_when(res_kab==fac_kab~"same_kab",res_prov==fac_prov~"cross_kab",TRUE~"cross_prov"))

by_isl<-d|>filter(island!="Tidak diketahui")|>group_by(island,cat)|>summarise(wt=sum(wt),.groups="drop")|>
  group_by(island)|>mutate(pct=round(100*wt/sum(wt),1),n_isl_wt=sum(wt))|>ungroup()

OUT<-"data/dental_jkn_geo_resfac_island.rds"
if(!dir.exists("data")) dir.create("data")
saveRDS(by_isl, OUT)
cat(sprintf("SAVED %s (%d rows = %d islands x 3 categories)\n", OUT, nrow(by_isl), n_distinct(by_isl$island)))
print(by_isl|>arrange(island,cat))
