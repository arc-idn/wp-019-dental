## NCD-F-01 Dental & Oral Health in JKN, engine (BPJS Sample, reguler, 2015-2024)
## Case def: ICD-10 K00-K14 in FKL15A/FKL16/FKL17A/FKL18/SDX (FKRTL) OR FKP14A/FKP15 (FKTP). Dental is FKTP-dominant.
## FKL15A is empty in 2015-2016 (the admission diagnosis sits in FKL16), so FKL15A alone loses two years of hospital claims.
## Demographics from member-join (NOT per-claim PSTV03; fktp_2022 91% NULL). Weighted PSTV15.
suppressPackageStartupMessages({library(DBI);library(RPostgres);library(dplyr);library(tidyr);library(bit64)})
OUT <- "."   # run from this analysis/ folder (relative path; the old absolute path predated the 2026-07 rename)
LOG <- file.path(OUT,"engine.log"); cat("",file=LOG)
lg <- function(...){ m<-sprintf("[%s] %s",format(Sys.time(),"%H:%M:%S"),paste0(...)); cat(m,"\n",file=LOG,append=TRUE); cat(m,"\n") }
con <- dbConnect(RPostgres::Postgres(), dbname = Sys.getenv("BPJS_DB_NAME"), host = Sys.getenv("BPJS_DB_HOST"), port = as.integer(Sys.getenv("BPJS_DB_PORT")), user = Sys.getenv("BPJS_DB_USER"), password=Sys.getenv("BPJS_DB_PASSWORD"))
q<-function(s)dbGetQuery(con,s); ex<-function(s)dbExecute(con,s)
fix64<-function(d){for(j in seq_along(d))if(inherits(d[[j]],"integer64"))d[[j]]<-as.numeric(d[[j]]);d}
DENT <- "^K0[0-9]|^K1[0-4]"; YR_LO<-2015L; YR_HI<-2024L
lg("connected")

fktp_tabs <- q("SELECT table_name FROM information_schema.tables WHERE table_schema='reguler' AND table_name LIKE 'fktp%' ORDER BY table_name")$table_name
has_col<-function(t,c) nrow(q(sprintf("SELECT 1 FROM information_schema.columns WHERE table_schema='reguler' AND table_name='%s' AND column_name='%s'",t,c)))>0

## demographics from member (authoritative)
ex("DROP TABLE IF EXISTS demo")
ex("CREATE TEMP TABLE demo AS SELECT DISTINCT ON ((\"PSTV01\"::bigint)::text) (\"PSTV01\"::bigint)::text pid,
   \"PSTV03\"::date birth, \"PSTV05\"::int sex, \"PSTV08\"::int seg, \"PSTV07\"::int kelas,
   \"PSTV09\"::int prov, \"PSTV10\"::int kab, \"PSTV18\"::int dyear
   FROM reguler.member WHERE \"PSTV03\" IS NOT NULL ORDER BY (\"PSTV01\"::bigint)::text, member_year DESC NULLS LAST")
ex("CREATE INDEX ON demo(pid)"); ex("ANALYZE demo")

## dental visit universe dv (FKRTL + FKTP), demographics joined from member
lg("building dv (FKRTL) ...")
ex("DROP TABLE IF EXISTS dv")
## dv carries a `prim` flag: TRUE = dental in the admission dx (FKL15A; when FKL15A is empty, as in 2015-2016, FKL16/FKL17A/FKL18);
## FALSE = dental in SDX (or a non-admission field) only. This reproduces the published run (2026-07-03, Table L0.3: 70,012 / 10,252).
ex(sprintf("CREATE TEMP TABLE dv AS
 SELECT m.pid, f.\"PSTV15\"::numeric w, m.sex, m.birth, (f.year::int-EXTRACT(YEAR FROM m.birth)::int) age,
   m.seg, m.kelas, m.prov, m.kab, f.year::int yr, 'FKRTL' src,
   CASE WHEN f.\"FKL10\"=2 THEN 'fkrtl_inp' ELSE 'fkrtl_out' END lvl,
   CASE WHEN f.\"FKL48\">0 THEN f.\"FKL48\"::numeric END cost, f.\"FKL14\"::int fkl14,
   upper(trim(f.\"FKL19A\")) cbg,
   CASE WHEN nullif(trim(f.\"FKL15A\"),'') IS NOT NULL THEN upper(left(trim(f.\"FKL15A\"),3))
        WHEN upper(left(trim(f.\"FKL16\"),3)) ~ '%s' THEN upper(left(trim(f.\"FKL16\"),3))
        WHEN upper(left(trim(f.\"FKL17A\"),3)) ~ '%s' THEN upper(left(trim(f.\"FKL17A\"),3))
        WHEN upper(left(trim(f.\"FKL18\"),3)) ~ '%s' THEN upper(left(trim(f.\"FKL18\"),3))
        ELSE upper(left(trim(f.\"FKL16\"),3)) END code,
   (upper(left(trim(f.\"FKL15A\"),3)) ~ '%s' OR (nullif(trim(f.\"FKL15A\"),'') IS NULL AND
     (upper(left(trim(f.\"FKL16\"),3)) ~ '%s' OR upper(left(trim(f.\"FKL17A\"),3)) ~ '%s' OR upper(left(trim(f.\"FKL18\"),3)) ~ '%s'))) prim
 FROM reguler.fkrtl f JOIN demo m ON (f.\"PSTV01\"::bigint)::text=m.pid
 WHERE f.year BETWEEN %d AND %d AND (upper(left(trim(f.\"FKL15A\"),3)) ~ '%s' OR upper(left(trim(f.\"FKL16\"),3)) ~ '%s'
   OR upper(left(trim(f.\"FKL17A\"),3)) ~ '%s' OR upper(left(trim(f.\"FKL18\"),3)) ~ '%s'
   OR (f.\"SDX\" IS NOT NULL AND upper(f.\"SDX\") ~ '(^|;)K0[0-9]|(^|;)K1[0-4]'))",
   DENT, DENT, DENT, DENT, DENT, DENT, DENT, YR_LO,YR_HI,DENT,DENT,DENT,DENT))
for(tb in fktp_tabs){
  dx <- if(has_col(tb,"FKP14A")) "upper(left(trim(f.\"FKP14A\"),3))" else "upper(left(trim(f.\"FKP15\"),3))"
  ex(sprintf("INSERT INTO dv SELECT m.pid, f.\"PSTV15\"::numeric, m.sex, m.birth,
     (EXTRACT(YEAR FROM f.date_kap)::int-EXTRACT(YEAR FROM m.birth)::int), m.seg, m.kelas, m.prov, m.kab,
     EXTRACT(YEAR FROM f.date_kap)::int, 'FKTP','fktp', NULL::numeric, NULL::int, NULL::text, %s, TRUE
   FROM reguler.%s f JOIN demo m ON (f.\"PSTV01\"::bigint)::text=m.pid
   WHERE EXTRACT(YEAR FROM f.date_kap) BETWEEN %d AND %d AND %s ~ '%s'", dx, tb, YR_LO, YR_HI, dx, DENT))
  lg("  + ",tb)
}
ex("CREATE INDEX ON dv(pid)"); ex("ANALYZE dv")
ndv <- fix64(q("SELECT count(*) n, count(DISTINCT pid) p FROM dv")); lg("dv rows ",ndv$n," pid ",ndv$p)

prov_lu <- tibble::tribble(~prov,~prov_name,~island,
 11,"Aceh","Sumatera",12,"Sumatera Utara","Sumatera",13,"Sumatera Barat","Sumatera",14,"Riau","Sumatera",15,"Jambi","Sumatera",
 16,"Sumatera Selatan","Sumatera",17,"Bengkulu","Sumatera",18,"Lampung","Sumatera",19,"Kep. Bangka Belitung","Sumatera",21,"Kepulauan Riau","Sumatera",
 31,"DKI Jakarta","Jawa",32,"Jawa Barat","Jawa",33,"Jawa Tengah","Jawa",34,"DI Yogyakarta","Jawa",35,"Jawa Timur","Jawa",36,"Banten","Jawa",
 51,"Bali","Bali-Nusra",52,"Nusa Tenggara Barat","Bali-Nusra",53,"Nusa Tenggara Timur","Bali-Nusra",
 61,"Kalimantan Barat","Kalimantan",62,"Kalimantan Tengah","Kalimantan",63,"Kalimantan Selatan","Kalimantan",64,"Kalimantan Timur","Kalimantan",65,"Kalimantan Utara","Kalimantan",
 71,"Sulawesi Utara","Sulawesi",72,"Sulawesi Tengah","Sulawesi",73,"Sulawesi Selatan","Sulawesi",74,"Sulawesi Tenggara","Sulawesi",75,"Gorontalo","Sulawesi",76,"Sulawesi Barat","Sulawesi",
 81,"Maluku","Maluku-Papua",82,"Maluku Utara","Maluku-Papua",91,"Papua Barat","Maluku-Papua",94,"Papua","Maluku-Papua")

A<-list(meta=list(built=as.character(Sys.time()), source="the BPJS Kesehatan sample database (BPJS_DB_NAME) reguler (sampel rumah tangga ~1%)",
  case_def="Kunjungan gigi/mulut = ICD-10 K00-K14 di FKL15A/FKL16/FKL17A/FKL18/SDX (FKRTL) atau FKP14A/FKP15 (FKTP). Tertimbang PSTV15.",
  years=sprintf("%d-%d",YR_LO,YR_HI), dv_rows=ndv$n, dv_pids=ndv$p))

A$cohort_flow <- fix64(q("SELECT
  (SELECT count(DISTINCT (\"PSTV01\"::bigint)::text) FROM reguler.member) member_all,
  (SELECT count(DISTINCT pid) FROM dv) dental_pts,
  (SELECT count(DISTINCT pid) FROM dv WHERE src='FKTP') fktp_pts,
  (SELECT count(DISTINCT pid) FROM dv WHERE src='FKRTL') fkrtl_pts,
  (SELECT count(DISTINCT pid) FROM dv WHERE src='FKRTL' AND prim) fkrtl_prim_pts,
  (SELECT count(DISTINCT pid) FROM dv WHERE src='FKRTL') - (SELECT count(DISTINCT pid) FROM dv WHERE src='FKRTL' AND prim) fkrtl_sdx_pts,
  (SELECT count(DISTINCT pid) FROM dv WHERE lvl='fkrtl_inp') inp_pts"))

## NEW (Review B / verification): FKRTL primary-dental vs SDX-only-dental split, weighted
A$fkrtl_split <- fix64(q("WITH p AS (SELECT pid, max(w) w, bool_or(prim) has_prim FROM dv WHERE src='FKRTL' GROUP BY pid)
  SELECT CASE WHEN has_prim THEN 'Gigi sebagai dx utama' ELSE 'Gigi hanya dx sekunder (SDX)' END grp,
   count(*) raw, round(sum(w)) wt FROM p GROUP BY 1 ORDER BY 1"))
## SDX-only primary-dx mix (what these patients were actually admitted for)
A$sdx_primary_mix <- fix64(q("WITH p AS (SELECT pid, bool_or(prim) has_prim FROM dv WHERE src='FKRTL' GROUP BY pid)
  SELECT d.code icd3, count(*) raw, round(sum(d.w)) wt
   FROM dv d JOIN p ON p.pid=d.pid AND NOT p.has_prim
   WHERE d.src='FKRTL' AND NOT d.prim AND d.code IS NOT NULL AND d.code<>'' GROUP BY d.code ORDER BY raw DESC LIMIT 10"))

## patient backbone
## age = age at FIRST dental visit (DISTINCT ON yr asc) to avoid the max(age) upward band-bias
## for patients seen across multiple years (children especially). prim_fkrtl flags >=1 primary-dental FKRTL.
pt <- fix64(q("WITH a0 AS (SELECT DISTINCT ON (pid) pid, age FROM dv WHERE age BETWEEN 0 AND 110 ORDER BY pid, yr ASC)
  SELECT d.pid, max(d.w) w, max(d.sex) sex, min(d.birth) birth, a0.age age,
  max(d.seg) seg, max(d.kelas) kelas, max(d.prov) prov, max(d.kab) kab,
  count(*) FILTER(WHERE d.lvl='fktp') n_fktp, count(*) FILTER(WHERE d.lvl='fkrtl_out') n_rjtl,
  count(*) FILTER(WHERE d.lvl='fkrtl_inp') n_ritl, sum(d.cost) total_cost,
  max((d.code~'^K02')::int) caries, max((d.code~'^K04')::int) pulp, max((d.code~'^K05')::int) perio,
  max((d.code~'^K01')::int) impacted, max((d.code~'^K00')::int) devel, max((d.code~'^K12')::int) stomat,
  max((d.src='FKRTL' AND d.prim)::int) prim_fkrtl, max((d.src='FKRTL')::int) any_fkrtl_flag
  FROM dv d LEFT JOIN a0 ON a0.pid=d.pid GROUP BY d.pid, a0.age"))
pt <- pt |> mutate(age=ifelse(age<0|age>110,NA,age),
  age_kat=cut(age,c(-Inf,4,11,17,44,64,Inf),labels=c("0-4","5-11","12-17","18-44","45-64","65+")),
  sex_lab=recode(sex,`1`="Laki-laki",`2`="Perempuan",.default="Tidak diketahui"),
  seg_lab=recode(seg,`1`="Bukan Pekerja",`2`="PBI APBN",`3`="PBI APBD",`4`="PBPU (Mandiri)",`5`="PPU",.default="Missing"),
  pbi=case_when(seg %in% c(2,3)~"PBI (Disubsidi)",seg %in% c(1,4,5)~"Non-PBI",TRUE~"Missing"),
  any_fktp=n_fktp>0, any_fkrtl=(n_rjtl+n_ritl)>0,
  island=coalesce(prov_lu$island[match(prov,prov_lu$prov)],"Tidak diketahui"))

## A burden
A$prev_year <- fix64(q("WITH v AS (SELECT pid,yr,max(w) w,bool_or(src='FKTP') f,bool_or(src='FKRTL') r FROM dv GROUP BY pid,yr)
  SELECT yr, round(sum(w)) wt_pts, count(*) raw_pts,
   round(sum(w) FILTER(WHERE f)) wt_fktp, round(sum(w) FILTER(WHERE r)) wt_fkrtl FROM v GROUP BY yr ORDER BY yr"))
A$util_year <- fix64(q("SELECT yr, lvl, count(*) raw, round(sum(w)) wt FROM dv GROUP BY yr,lvl ORDER BY yr,lvl")) |>
  mutate(level=recode(lvl,fktp="FKTP (Primer)",fkrtl_out="FKRTL Rawat Jalan",fkrtl_inp="FKRTL Rawat Inap"))
A$pyramid <- fix64(q("WITH p AS (SELECT pid,max(w) w,max(sex) sex,max(age) age FROM dv GROUP BY pid)
  SELECT CASE WHEN age>=75 THEN '75+' ELSE (floor(age/5)*5)::text||'-'||(floor(age/5)*5+4)::text END ageband, sex,
   count(*) raw, round(sum(w)) wt FROM p WHERE age BETWEEN 0 AND 110 AND sex IN (1,2) GROUP BY 1,2 ORDER BY 1,2"))
A$geo_prov <- pt |> filter(!is.na(prov)) |> count(prov,wt=w,name="wt_pts") |>
  left_join(count(filter(pt,!is.na(prov)),prov,name="raw_pts"),by="prov") |> left_join(prov_lu,by="prov") |>
  mutate(prov_name=coalesce(prov_name,"Tidak diketahui"),island=coalesce(island,"Tidak diketahui"),pct=round(100*wt_pts/sum(wt_pts),1)) |> arrange(desc(wt_pts))
A$geo_island <- A$geo_prov |> group_by(island) |> summarise(wt_pts=sum(wt_pts),raw_pts=sum(raw_pts),.groups="drop") |>
  mutate(pct=round(100*wt_pts/sum(wt_pts),1)) |> arrange(desc(wt_pts))

## B FKTP dental dx mix + coverage
A$fktp_dx_top <- fix64(q("SELECT code icd3, count(*) raw, round(sum(w)) wt FROM dv WHERE src='FKTP' AND code IS NOT NULL AND code<>'' GROUP BY code ORDER BY raw DESC LIMIT 14"))
A$fkrtl_dx_top <- fix64(q("SELECT code icd3, count(*) raw, round(sum(w)) wt FROM dv WHERE src='FKRTL' AND code IS NOT NULL AND code<>'' GROUP BY code ORDER BY raw DESC LIMIT 14"))
ptc <- pt |> mutate(grpc=case_when(any_fktp&any_fkrtl~"FKTP + FKRTL",any_fktp&!any_fkrtl~"FKTP saja",!any_fktp&any_fkrtl~"FKRTL saja",TRUE~"Lainnya"))
A$coverage <- ptc |> count(grpc,wt=w,name="wt") |> left_join(count(ptc,grpc,name="raw"),by="grpc") |> mutate(pct=round(100*wt/sum(wt),1)) |> arrange(desc(wt))
## condition mix (patient-level)
A$cond_mix <- tibble(
  kondisi=c("Karies gigi (K02)","Penyakit pulpa/periapikal (K04)","Gingiva/periodontal (K05)","Gigi terbenam/impaksi (K01)","Gangguan perkembangan gigi (K00)","Stomatitis (K12)"),
  n_pts=c(sum(pt$caries,na.rm=TRUE),sum(pt$pulp,na.rm=TRUE),sum(pt$perio,na.rm=TRUE),sum(pt$impacted,na.rm=TRUE),sum(pt$devel,na.rm=TRUE),sum(pt$stomat,na.rm=TRUE)),
  wt_pts=c(round(sum(pt$w[pt$caries>0],na.rm=TRUE)),round(sum(pt$w[pt$pulp>0],na.rm=TRUE)),round(sum(pt$w[pt$perio>0],na.rm=TRUE)),
           round(sum(pt$w[pt$impacted>0],na.rm=TRUE)),round(sum(pt$w[pt$devel>0],na.rm=TRUE)),round(sum(pt$w[pt$stomat>0],na.rm=TRUE)))) |>
  mutate(pct=round(100*n_pts/nrow(pt),1)) |> arrange(desc(n_pts))

## C FKRTL inpatient/oral surgery + cost; H economics
A$fkrtl_setting <- fix64(q("SELECT CASE WHEN lvl='fkrtl_inp' THEN 'Rawat Inap' ELSE 'Rawat Jalan' END setting, count(*) raw, round(sum(w)) wt FROM dv WHERE src='FKRTL' GROUP BY 1"))
## mean_cost = WEIGHTED mean per claim (sum(cost*w)/sum(w)) so it reconciles with total_bil (Review B fix)
A$cost_year <- fix64(q("SELECT yr, count(*) n_claims, round(sum(cost*w)/1e9,2) total_bil_idr, round(sum(cost*w)/sum(w)) mean_cost FROM dv WHERE src='FKRTL' AND cost IS NOT NULL GROUP BY yr ORDER BY yr"))
A$cost_total_bil <- round(sum(pt$total_cost*pt$w,na.rm=TRUE)/1e9,2)
A$cbg_top <- fix64(q("SELECT cbg, count(*) n_claims, round(sum(cost*w)/1e9,2) total_bil_idr, round(sum(cost*w)/sum(w)) mean_cost FROM dv WHERE src='FKRTL' AND cbg IS NOT NULL AND cbg<>'' GROUP BY cbg ORDER BY n_claims DESC LIMIT 12"))

## I equity (served rate per 1000 members by segment & province) + Table1
ex("DROP TABLE IF EXISTS genm")
ex("CREATE TEMP TABLE genm AS SELECT DISTINCT ON ((\"PSTV01\"::bigint)::text) (\"PSTV01\"::bigint)::text pid,
  \"PSTV15\"::numeric w,\"PSTV05\"::int sex,\"PSTV08\"::int seg,\"PSTV07\"::int kelas,\"PSTV09\"::int prov,
  (2024-EXTRACT(YEAR FROM \"PSTV03\"::date))::int age FROM reguler.member WHERE \"PSTV03\" IS NOT NULL ORDER BY (\"PSTV01\"::bigint)::text, member_year DESC NULLS LAST")
ex("ANALYZE genm")
A$genpop_prov <- fix64(q("SELECT prov, round(sum(w)) wt FROM genm WHERE prov IS NOT NULL GROUP BY prov"))
A$genpop_seg <- fix64(q("SELECT seg, round(sum(w)) wt FROM genm WHERE seg IN (1,2,3,4,5) GROUP BY seg"))
A$served_rate_prov <- A$geo_prov |> select(prov,prov_name,island,served_wt=wt_pts) |>
  left_join(A$genpop_prov |> select(prov,gp=wt),by="prov") |> filter(!is.na(gp)&gp>0&!is.na(prov_name)) |>
  mutate(rate_per1000=round(served_wt/gp*1000,1)) |> arrange(desc(rate_per1000))
seg_map<-c(`1`="Bukan Pekerja",`2`="PBI APBN",`3`="PBI APBD",`4`="PBPU (Mandiri)",`5`="PPU")
A$equity_segment <- pt |> filter(seg %in% 1:5) |> count(seg,wt=w,name="served_wt") |>
  left_join(A$genpop_seg|>select(seg,gp=wt),by="seg") |> mutate(segmen=seg_map[as.character(seg)],
    pbi=ifelse(seg %in% c(2,3),"PBI (disubsidi)","Non-PBI"), rate_per1000=round(served_wt/gp*1000,1)) |> arrange(desc(rate_per1000))
## Review B fix: exclude kab>=9900 (9999/9998 = 'tidak diketahui'; mod100=99 wrongly => Kota)
A$equity_urban <- pt |> filter(!is.na(kab) & kab<9900 & kab>=1100) |> mutate(urb=ifelse((kab %% 100)>=71,"Kota","Kabupaten")) |>
  group_by(urb) |> summarise(n=n(), served_wt=round(sum(w)), .groups="drop")
A$pt_n <- nrow(pt); A$pt_wt <- round(sum(pt$w))

## ============ ENRICHMENT BLOCK (deepening) ============
lg("ENRICH: condition-by-year / age / sex / setting / island / extraction / cost-percapita ...")

## --- E1 condition prevalence by YEAR (patient-year level, K02/K04/K05/K01/K00/K12) ---
A$cond_year <- fix64(q("WITH py AS (SELECT pid,yr,max(w) w,
   max((code~'^K02')::int) caries,max((code~'^K04')::int) pulp,max((code~'^K05')::int) perio,
   max((code~'^K01')::int) impacted,max((code~'^K00')::int) devel,max((code~'^K12')::int) stomat FROM dv GROUP BY pid,yr)
 SELECT yr,
  round(sum(w) FILTER(WHERE caries>0)) Karies,
  round(sum(w) FILTER(WHERE pulp>0)) Pulpa,
  round(sum(w) FILTER(WHERE perio>0)) Periodontal,
  round(sum(w) FILTER(WHERE impacted>0)) Impaksi,
  round(sum(w) FILTER(WHERE devel>0)) Perkembangan,
  round(sum(w) FILTER(WHERE stomat>0)) Stomatitis
 FROM py GROUP BY yr ORDER BY yr"))

## --- E2 late-care ratio K04/K02 by year (proxy perawatan terlambat) ---
A$latecare_year <- A$cond_year |> transmute(yr, karies, pulpa, ratio_pulp_caries=round(pulpa/karies,2))

## --- E3 condition mix by AGE BAND (patient-level) ---
band_lvls <- c("0-4","5-11","12-17","18-44","45-64","65+")
A$cond_age <- pt |> filter(!is.na(age_kat)) |> group_by(age_kat) |>
  summarise(Karies=round(sum(w[caries>0],na.rm=TRUE)), Pulpa=round(sum(w[pulp>0],na.rm=TRUE)),
    Periodontal=round(sum(w[perio>0],na.rm=TRUE)), Impaksi=round(sum(w[impacted>0],na.rm=TRUE)),
    Perkembangan=round(sum(w[devel>0],na.rm=TRUE)), total=round(sum(w)), .groups="drop") |>
  mutate(age_kat=factor(age_kat,levels=band_lvls)) |> arrange(age_kat)

## --- E4 condition mix by SEX (patient-level) ---
A$cond_sex <- pt |> filter(sex %in% c(1,2)) |> mutate(sl=ifelse(sex==1,"Laki-laki","Perempuan")) |> group_by(sl) |>
  summarise(Karies=round(sum(w[caries>0],na.rm=TRUE)), Pulpa=round(sum(w[pulp>0],na.rm=TRUE)),
    Periodontal=round(sum(w[perio>0],na.rm=TRUE)), Impaksi=round(sum(w[impacted>0],na.rm=TRUE)),
    total=round(sum(w)), .groups="drop")

## --- E5 utilisation by year x level (already util_year; add age-band utilisation) ---
A$util_ageband <- fix64(q("SELECT
   CASE WHEN age BETWEEN 0 AND 4 THEN '0-4' WHEN age BETWEEN 5 AND 11 THEN '5-11'
        WHEN age BETWEEN 12 AND 17 THEN '12-17' WHEN age BETWEEN 18 AND 44 THEN '18-44'
        WHEN age BETWEEN 45 AND 64 THEN '45-64' WHEN age>=65 THEN '65+' END ageband,
   lvl, count(*) raw, round(sum(w)) wt FROM dv WHERE age BETWEEN 0 AND 110 GROUP BY 1,2 ORDER BY 1,2")) |>
  filter(!is.na(ageband)) |> mutate(level=recode(lvl,fktp="FKTP",fkrtl_out="FKRTL Rawat Jalan",fkrtl_inp="FKRTL Rawat Inap"))

## --- E6 served patients by year x island (trend by island) ---
A$prev_year_island <- fix64(q("WITH v AS (SELECT pid,yr,max(w) w,max(prov) prov FROM dv GROUP BY pid,yr)
  SELECT yr, prov, round(sum(w)) wt FROM v WHERE prov IS NOT NULL GROUP BY yr,prov")) |>
  left_join(prov_lu |> select(prov,island), by="prov") |> mutate(island=coalesce(island,"Tidak diketahui")) |>
  group_by(yr,island) |> summarise(wt=sum(wt),.groups="drop")

## --- E7 served patients by year x segment (SES trend) ---
A$prev_year_seg <- fix64(q("WITH v AS (SELECT pid,yr,max(w) w,max(seg) seg FROM dv GROUP BY pid,yr)
  SELECT yr, seg, round(sum(w)) wt FROM v WHERE seg IN (1,2,3,4,5) GROUP BY yr,seg")) |>
  mutate(pbi=ifelse(seg %in% c(2,3),"PBI (disubsidi)","Non-PBI")) |>
  group_by(yr,pbi) |> summarise(wt=sum(wt),.groups="drop")

## --- E8 FKTP dx top by ISLAND (Jawa vs luar Jawa pattern) ---
A$fktp_dx_island <- {
  dvi <- fix64(q("SELECT code, prov, w FROM dv WHERE src='FKTP' AND code IS NOT NULL AND code<>''"))
  dvi |> left_join(prov_lu|>select(prov,island),by="prov") |> mutate(island=coalesce(island,"Tidak diketahui"),
    grp=ifelse(island=="Jawa","Jawa","Luar Jawa")) |>
    group_by(icd3=code,grp) |> summarise(wt=round(sum(w)),raw=n(),.groups="drop") |>
    group_by(grp) |> mutate(pct=round(100*wt/sum(wt),1)) |> ungroup()
}

## --- E9 extraction / oral-surgery proxy: inpatient + impaction (K01) + jaw (K10) ---
A$extraction_proxy <- fix64(q("WITH p AS (SELECT pid, max(w) w,
    max((code~'^K01')::int) impacted, max((code~'^K10')::int) jaw,
    max((lvl='fkrtl_inp')::int) inp, max((code~'^K04')::int) pulp FROM dv GROUP BY pid)
  SELECT
   round(sum(w) FILTER(WHERE impacted>0)) impaksi_wt,
   round(sum(w) FILTER(WHERE inp>0)) inap_wt,
   round(sum(w) FILTER(WHERE pulp>0)) pulpa_wt,
   round(sum(w) FILTER(WHERE jaw>0)) rahang_wt,
   round(sum(w)) total_wt FROM p"))
A$extraction_year <- fix64(q("WITH py AS (SELECT pid,yr,max(w) w,
    max((code~'^K01')::int) impacted, max((lvl='fkrtl_inp')::int) inp FROM dv GROUP BY pid,yr)
  SELECT yr, round(sum(w) FILTER(WHERE impacted>0)) impaksi_wt, round(sum(w) FILTER(WHERE inp>0)) inap_wt
  FROM py GROUP BY yr ORDER BY yr"))

## --- E10 cost per-capita by age band (FKRTL) ---
A$cost_age <- fix64(q("SELECT
   CASE WHEN age BETWEEN 0 AND 17 THEN '0-17' WHEN age BETWEEN 18 AND 44 THEN '18-44'
        WHEN age BETWEEN 45 AND 64 THEN '45-64' WHEN age>=65 THEN '65+' END ageband,
   count(*) n_claims, round(sum(cost*w)/1e9,2) total_bil, round(sum(cost*w)/sum(w)) cost_percapita
   FROM dv WHERE src='FKRTL' AND cost IS NOT NULL AND age BETWEEN 0 AND 110 GROUP BY 1 ORDER BY 1")) |>
  filter(!is.na(ageband))

## --- E11 cost by setting (rawat jalan vs inap) ---
A$cost_setting <- fix64(q("SELECT CASE WHEN lvl='fkrtl_inp' THEN 'Rawat Inap' ELSE 'Rawat Jalan' END setting,
   count(*) n_claims, round(sum(cost*w)/1e9,2) total_bil, round(sum(cost*w)/sum(w)) mean_cost
   FROM dv WHERE src='FKRTL' AND cost IS NOT NULL GROUP BY 1"))

## --- E12 served rate by URBAN (kota vs kab) using genm denominator ---
gen_urb <- fix64(q("SELECT CASE WHEN (\"PSTV10\"::int % 100)>=71 THEN 'Kota' ELSE 'Kabupaten' END urb, round(sum(\"PSTV15\"::numeric)) gp
   FROM (SELECT DISTINCT ON ((\"PSTV01\"::bigint)::text) \"PSTV01\",\"PSTV10\",\"PSTV15\" FROM reguler.member WHERE \"PSTV10\" IS NOT NULL AND \"PSTV10\"::int<9900 AND \"PSTV10\"::int>=1100 ORDER BY (\"PSTV01\"::bigint)::text, member_year DESC NULLS LAST) s GROUP BY 1"))
A$equity_urban_rate <- A$equity_urban |> left_join(gen_urb,by="urb") |> mutate(rate_per1000=round(served_wt/gp*1000,1))

## --- E13 child caries focus: served children 0-17 by year ---
A$child_year <- fix64(q("WITH py AS (SELECT pid,yr,max(w) w,max(age) age FROM dv GROUP BY pid,yr)
  SELECT yr, round(sum(w) FILTER(WHERE age BETWEEN 0 AND 17)) anak_wt,
   round(sum(w) FILTER(WHERE age BETWEEN 18 AND 110)) dewasa_wt FROM py WHERE age BETWEEN 0 AND 110 GROUP BY yr ORDER BY yr"))

## --- E14 top kabupaten/kota by served patients ---
A$top_kab <- pt |> filter(!is.na(kab)) |> count(kab,wt=w,name="wt") |>
  left_join(count(filter(pt,!is.na(kab)),kab,name="raw"),by="kab") |> arrange(desc(wt)) |> head(15)

## --- E15 visits per patient distribution ---
A$visits_per_pt <- pt |> mutate(nv=n_fktp+n_rjtl+n_ritl,
  nv_cat=cut(nv,c(0,1,2,3,5,Inf),labels=c("1","2","3","4-5","6+"))) |>
  filter(!is.na(nv_cat)) |> count(nv_cat,wt=w,name="wt") |>
  left_join(count(mutate(filter(pt,(n_fktp+n_rjtl+n_ritl)>0),nv=n_fktp+n_rjtl+n_ritl,nv_cat=cut(nv,c(0,1,2,3,5,Inf),labels=c("1","2","3","4-5","6+"))),nv_cat,name="raw"),by="nv_cat") |>
  mutate(pct=round(100*wt/sum(wt),1))

## --- E16 treatment-gap benchmark (SKI/Riskesdas/WHO literatur) ---
A$bench_gap <- tibble::tribble(
  ~indikator, ~nilai, ~sumber,
  "Prevalensi masalah gigi-mulut 12 bln", "57,6%", "Riskesdas 2018",
  "Menerima perawatan tenaga medis gigi (EMD)", "10,2%", "Riskesdas 2018",
  "Prevalensi karies aktif (DMF-T tinggi)", "45,3%", "Riskesdas 2018",
  "Rata-rata DMF-T penduduk Indonesia", "7,1", "Riskesdas 2018",
  "Anak menyikat gigi dengan benar", "2,8%", "Riskesdas 2018",
  "Target rasio dokter gigi WHO", "1:7.500", "WHO / Renstra")

## --- E17 ANNUAL served rate per 1.000 members (Review B fix: numerator & denominator both per-year) ---
## per-year unique dental patients (weighted) / per-year unique members (weighted, by member_year)
## member_year is a partition label (ranges like 2019-2020), not a single year, so the
## per-year denominator uses the cumulative weighted member snapshot (one DISTINCT pid),
## applied to every served year (matches the validated bundle).
gp_all <- as.numeric(q("SELECT round(sum(\"PSTV15\"::numeric)) gp FROM (SELECT DISTINCT ON ((\"PSTV01\"::bigint)::text) \"PSTV15\" FROM reguler.member WHERE \"PSTV03\" IS NOT NULL ORDER BY (\"PSTV01\"::bigint)::text, member_year DESC NULLS LAST) s")$gp)
served_year <- fix64(q("WITH v AS (SELECT pid,yr,max(w) w FROM dv GROUP BY pid,yr)
  SELECT yr, round(sum(w)) served_wt, count(*) raw FROM v GROUP BY yr ORDER BY yr"))
A$annual_rate <- served_year |> mutate(gp=gp_all) |>
  mutate(rate_per1000=ifelse(!is.na(gp)&gp>0, round(served_wt/gp*1000,1), NA_real_)) |> filter(!is.na(rate_per1000))
## cumulative (2015-2024 ever-served) rate per 1.000 of current (2024 snapshot) members, for honest contrast
A$genm_2024_wt <- as.numeric(q("SELECT round(sum(\"PSTV15\"::numeric)) gp FROM (SELECT DISTINCT ON ((\"PSTV01\"::bigint)::text) \"PSTV15\" FROM reguler.member WHERE \"PSTV03\" IS NOT NULL ORDER BY (\"PSTV01\"::bigint)::text, member_year DESC NULLS LAST) s")$gp)
A$rate_cumulative_per1000 <- round(A$pt_wt/A$genm_2024_wt*1000,1)

## --- E18 SDX-sensitivity: FKRTL patient count core (primary) vs inflated (incl SDX) ---
A$fkrtl_sens <- fix64(q("WITH p AS (SELECT pid, max(w) w, bool_or(prim) hp FROM dv WHERE src='FKRTL' GROUP BY pid)
  SELECT round(sum(w) FILTER(WHERE hp)) prim_wt, round(sum(w)) all_wt,
   round(sum(w))-round(sum(w) FILTER(WHERE hp)) sdx_wt FROM p"))

lg("ENRICH done")
## ====================================================

saveRDS(A, file.path(OUT,"dental_jkn_aggregates.rds"))
lg("SAVED bundle")
cat("\n== HEADLINES ==\n"); print(A$cohort_flow); print(A$coverage); print(A$cond_mix); print(A$fktp_dx_top)
cat("cost_total_bil(FKRTL):",A$cost_total_bil,"\n"); dbDisconnect(con); cat("DONE\n")
