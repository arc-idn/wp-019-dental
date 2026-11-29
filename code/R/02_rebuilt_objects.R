## R/02_rebuilt_objects.R: the objects of the 3 July 2026 edition that the aggregate bundle does not hold or does not reproduce.
## The edition added the referral, geography, Table 1, gatekeeping, Pareto and formal-equity exhibits from a later bundle that was not kept, and the
## script that built them is lost (see README). Each object is frozen from the exhibit the 3 July edition printed (data/frozen/published_2026-07-03/,
## the values as printed, to the digits printed), except the consistency validator (Table Q.1), which is recomputed from the bundle and these objects.
## Reads:  data/frozen/published_2026-07-03/*.csv, the bundle A.  Adds to A: table1, b_gatekeeping, ref_gate, ref_type, ref_geo, geo_resfac, geo_outdistrict,
##         service_deserts, cost_pareto, repr_index, ci_visits, ci_fkrtl, ses_gradient_fkrtl, age_std_seg, cascade_ski, validator; cost_year$insample_bil_idr.
##         Replaces (see the end of this file): cond_mix, cond_year, latecare_year, cond_age, cond_sex, fkrtl_dx_top, extraction_proxy, extraction_year,
##         fkrtl_split, sdx_primary_mix, whose values in the bundle of 5 October 2026 differ from the 3 July edition.
FRZ <- "data/frozen/published_2026-07-03"
frz <- function(id) {                      # one frozen exhibit by table id ("D.5"), read as printed
  f <- list.files(FRZ, pattern = paste0("^Table_", gsub(".", "\\.", id, fixed = TRUE), "_"), full.names = TRUE)
  if (length(f) != 1) stop("Frozen exhibit for Table ", id, " not found in ", FRZ)
  read.csv(f, check.names = FALSE, stringsAsFactors = FALSE)
}
## Table L0.5 (Table 1): characteristic, FKTP, FKRTL, all dental patients, general JKN members; labels back in the engine's Indonesian strings
T1_ID <- c("Female (%)" = "Perempuan (%)", "Age 0-17 (%)" = "Usia 0-17 (%)", "Age 18-44 (%)" = "Usia 18-44 (%)", "Age 45-64 (%)" = "Usia 45-64 (%)",
           "Age 65+ (%)" = "Usia 65+ (%)", "PBI/subsidised (%)" = "PBI/disubsidi (%)", "Urban/City (%)" = "Perkotaan/Kota (%)")
t1 <- frz("L0.5")
A$table1 <- data.frame(Karakteristik = unname(T1_ID[t1[[1]]]), FKTP = t1[[2]], FKRTL = t1[[3]],
                       `Semua pasien gigi` = t1[[4]], `Peserta JKN umum` = t1[[5]], check.names = FALSE)
## Gatekeeping (Figure B3): shares printed in the 3 July text and figure (96.8% touch FKTP, 3.2% hospital only)
A$b_gatekeeping <- list(pct_touched_fktp = 96.8, pct_fkrtl_only = 3.2)
## Table D.5: FKP02 referral gate by year and setting
d5 <- frz("D.5")
A$ref_gate <- data.frame(lvl = ifelse(grepl("Inpatient", d5$Setting), "fkrtl_inp", "fkrtl_out"), yr = d5$Year, n = d5$Episodes,
                         n_gate = d5[["With FKP02 link"]], pct_gate = d5[["% referred"]])
## Table D.6: referrer type (FKL28)
d6 <- frz("D.6")
A$ref_type <- data.frame(referrer = d6[[1]], raw = d6$Sample, wt = d6$Weighted, pct = d6[["%"]])
## Tables D.7 and E.1: referral and residence geography, shares of FKRTL episodes
d7 <- frz("D.7"); A$ref_geo <- list(pct_same_kab = d7[[2]][1], pct_cross_kab = d7[[2]][2], pct_cross_prov = d7[[2]][3])
e1 <- frz("E.1"); A$geo_resfac <- list(pct_same_kab = e1[[2]][1], pct_cross_kab = e1[[2]][2], pct_cross_prov = e1[[2]][3])
## Table E.2: cross-province service by residence island
e2 <- frz("E.2")
A$geo_outdistrict <- data.frame(island = e2[[1]], n = e2$Episodes, cross_prov = e2[["Cross-province"]], pct_cross_prov = e2[["% cross-province"]])
## Table E.3: the twelve provinces with the lowest served rate
e3 <- frz("E.3")
A$service_deserts <- data.frame(prov_name = e3$Province, island = e3$Island, served_wt = e3[["Served (weighted)"]],
                                member_wt = e3[["JKN members (weighted)"]], per_1000 = e3[["per 1,000"]], ratio_vs_best = e3[["Ratio vs best"]])
## Table H.5: spending concentration
h5 <- frz("H.5"); A$cost_pareto <- data.frame(top_pct = h5[[1]], share = h5[[2]])
## Table H.1: the raw in-sample spending column (billion Rp, printed to whole billions)
h1 <- frz("H.1"); A$cost_year$insample_bil_idr <- h1[["Raw in-sample (billion Rp)"]][match(A$cost_year$yr, h1$Year)]
## Table I.8: representation index by segment
i8 <- frz("I.8")
A$repr_index <- data.frame(segmen = i8$Segment, served_wt = i8[["Served (weighted)"]], member_wt = i8[["Members (weighted)"]],
                           served_share = i8[["Served share (%)"]], member_share = i8[["Member share (%)"]], repr_index = i8[["Representation index"]])
## Table I.9: concentration indices (3 decimals as printed)
i9 <- frz("I.9"); A$ci_visits <- list(CI = i9[[2]][1]); A$ci_fkrtl <- list(CI = i9[[2]][2])
## Table I.10 and the figure subtitle: SES gradient in hospital referral (chi-square 6245, df 4, Cramer V 0.127 as printed)
i10 <- frz("I.10")
A$ses_gradient_fkrtl <- list(table = data.frame(seg = i10$Segment, n = i10$Sample, pct_pos = i10[["% referred to FKRTL"]]),
                             chisq = 6245, df = 4, p_value = 0, cramers_v = 0.127)   # p printed as 0e+00 (below machine precision); the chart text now reads p<0.001
## Table I.11: age-standardised ratio by segment
i11 <- frz("I.11")
A$age_std_seg <- data.frame(group = i11$Segment, crude_n = i11[["Patients (weighted)"]], std_ratio = i11[["Age-std ratio"]])
## Table J.2: cascade against Riskesdas 2018; step and source strings back in the engine's Indonesian text (the chunks translate them)
CASC_ID <- c("Oral-dental problem, 12 mo (Riskesdas 2018)" = "Bermasalah gigi-mulut 12 bln (Riskesdas 2018)",
             "Received dental professional care/EMD (Riskesdas 2018)" = "Menerima perawatan tenaga medis gigi/EMD (Riskesdas 2018)",
             "Served within JKN, dental (annual, proxy)" = "Terlayani JKN gigi (tahunan, proksi)")
CASCSRC_ID <- c("Riskesdas 2018 (oral-dental problem, past 12 months)" = "Riskesdas 2018 (masalah gigi-mulut 12 bln terakhir)",
                "Riskesdas 2018 (received care from a dental health professional, EMD)" = "Riskesdas 2018 (menerima perawatan dari tenaga medis gigi, EMD)",
                "JKN regular (per 1,000 members / 10, annual served proxy)" = "JKN reguler (per 1.000 peserta / 10, proksi terlayani tahunan)")
j2 <- frz("J.2")
A$cascade_ski <- data.frame(step = factor(unname(CASC_ID[j2$Step]), levels = unname(CASC_ID[j2$Step])), pct = j2[["% of population"]],
                            gap_from_measured = j2[["Gap from problem (pp)"]], source = unname(CASCSRC_ID[j2$Source]))

## Table Q.1: the nine arithmetic checks, recomputed from the bundle and the objects above (strings in the engine's Indonesian text)
chk <- function(check, obs, exp, ok) data.frame(check = check, observed = obs, expected = exp, status = ifelse(ok, "OK", "FLAG"), stringsAsFactors = FALSE)
cf_ <- A$cohort_flow
cum <- A$cost_pareto$share
A$validator <- rbind(
  chk("Pasien gigi >= pasien rawat inap", as.character(cf_$dental_pts), as.character(cf_$inp_pts), cf_$dental_pts >= cf_$inp_pts),
  chk("Jumlah (FKTP + FKRTL) pasien >= total unik", as.character(cf_$fktp_pts + cf_$fkrtl_pts), as.character(cf_$dental_pts), (cf_$fktp_pts + cf_$fkrtl_pts) >= cf_$dental_pts),
  chk("Cakupan % (FKTP/FKRTL/keduanya) jumlah ~100", as.character(round(sum(A$coverage$pct))), "100", abs(sum(A$coverage$pct) - 100) < 1),
  chk("Pareto biaya monoton naik (kumulatif)", as.character(as.integer(all(diff(cum) >= 0))), "1", all(diff(cum) >= 0)),
  chk("Pareto share dalam [0,100]", as.character(max(cum)), "100", all(cum >= 0 & cum <= 100)),
  chk("Representasi indeks segmen dalam (0,5)", as.character(round(max(A$repr_index$repr_index), 2)), "1", all(A$repr_index$repr_index > 0 & A$repr_index$repr_index < 5)),
  chk("Geografi rujukan same_kab+cross_kab+cross_prov ~100", as.character(round(A$ref_geo$pct_same_kab + A$ref_geo$pct_cross_kab + A$ref_geo$pct_cross_prov)), "100",
      abs(A$ref_geo$pct_same_kab + A$ref_geo$pct_cross_kab + A$ref_geo$pct_cross_prov - 100) < 1),
  chk("Kaskade Riskesdas monoton menurun (bermasalah>=EMD>=terlayani)", as.character(as.integer(all(diff(A$cascade_ski$pct) <= 0))), "1", all(diff(A$cascade_ski$pct) <= 0)),
  chk("Indeks Konsentrasi utilisasi dalam [-1,1]", as.character(round(A$ci_visits$CI, 2)), "0", abs(A$ci_visits$CI) <= 1))

## ---- Objects the bundle holds: kept when the bundle reproduces the 3 July edition, frozen from it when it does not ----
## Two runs of the engine exist for 5 October 2026: the file dental_jkn_aggregates.rds written at 07:00 (built 06:58, before the FKL16 rule was final) and the
## OneDrive set-aside copy dental_jkn_aggregates-safeBackup-0001.rds written at 07:04 (built 07:03, the run in engine.log). The 07:04 copy reproduces
## the 3 July split of hospital patients (70,012 dental in the admission diagnosis, 10,252 only in a secondary diagnosis) and eight of the ten exhibits below; the
## 07:00 file does not. For each exhibit below the report compares the bundle with the 3 July values (the columns and rows printed) and keeps the bundle when they
## are equal, otherwise it uses the 3 July values as printed. Either way the numbers shown are those of the 3 July edition.
FROZEN_FROM_PUBLISHED <- character()
keep_or_freeze <- function(name, frozen, cols, n = nrow(frozen)) {
  cur <- A[[name]]
  same <- !is.null(cur) && nrow(cur) >= n && all(cols %in% names(cur)) &&
    isTRUE(all.equal(as.data.frame(cur)[seq_len(n), cols, drop = FALSE], as.data.frame(frozen)[seq_len(n), cols, drop = FALSE], check.attributes = FALSE, tolerance = 0))
  if (!same) { A[[name]] <<- frozen; FROZEN_FROM_PUBLISHED <<- c(FROZEN_FROM_PUBLISHED, name) }
}
COND_ID <- function(x) names(CONDMIX_EN)[match(x, CONDMIX_EN)]
c1 <- frz("C.1")
keep_or_freeze("cond_mix", data.frame(kondisi = COND_ID(c1$Condition), n_pts = c1$Sample, wt_pts = c1$Weighted, pct = c1[["%"]], stringsAsFactors = FALSE),
               c("kondisi", "n_pts", "wt_pts", "pct"))
c3 <- frz("C.3")
cy <- data.frame(yr = c3$Year, karies = c3$Caries, pulpa = c3$Pulp, periodontal = c3$Periodontal, impaksi = c3$Impaction,
                 perkembangan = c3$Developmental, stomatitis = c3$Stomatitis)
keep_or_freeze("cond_year", cy, names(cy))
c4 <- frz("C.4")
ca <- tibble::tibble(age_kat = factor(c4[["Age group"]], levels = c("0-4", "5-11", "12-17", "18-44", "45-64", "65+")), Karies = c4$Caries, Pulpa = c4$Pulp,
                     Periodontal = c4$Periodontal, Impaksi = c4$Impaction, Perkembangan = c4$Developmental, total = c4$Total)
keep_or_freeze("cond_age", ca, setdiff(names(ca), "age_kat"))
c5 <- frz("C.5")
cs <- tibble::tibble(sl = ifelse(c5$Sex == "Male", "Laki-laki", "Perempuan"), Karies = c5$Caries, Pulpa = c5$Pulp, Periodontal = c5$Periodontal,
                     Impaksi = c5$Impaction, total = c5$Total)
keep_or_freeze("cond_sex", cs, setdiff(names(cs), "sl"))
d2 <- frz("D.2")
keep_or_freeze("fkrtl_dx_top", data.frame(icd3 = d2[["ICD-10"]], raw = d2[["Visits (sample)"]], wt = d2[["Visits (weighted)"]]), c("icd3", "raw", "wt"))
d3 <- frz("D.3")
ep <- data.frame(impaksi_wt = d3$Weighted[grepl("Impaction", d3$Category)], inap_wt = d3$Weighted[grepl("inpatient", d3$Category)],
                 pulpa_wt = d3$Weighted[grepl("Pulp", d3$Category)], rahang_wt = d3$Weighted[grepl("Jaw", d3$Category)], total_wt = A$pt_wt)
keep_or_freeze("extraction_proxy", ep, names(ep))
d4 <- frz("D.4")
keep_or_freeze("extraction_year", data.frame(yr = d4$Year, impaksi_wt = d4[["Impaction (K01)"]], inap_wt = d4[["Dental inpatient"]]), c("yr", "impaksi_wt", "inap_wt"))
l3 <- frz("L0.3")
keep_or_freeze("fkrtl_split", data.frame(grp = names(SDX_EN)[match(l3[[1]], SDX_EN)], raw = l3$Sample, wt = l3$Weighted, stringsAsFactors = FALSE), c("grp", "raw", "wt"))
l4 <- frz("L0.4")
keep_or_freeze("sdx_primary_mix", data.frame(icd3 = l4[[1]], raw = l4[[3]], wt = l4[[4]]), c("icd3", "raw", "wt"))
A$latecare_year <- data.frame(yr = A$cond_year$yr, karies = A$cond_year$karies, pulpa = A$cond_year$pulpa,
                              ratio_pulp_caries = round(A$cond_year$pulpa / A$cond_year$karies, 2))
message("Exhibits taken from the 3 July edition because the bundle differs: ", if (length(FROZEN_FROM_PUBLISHED)) toString(FROZEN_FROM_PUBLISHED) else "none")
