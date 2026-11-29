# Step 11. Register of every number quoted in the text of the paper: each number is computed here from the aggregate tables (list A), the objects carried
# from the earlier edition and the claim rows, and registered once with num(key, value, text). The text reads the numbers as N$key$text, so no number in
# the text is typed by hand. External figures (global burden of disease) are registered with their source. The last block checks the statements of the text
# that rest on a comparison (a rise in every year, a rank), and the render stops if one does not hold. Reads R/01_bundle.R and R/08_text_helpers.R; writes
# nothing here (R/08_text_helpers.R writes outputs/_numbers.csv at the end of the render).

mil <- function(x, d = 2) paste0(f(x / 1e6, d), " million")
p1 <- function(x) pct(x, 1)
cnt <- function(x) f(x, 0)

# ---- external figures, with their sources ------------------------------------------------------------------------------------------
num("gbd_oral", 3.5e9, "3.5 billion")                    # Bernabe et al. 2020, abstract: 3.5 billion cases of oral conditions in 2017 (95% uncertainty interval 3.2 to 3.7 billion)
num("gbd_caries", 2.3e9, "2.3 billion")                  # Bernabe et al. 2020, abstract: 2.3 billion people with untreated caries in permanent teeth in 2017
num("rkd_problem", A$cascade_ski$pct[1], p1(A$cascade_ski$pct[1]))   # Riskesdas 2018: oral or dental problem in the previous 12 months (as printed in the earlier edition)
num("rkd_care", A$cascade_ski$pct[2], p1(A$cascade_ski$pct[2]))      # Riskesdas 2018: care from a dental health professional
bg <- setNames(gsub(",", ".", A$bench_gap$nilai, fixed = TRUE), A$bench_gap$indikator)
num("rkd_caries", as.numeric(sub("%", "", bg[["Prevalensi karies aktif (DMF-T tinggi)"]])), bg[["Prevalensi karies aktif (DMF-T tinggi)"]])
num("rkd_dmft", as.numeric(bg[["Rata-rata DMF-T penduduk Indonesia"]]), bg[["Rata-rata DMF-T penduduk Indonesia"]])

# ---- the cohort and the data ------------------------------------------------------------------------------------------------------
cf <- A$cohort_flow
num("n_cohort", A$pt_n, cnt(A$pt_n)); num("wt_cohort", A$pt_wt, mil(A$pt_wt, 1))
num("n_members_sample", cf$member_all, cnt(cf$member_all)); num("wt_members", A$genm_2024_wt, mil(A$genm_2024_wt, 1))
num("n_rows", A$meta$dv_rows, cnt(A$meta$dv_rows))
num("n_fktp_pts", cf$fktp_pts, cnt(cf$fktp_pts)); num("n_fkrtl_pts", cf$fkrtl_pts, cnt(cf$fkrtl_pts)); num("n_inp_pts", cf$inp_pts, cnt(cf$inp_pts))
sp <- A$fkrtl_split; sdx_wt <- sp$wt[grepl("SDX", sp$grp)]; sdx_n <- sp$raw[grepl("SDX", sp$grp)]
num("fkrtl_all_wt", sum(sp$wt), mil(sum(sp$wt))); num("sdx_pct", 100 * sdx_wt / sum(sp$wt), p1(100 * sdx_wt / sum(sp$wt)))
num("sdx_unclass_max", sdx_n, cnt(sdx_n)); num("sdx_unclass_pct", 100 * sdx_n / A$pt_n, p1(100 * sdx_n / A$pt_n))
A0 <- fix64(readRDS(BUNDLE))                               # the file as it stands, before the objects of the earlier edition replace its tables
num("k04_pts", A$cond_mix$n_pts[grepl("K04", A$cond_mix$kondisi)], cnt(A$cond_mix$n_pts[grepl("K04", A$cond_mix$kondisi)]))
num("k04_pts_live", A0$cond_mix$n_pts[grepl("K04", A0$cond_mix$kondisi)], cnt(A0$cond_mix$n_pts[grepl("K04", A0$cond_mix$kondisi)]))
ABSENT <- c("table1", "b_gatekeeping", "ref_gate", "ref_type", "ref_geo", "geo_resfac", "geo_outdistrict", "service_deserts", "cost_pareto", "repr_index",
            "ci_visits", "ci_fkrtl", "ses_gradient_fkrtl", "age_std_seg", "cascade_ski")
num("n_frozen_absent", sum(!ABSENT %in% names(A0)), cnt(sum(!ABSENT %in% names(A0))))
num("n_frozen_diff", length(FROZEN_FROM_PUBLISHED), cnt(length(FROZEN_FROM_PUBLISHED)))
num("n_frozen_all", sum(!ABSENT %in% names(A0)) + length(FROZEN_FROM_PUBLISHED), cnt(sum(!ABSENT %in% names(A0)) + length(FROZEN_FROM_PUBLISHED)))
num("gate_touch", A$b_gatekeeping$pct_touched_fktp, p1(A$b_gatekeeping$pct_touched_fktp)); num("gate_bypass", A$b_gatekeeping$pct_fkrtl_only, p1(A$b_gatekeeping$pct_fkrtl_only))
cv <- A$coverage; cvp <- function(g) cv$pct[cv$grpc == g]
num("cov_fktp_only", cvp("FKTP saja"), p1(cvp("FKTP saja"))); num("cov_both", cvp("FKTP + FKRTL"), p1(cvp("FKTP + FKRTL"))); num("cov_fkrtl_only", cvp("FKRTL saja"), p1(cvp("FKRTL saja")))
num("cov_hosp_any", cvp("FKTP + FKRTL") + cvp("FKRTL saja"), p1(cvp("FKTP + FKRTL") + cvp("FKRTL saja"))); num("cov_touch", 100 - cvp("FKRTL saja"), p1(100 - cvp("FKRTL saja")))

# ---- RQ1: patients served ---------------------------------------------------------------------------------------------------------
py <- A$prev_year; yv <- function(y, col = "wt_pts") py[[col]][py$yr == y]
for (y in c(15, 19, 20, 21, 22, 23, 24)) num(paste0("y", y), yv(2000 + y), mil(yv(2000 + y)))
num("fold", yv(2024) / yv(2015), f(yv(2024) / yv(2015), 1)); num("drop20", 100 * (1 - yv(2020) / yv(2019)), p1(100 * (1 - yv(2020) / yv(2019))))
num("y24_fktp", yv(2024, "wt_fktp"), mil(yv(2024, "wt_fktp"))); num("y24_fkrtl", yv(2024, "wt_fkrtl"), mil(yv(2024, "wt_fkrtl")))
num("raw15", yv(2015, "raw_pts"), cnt(yv(2015, "raw_pts"))); num("raw24", yv(2024, "raw_pts"), cnt(yv(2024, "raw_pts")))
ar <- A$annual_rate; rt_ <- function(y) ar$rate_per1000[ar$yr == y]
for (y in c(15, 19, 20, 21, 23, 24)) num(paste0("rate", y), rt_(2000 + y), f(rt_(2000 + y), 1))
num("cum_rate", A$rate_cumulative_per1000, f(A$rate_cumulative_per1000, 1))
u <- A$util_year; uv <- function(l, y) u$wt[u$lvl == l & u$yr == y]
t24 <- sum(u$wt[u$yr == 2024])
num("visit_fktp24", 100 * uv("fktp", 2024) / t24, p1(100 * uv("fktp", 2024) / t24)); num("visit_out24", 100 * uv("fkrtl_out", 2024) / t24, p1(100 * uv("fkrtl_out", 2024) / t24))
num("visit_inp24", 100 * uv("fkrtl_inp", 2024) / t24, p1(100 * uv("fkrtl_inp", 2024) / t24))
num("visit_fold_fktp", uv("fktp", 2024) / uv("fktp", 2015), f(uv("fktp", 2024) / uv("fktp", 2015), 1))
num("visit_fold_out", uv("fkrtl_out", 2024) / uv("fkrtl_out", 2015), f(uv("fkrtl_out", 2024) / uv("fkrtl_out", 2015), 1))
num("visit_fold_inp", uv("fkrtl_inp", 2024) / uv("fkrtl_inp", 2015), f(uv("fkrtl_inp", 2024) / uv("fkrtl_inp", 2015), 1))
ca <- A$cond_age; ca_tot <- sum(ca$total); ag <- function(k) 100 * ca$total[ca$age_kat == k] / ca_tot
num("age_1844", ag("18-44"), p1(ag("18-44"))); num("age_511", ag("5-11"), p1(ag("5-11")))
num("age_u18", ag("0-4") + ag("5-11") + ag("12-17"), p1(ag("0-4") + ag("5-11") + ag("12-17"))); num("age_65", ag("65+"), p1(ag("65+")))
cs <- A$cond_sex; num("female", 100 * cs$total[cs$sl == "Perempuan"] / sum(cs$total), p1(100 * cs$total[cs$sl == "Perempuan"] / sum(cs$total)))
t1 <- A$table1; t1v <- function(ch, col) t1[[col]][t1$Karakteristik == ch]
num("mem_u18", t1v("Usia 0-17 (%)", "Peserta JKN umum"), p1(t1v("Usia 0-17 (%)", "Peserta JKN umum"))); num("mem_65", t1v("Usia 65+ (%)", "Peserta JKN umum"), p1(t1v("Usia 65+ (%)", "Peserta JKN umum")))
num("mem_female", t1v("Perempuan (%)", "Peserta JKN umum"), p1(t1v("Perempuan (%)", "Peserta JKN umum"))); num("fkrtl_1844", t1v("Usia 18-44 (%)", "FKRTL"), p1(t1v("Usia 18-44 (%)", "FKRTL")))
gi <- A$geo_island; gip <- function(i) gi$pct[gi$island == i]
num("java_pts", gip("Jawa"), p1(gip("Jawa"))); num("sum_pts", gip("Sumatera"), p1(gip("Sumatera"))); num("sul_pts", gip("Sulawesi"), p1(gip("Sulawesi")))
num("kal_pts", gip("Kalimantan"), p1(gip("Kalimantan"))); num("bali_pts", gip("Bali-Nusra"), p1(gip("Bali-Nusra"))); num("mal_pts", gip("Maluku-Papua"), p1(gip("Maluku-Papua")))
srp <- A$served_rate_prov[A$served_rate_prov$prov_name != "Tidak diketahui", ]   # provinces with a name; the group of unknown residence is left out
jm <- 100 * sum(srp$gp[srp$island == "Jawa"]) / sum(srp$gp)
num("java_mem", jm, p1(jm)); mm <- 100 * sum(srp$gp[srp$island == "Maluku-Papua"]) / sum(srp$gp); num("mal_mem", mm, p1(mm))
gpv <- A$geo_prov; num("top3_prov", 100 * sum(head(gpv$wt_pts, 3)) / sum(gpv$wt_pts), p1(100 * sum(head(gpv$wt_pts, 3)) / sum(gpv$wt_pts)))

# ---- RQ2: primary care, diagnoses and visits ---------------------------------------------------------------------------------------
ft <- A$fktp_dx_top; ft_tot <- sum(u$wt[u$lvl == "fktp"]); fk <- function(k) p1(100 * ft$wt[ft$icd3 == k] / ft_tot)
num("k04_fktp", 100 * ft$wt[ft$icd3 == "K04"] / ft_tot, fk("K04")); num("k02_fktp", 100 * ft$wt[ft$icd3 == "K02"] / ft_tot, fk("K02"))
num("k05_fktp", 100 * ft$wt[ft$icd3 == "K05"] / ft_tot, fk("K05")); num("k00_fktp", 100 * ft$wt[ft$icd3 == "K00"] / ft_tot, fk("K00"))
fd <- A$fktp_dx_island; num("k04_java", fd$pct[fd$icd3 == "K04" & fd$grp == "Jawa"], p1(fd$pct[fd$icd3 == "K04" & fd$grp == "Jawa"]))
num("k04_off", fd$pct[fd$icd3 == "K04" & fd$grp == "Luar Jawa"], p1(fd$pct[fd$icd3 == "K04" & fd$grp == "Luar Jawa"]))
vp <- A$visits_per_pt; vpp <- function(k) vp$pct[vp$nv_cat == k]
num("one_visit", vpp("1"), p1(vpp("1"))); num("two_visit", vpp("2"), p1(vpp("2"))); num("three_visit", vpp("3"), p1(vpp("3"))); num("four5_visit", vpp("4-5"), p1(vpp("4-5"))); num("six_plus", vpp("6+"), p1(vpp("6+")))
pr <- A$visits_dx$profile; prg <- function(pat) pr[grepl(pat, pr$group, fixed = TRUE), ]
k01 <- prg("(K01)"); k04 <- prg("(K04)"); k12 <- prg("(K12)"); sdxr <- pr[pr$group == SDX_GROUP, ]
num("vd_k01_1", k01[["1"]], p1(k01[["1"]])); num("vd_k01_6", k01[["6+"]], p1(k01[["6+"]])); num("vd_k01_mean", k01$mean_visits, f(k01$mean_visits, 2))
num("vd_k04_1", k04[["1"]], p1(k04[["1"]])); num("vd_k04_6", k04[["6+"]], p1(k04[["6+"]])); num("vd_k04_early", k04$one_visit_early, p1(k04$one_visit_early))
num("vd_k12_1", k12[["1"]], p1(k12[["1"]])); num("vd_sdx_1", sdxr[["1"]], p1(sdxr[["1"]]))

# ---- RQ3: conditions ---------------------------------------------------------------------------------------------------------------
cm <- A$cond_mix; cmp <- function(k) cm$pct[grepl(k, cm$kondisi, fixed = TRUE)]
for (k in c("K00", "K01", "K02", "K04", "K05", "K12")) num(paste0("c_", tolower(k)), cmp(paste0("(", k, ")")), p1(cmp(paste0("(", k, ")"))))
lc <- A$latecare_year; num("ratio15", lc$ratio_pulp_caries[lc$yr == 2015], f(lc$ratio_pulp_caries[lc$yr == 2015], 2)); num("ratio24", lc$ratio_pulp_caries[lc$yr == 2024], f(lc$ratio_pulp_caries[lc$yr == 2024], 2))
cy <- A$cond_year; cyv <- function(col, y) cy[[col]][cy$yr == y]
num("pulp24", cyv("pulpa", 2024), mil(cyv("pulpa", 2024))); num("car24", cyv("karies", 2024), mil(cyv("karies", 2024)))
ey <- A$extraction_year; eyv <- function(col, y) ey[[col]][ey$yr == y]
num("imp_fold", eyv("impaksi_wt", 2024) / eyv("impaksi_wt", 2015), f(eyv("impaksi_wt", 2024) / eyv("impaksi_wt", 2015), 1))
num("pulp_fold", cyv("pulpa", 2024) / cyv("pulpa", 2015), f(cyv("pulpa", 2024) / cyv("pulpa", 2015), 1)); num("car_fold", cyv("karies", 2024) / cyv("karies", 2015), f(cyv("karies", 2024) / cyv("karies", 2015), 1))
cap_ <- function(col, k) 100 * ca[[col]][ca$age_kat == k] / ca$total[ca$age_kat == k]
num("dev_511", cap_("Perkembangan", "5-11"), p1(cap_("Perkembangan", "5-11"))); num("dev_1844", cap_("Perkembangan", "18-44"), p1(cap_("Perkembangan", "18-44")))
num("per_04", cap_("Periodontal", "0-4"), p1(cap_("Periodontal", "0-4"))); num("per_1844", cap_("Periodontal", "18-44"), p1(cap_("Periodontal", "18-44"))); num("per_65", cap_("Periodontal", "65+"), p1(cap_("Periodontal", "65+")))
num("imp_1844", cap_("Impaksi", "18-44"), p1(cap_("Impaksi", "18-44")))
csp <- function(col, s) 100 * cs[[col]][cs$sl == s] / cs$total[cs$sl == s]
num("pulp_f", csp("Pulpa", "Perempuan"), p1(csp("Pulpa", "Perempuan"))); num("pulp_m", csp("Pulpa", "Laki-laki"), p1(csp("Pulpa", "Laki-laki")))
num("imp_f", csp("Impaksi", "Perempuan"), p1(csp("Impaksi", "Perempuan"))); num("imp_m", csp("Impaksi", "Laki-laki"), p1(csp("Impaksi", "Laki-laki")))

# ---- RQ4: hospital care and referral ------------------------------------------------------------------------------------------------
hs <- A$fkrtl_setting; hso <- hs$wt[hs$setting == "Rawat Jalan"]; hsi <- hs$wt[hs$setting == "Rawat Inap"]
num("out_share", 100 * hso / (hso + hsi), p1(100 * hso / (hso + hsi))); num("inp_share", 100 * hsi / (hso + hsi), p1(100 * hsi / (hso + hsi)))
num("hosp_out_raw", hs$raw[hs$setting == "Rawat Jalan"], cnt(hs$raw[hs$setting == "Rawat Jalan"])); num("hosp_inp_raw", hs$raw[hs$setting == "Rawat Inap"], cnt(hs$raw[hs$setting == "Rawat Inap"]))
fh <- A$fkrtl_dx_top; fh_tot <- sum(hs$raw); fhp <- function(k) p1(100 * fh$raw[fh$icd3 == k] / fh_tot)
num("k04_hosp", 100 * fh$raw[fh$icd3 == "K04"] / fh_tot, fhp("K04")); num("k01_hosp", 100 * fh$raw[fh$icd3 == "K01"] / fh_tot, fhp("K01"))
num("k02_hosp", 100 * fh$raw[fh$icd3 == "K02"] / fh_tot, fhp("K02")); num("z09_hosp", 100 * fh$raw[fh$icd3 == "Z09"] / fh_tot, fhp("Z09"))
ex <- A$extraction_proxy; num("imp_pts", ex$impaksi_wt, mil(ex$impaksi_wt)); num("adm_pts", ex$inap_wt, mil(ex$inap_wt)); num("jaw_pts", ex$rahang_wt, mil(ex$rahang_wt))
num("imp21", eyv("impaksi_wt", 2021), cnt(eyv("impaksi_wt", 2021))); num("imp24", eyv("impaksi_wt", 2024), cnt(eyv("impaksi_wt", 2024)))
num("imp_rise21", eyv("impaksi_wt", 2024) / eyv("impaksi_wt", 2021), f(eyv("impaksi_wt", 2024) / eyv("impaksi_wt", 2021), 1))
num("all_rise21", yv(2024) / yv(2021), f(yv(2024) / yv(2021), 1))
num("adm15", eyv("inap_wt", 2015), cnt(eyv("inap_wt", 2015))); num("adm24", eyv("inap_wt", 2024), cnt(eyv("inap_wt", 2024)))
rg <- A$ref_gate; rgv <- function(l, y) rg$pct_gate[rg$lvl == l & rg$yr == y]
num("gate18", rgv("fkrtl_out", 2018), p1(rgv("fkrtl_out", 2018))); num("gate19", rgv("fkrtl_out", 2019), p1(rgv("fkrtl_out", 2019))); num("gate23", rgv("fkrtl_out", 2023), p1(rgv("fkrtl_out", 2023)))
num("gate_inp18", rgv("fkrtl_inp", 2018), p1(rgv("fkrtl_inp", 2018))); num("gate_inp23", rgv("fkrtl_inp", 2023), p1(rgv("fkrtl_inp", 2023)))
rf <- A$ref_type; rfp <- function(pat) rf$pct[grepl(pat, rf$referrer, fixed = TRUE)]
num("ref_klinik", rfp("Primary clinic"), p1(rfp("Primary clinic"))); num("ref_pusk", rfp("Puskesmas"), p1(rfp("Puskesmas"))); num("ref_hosp", rfp("Hospital"), p1(rfp("Hospital")))
num("ref_gp", rfp("GP/practice"), p1(rfp("GP/practice"))); num("ref_other", rfp("Other facility"), p1(rfp("Other facility")))
num("ref_same", A$ref_geo$pct_same_kab, p1(A$ref_geo$pct_same_kab)); num("ref_crosskab", A$ref_geo$pct_cross_kab, p1(A$ref_geo$pct_cross_kab)); num("ref_crossprov", A$ref_geo$pct_cross_prov, p1(A$ref_geo$pct_cross_prov))

# ---- RQ5: distance and service deserts -------------------------------------------------------------------------------------------------
num("res_same", A$geo_resfac$pct_same_kab, p1(A$geo_resfac$pct_same_kab)); num("res_crosskab", A$geo_resfac$pct_cross_kab, p1(A$geo_resfac$pct_cross_kab)); num("res_crossprov", A$geo_resfac$pct_cross_prov, p1(A$geo_resfac$pct_cross_prov))
rfi <- readRDS("data/dental_jkn_geo_resfac_island.rds")
nat <- tapply(rfi$wt, rfi$cat, sum) / sum(rfi$wt) * 100
num("isl_nat_same", nat[["same_kab"]], p1(nat[["same_kab"]])); num("isl_nat_crosskab", nat[["cross_kab"]], p1(nat[["cross_kab"]])); num("isl_nat_crossprov", nat[["cross_prov"]], p1(nat[["cross_prov"]]))
rfv <- function(isl, cat) rfi$pct[rfi$island == isl & rfi$cat == cat]
num("isl_java_same", rfv("Jawa", "same_kab"), p1(rfv("Jawa", "same_kab"))); num("isl_sum_same", rfv("Sumatera", "same_kab"), p1(rfv("Sumatera", "same_kab")))
num("isl_kal_same", rfv("Kalimantan", "same_kab"), p1(rfv("Kalimantan", "same_kab")))
num("isl_mal_prov", rfv("Maluku-Papua", "cross_prov"), p1(rfv("Maluku-Papua", "cross_prov"))); num("isl_java_prov", rfv("Jawa", "cross_prov"), p1(rfv("Jawa", "cross_prov")))
go <- A$geo_outdistrict; num("cp_mal", go$pct_cross_prov[go$island == "Maluku-Papua"], p1(go$pct_cross_prov[go$island == "Maluku-Papua"])); num("cp_java", go$pct_cross_prov[go$island == "Java"], p1(go$pct_cross_prov[go$island == "Java"]))
sd <- A$service_deserts; num("des_papua", sd$per_1000[sd$prov_name == "Papua"], f(sd$per_1000[sd$prov_name == "Papua"], 1))
num("des_best", max(srp$rate_per1000), f(max(srp$rate_per1000), 1)); num("prov_fold", max(srp$rate_per1000) / min(srp$rate_per1000), f(max(srp$rate_per1000) / min(srp$rate_per1000), 1))
srv <- function(p) srp$rate_per1000[srp$prov_name == p]; num("prov_kepri", srv("Kepulauan Riau"), f(srv("Kepulauan Riau"), 1)); num("prov_bali", srv("Bali"), f(srv("Bali"), 1))

# ---- RQ6: spending ---------------------------------------------------------------------------------------------------------------------------
co <- A$cost_year; cov_ <- function(y, col = "total_bil_idr") co[[col]][co$yr == y]
num("cost15_tn", cov_(2015) / 1000, f(cov_(2015) / 1000, 2)); num("cost20_tn", cov_(2020) / 1000, f(cov_(2020) / 1000, 2)); num("cost24_tn", cov_(2024) / 1000, f(cov_(2024) / 1000, 2))
num("cost_all_tn", A$cost_total_bil / 1000, f(A$cost_total_bil / 1000, 2)); num("cost_fold", cov_(2024) / cov_(2015), f(cov_(2024) / cov_(2015), 1))
num("cost24_raw", cov_(2024, "insample_bil_idr"), cnt(cov_(2024, "insample_bil_idr")))
cst <- A$cost_setting; cin <- cst[cst$setting == "Rawat Inap", ]; cou <- cst[cst$setting == "Rawat Jalan", ]
num("adm_claim_share", 100 * cin$n_claims / sum(cst$n_claims), p1(100 * cin$n_claims / sum(cst$n_claims))); num("adm_amt_share", 100 * cin$total_bil / sum(cst$total_bil), p1(100 * cin$total_bil / sum(cst$total_bil)))
num("out_amt_share", 100 * cou$total_bil / sum(cst$total_bil), p1(100 * cou$total_bil / sum(cst$total_bil)))
num("adm_mean", cin$mean_cost, cnt(cin$mean_cost)); num("out_mean", cou$mean_cost, cnt(cou$mean_cost)); num("adm_ratio", cin$mean_cost / cou$mean_cost, f(cin$mean_cost / cou$mean_cost, 1))
cag <- A$cost_age; num("age_cost_min", min(cag$cost_percapita), cnt(min(cag$cost_percapita))); num("age_cost_max", max(cag$cost_percapita), cnt(max(cag$cost_percapita)))
cb <- A$cbg_top; cbp <- cb[cb$cbg == "PROSEDUR PADA GIGI", ]; cbm <- cb[cb$cbg == "PENYAKIT MULUT DAN GIGI RINGAN", ]
num("cbg_proc_claims", cbp$n_claims, cnt(cbp$n_claims)); num("cbg_proc_bil", cbp$total_bil_idr, cnt(cbp$total_bil_idr)); num("cbg_proc_share", 100 * cbp$total_bil_idr / A$cost_total_bil, p1(100 * cbp$total_bil_idr / A$cost_total_bil))
num("cbg_mild_claims", cbm$n_claims, cnt(cbm$n_claims)); num("cbg_mild_mean", cbm$mean_cost, cnt(cbm$mean_cost)); num("cbg_mild_ratio", cbm$mean_cost / cbp$mean_cost, f(cbm$mean_cost / cbp$mean_cost, 1))
pa <- A$cost_pareto; for (k in c(1, 5, 10, 20, 50)) num(paste0("par", k), pa$share[pa$top_pct == k], p1(pa$share[pa$top_pct == k]))

# ---- RQ7: equity ------------------------------------------------------------------------------------------------------------------------------
eq <- A$equity_segment; eqv <- function(s) eq$rate_per1000[eq$segmen == s]
num("seg_ppu", eqv("PPU"), f(eqv("PPU"), 1)); num("seg_pbpu", eqv("PBPU (Mandiri)"), f(eqv("PBPU (Mandiri)"), 1)); num("seg_nw", eqv("Bukan Pekerja"), f(eqv("Bukan Pekerja"), 1))
num("seg_apbn", eqv("PBI APBN"), f(eqv("PBI APBN"), 1)); num("seg_apbd", eqv("PBI APBD"), f(eqv("PBI APBD"), 1)); num("seg_ratio", eqv("PPU") / eqv("PBI APBD"), f(eqv("PPU") / eqv("PBI APBD"), 1))
ur <- A$equity_urban_rate; num("urb_city", ur$rate_per1000[ur$urb == "Kota"], f(ur$rate_per1000[ur$urb == "Kota"], 1)); num("urb_kab", ur$rate_per1000[ur$urb == "Kabupaten"], f(ur$rate_per1000[ur$urb == "Kabupaten"], 1))
num("urb_ratio", ur$rate_per1000[ur$urb == "Kota"] / ur$rate_per1000[ur$urb == "Kabupaten"], f(ur$rate_per1000[ur$urb == "Kota"] / ur$rate_per1000[ur$urb == "Kabupaten"], 1))
ps <- A$prev_year_seg; psv <- function(g, y) ps$wt[ps$pbi == g & ps$yr == y]
num("pbi_fold", psv("PBI (disubsidi)", 2024) / psv("PBI (disubsidi)", 2015), f(psv("PBI (disubsidi)", 2024) / psv("PBI (disubsidi)", 2015), 1))
num("nonpbi_fold", psv("Non-PBI", 2024) / psv("Non-PBI", 2015), f(psv("Non-PBI", 2024) / psv("Non-PBI", 2015), 1))
ri <- A$repr_index; riv <- function(pat) ri$repr_index[grepl(pat, ri$segmen, fixed = TRUE)]
num("ri_apbn", riv("APBN"), f(riv("APBN"), 2)); num("ri_apbd", riv("APBD"), f(riv("APBD"), 2)); num("ri_ppu", riv("PPU"), f(riv("PPU"), 2)); num("ri_pbpu", riv("PBPU"), f(riv("PBPU"), 2))
pbi_m <- sum(ri$member_share[grepl("PBI", ri$segmen)]); pbi_s <- sum(ri$served_share[grepl("PBI", ri$segmen)])
num("pbi_mem_share", pbi_m, p1(pbi_m)); num("pbi_pts_share", pbi_s, p1(pbi_s))
num("ci_visits", A$ci_visits$CI, f(A$ci_visits$CI, 3)); num("ci_fkrtl", A$ci_fkrtl$CI, f(A$ci_fkrtl$CI, 3))
sg <- A$ses_gradient_fkrtl$table; sgv <- function(s) sg$pct_pos[sg$seg == s]
num("sg_nw", sgv("Non-worker"), p1(sgv("Non-worker"))); num("sg_pbpu", sgv("PBPU (self-paying)"), p1(sgv("PBPU (self-paying)"))); num("sg_ppu", sgv("PPU (salaried)"), p1(sgv("PPU (salaried)")))
num("sg_apbd", sgv("PBI APBD"), p1(sgv("PBI APBD"))); num("sg_apbn", sgv("PBI APBN"), p1(sgv("PBI APBN")))
num("chisq", A$ses_gradient_fkrtl$chisq, cnt(A$ses_gradient_fkrtl$chisq)); num("chisq_df", A$ses_gradient_fkrtl$df, cnt(A$ses_gradient_fkrtl$df)); num("cramer", A$ses_gradient_fkrtl$cramers_v, f(A$ses_gradient_fkrtl$cramers_v, 3))
asr <- A$age_std_seg; asv <- function(pat) asr$std_ratio[grepl(pat, asr$group, fixed = TRUE)]
num("asr_ppu", asv("PPU"), f(asv("PPU"), 3)); num("asr_apbd", asv("APBD"), f(asv("APBD"), 3)); num("asr_apbn", asv("APBN"), f(asv("APBN"), 3)); num("asr_pbpu", asv("PBPU"), f(asv("PBPU"), 3)); num("asr_nw", asv("Non-worker"), f(asv("Non-worker"), 3))

# ---- RQ8: the community ----------------------------------------------------------------------------------------------------------------------
num("served_pct", A$cascade_ski$pct[3], p1(A$cascade_ski$pct[3]))
num("gap_care", A$cascade_ski$gap_from_measured[2], f(A$cascade_ski$gap_from_measured[2], 1)); num("gap_served", A$cascade_ski$gap_from_measured[3], f(A$cascade_ski$gap_from_measured[3], 1))
num("val_n", nrow(A$validator), cnt(nrow(A$validator))); num("val_ok", sum(A$validator$status == "OK"), cnt(sum(A$validator$status == "OK")))

# ---- checks of the statements in the text that rest on a comparison; the render stops if one does not hold ---------------------------------------------
chk_text <- function(ok, what) if (!isTRUE(ok)) stop("A statement of the text does not hold: ", what, call. = FALSE)
chk_text(all(diff(lc$ratio_pulp_caries) > 0), "the ratio of pulp disease to caries rises every year")
chk_text(yv(2020) < yv(2019) && yv(2021) < yv(2019) && all(diff(py$wt_pts[py$yr >= 2021]) > 0), "fall in 2020 and 2021, rise afterwards")
chk_text(all(diff(ar$rate_per1000[ar$yr >= 2021]) > 0), "the annual rate rises from 2021")
chk_text(all(diff(co$total_bil_idr[co$yr >= 2020]) > 0), "the verified amount rises in each year after 2020")
isl_ok <- A$prev_year_island |> dplyr::filter(island != "Tidak diketahui", yr %in% c(2021, 2024)) |> tidyr::pivot_wider(names_from = yr, values_from = wt)
chk_text(all(isl_ok$`2024` > isl_ok$`2021`), "the number of patients rose in every island after 2021")
chk_text(all(ps$wt[ps$yr == 2024] > ps$wt[ps$yr == 2021]), "the number of patients rose in both groups of segments after 2021")
chk_text(psv("PBI (disubsidi)", 2024) / psv("PBI (disubsidi)", 2015) > psv("Non-PBI", 2024) / psv("Non-PBI", 2015), "the number among the subsidised members rose faster")
chk_text(all(cy$pulpa[cy$yr %in% 2022:2024] > cy$pulpa[cy$yr %in% 2021:2023]) && all(cy$karies[cy$yr %in% 2022:2024] > cy$karies[cy$yr %in% 2021:2023]), "conditions rise again from 2022")
chk_text(all(cs$Pulpa / cs$total > 0) && csp("Karies", "Perempuan") > csp("Karies", "Laki-laki") && csp("Pulpa", "Perempuan") > csp("Pulpa", "Laki-laki") &&
           csp("Periodontal", "Perempuan") > csp("Periodontal", "Laki-laki") && csp("Impaksi", "Perempuan") > csp("Impaksi", "Laki-laki"), "a larger share of women than of men has each of the four conditions")
chk_text(all(sort(srp$rate_per1000)[1:5] %in% srp$rate_per1000[srp$prov_name %in% c("Papua", "Maluku", "Nusa Tenggara Timur", "Papua Barat", "Maluku Utara", "Gorontalo")]), "five of the six lowest provinces are in the east")
chk_text(isTRUE(all.equal(min(srp$rate_per1000), sd$per_1000[sd$prov_name == "Papua"])), "the lowest province rate of the bundle is the rate of Papua in the table of service deserts")
chk_text(abs(nat[["same_kab"]] - A$geo_resfac$pct_same_kab) < 1.5 && abs(nat[["cross_prov"]] - A$geo_resfac$pct_cross_prov) < 1.5, "the extraction by island is within about one point of the printed table")
chk_text(sd$ratio_vs_best[sd$prov_name == "Papua"] == round(max(srp$rate_per1000) / min(srp$rate_per1000), 1), "the ratio of the highest to the lowest province")
chk_text(gip("Jawa") > jm && gip("Maluku-Papua") < mm, "Java holds a larger share of the patients than of the members, and Maluku and Papua a smaller share")
