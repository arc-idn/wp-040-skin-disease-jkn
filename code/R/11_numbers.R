# Step 11. The register of every number quoted in the text: each number is computed once from the tables of the analysis (A), the patients (pt) and the checks (CK),
# registered under a key with num(), and printed in the text by its key (N$key$text). The figures of other studies are registered here as well, with the source in the
# comment. Reads the objects of R/05_load.R to R/10_checks.R; writes nothing (R/07_text_helpers.R writes outputs/_numbers.csv at the end of the render).
cf <- A$cohort_flow; pv_ <- A$prev_year_total; ye <- function(d, y, col) d[[col]][d$yr == y]
rate_y <- function(y) per100k(ye(pv_, y, "wt_pts"), y)
tv <- function(level, col) { r <- A$table1[as.character(A$table1$level) == level, ]; stopifnot(nrow(r) == 1); r[[col]] }

# ---- other studies and regulations (the figure, then the source) --------------------------------------------------------------------------------------------
num("raff_adm", 650000, "650,000")                                  # Raff and Kroshinsky 2016: more than 650,000 admissions with cellulitis per year in the United States
num("bjorn_prev", 31.04, "31.0"); num("bjorn_ulcer", 11.80, "11.8")  # Bjornsdottir 2005: adjusted odds ratios, previous cellulitis; erosions or ulcers of the leg
num("muller_dm2", 1.33, "1.33")                                     # Muller 2005: adjusted odds ratio, bacterial skin and mucous membrane infection, type 2 diabetes against hypertension
num("armstrong_psor", 125, "125 million")                           # Armstrong and Read 2020: about 125 million people with psoriasis worldwide

# ---- the cohort ---------------------------------------------------------------------------------------------------------------------------------------
num("n_members", cf$member_cohort, f(cf$member_cohort, 0)); num("n_anyfkrtl", cf$any_fkrtl_claim, f(cf$any_fkrtl_claim, 0))
num("n_hosp_pts", cf$skin_dx_pts, f(cf$skin_dx_pts, 0)); num("n_fktp_pts", cf$fktp_skin_pts, f(cf$fktp_skin_pts, 0)); num("n_pat", cf$analytic_cohort, f(cf$analytic_cohort, 0))
n_both <- cf$skin_dx_pts + cf$fktp_skin_pts - cf$analytic_cohort
num("n_both_pts", n_both, f(n_both, 0)); num("n_fktp_only", cf$fktp_skin_pts - n_both, f(cf$fktp_skin_pts - n_both, 0))
num("hosp_share", 100 * cf$skin_dx_pts / cf$analytic_cohort, pct(100 * cf$skin_dx_pts / cf$analytic_cohort, 1))
num("wt_pat", sum(pt$w), f(sum(pt$w), 0))
num("n_fktp_claims", nrow(CL$ft), f(nrow(CL$ft), 0)); num("n_hosp_claims", nrow(CL$rtl), f(nrow(CL$rtl), 0)); num("n_pat_claims", nrow(CL$skinrtl), f(nrow(CL$skinrtl), 0))
num("w_members", sum(CL$ml$w) / 1e6, f(sum(CL$ml$w) / 1e6, 1)); num("djsn24", jkn24 / 1e6, f(jkn24 / 1e6, 2)); num("djsn15", denom$jkn[1] / 1e6, f(denom$jkn[1] / 1e6, 2))
num("w_ratio", 100 * sum(CL$ml$w) / jkn24, pct(100 * sum(CL$ml$w) / jkn24, 1))

# ---- the data checks (R/10_checks.R) ------------------------------------------------------------------------------------------------------------------
e <- CK$empty
for (y in c(2015, 2016, 2017, 2024)) num(paste0("empty", substr(y, 3, 4)), e[[3]][e$Year == as.character(y)], pct(e[[3]][e$Year == as.character(y)], 1))
for (y in c(2017, 2018)) num(paste0("refempty", substr(y, 3, 4)), e[[6]][e$Year == as.character(y)], pct(e[[6]][e$Year == as.character(y)], 1))
stopifnot(CK$n_nocost == 0); num("n_nocost", CK$n_nocost, f(CK$n_nocost, 0)); num("lead_share", CK$lead_share_claims, pct(CK$lead_share_claims, 1))

# ---- RQ1: patients per year, rates and periods ----------------------------------------------------------------------------------------------------------
for (y in c(2015, 2016, 2019, 2020, 2021, 2022, 2024)) num(paste0("y", substr(y, 3, 4)), ye(pv_, y, "wt_pts"), f(ye(pv_, y, "wt_pts"), 0))
for (y in c(2015, 2019, 2021, 2024)) num(paste0("rate", substr(y, 3, 4)), rate_y(y), f(rate_y(y), 0))
num("serve_one_in", 1e5 / rate_y(2024), f(1e5 / rate_y(2024), 0)); num("mem_rise", 100 * (jkn24 / denom$jkn[1] - 1), pct(100 * (jkn24 / denom$jkn[1] - 1), 1))
num("pat_rise", 100 * (ye(pv_, 2024, "wt_pts") / ye(pv_, 2015, "wt_pts") - 1), pct(100 * (ye(pv_, 2024, "wt_pts") / ye(pv_, 2015, "wt_pts") - 1), 1))
num("raw15", ye(pv_, 2015, "raw_pts"), f(ye(pv_, 2015, "raw_pts"), 0)); num("raw24", ye(pv_, 2024, "raw_pts"), f(ye(pv_, 2024, "raw_pts"), 0))
num("new16", A$incidence$wt_new[A$incidence$yr == 2016], f(A$incidence$wt_new[A$incidence$yr == 2016], 0)); num("new24", A$incidence$wt_new[A$incidence$yr == 2024], f(A$incidence$wt_new[A$incidence$yr == 2024], 0))
num("stable_n", A$stable_n, f(A$stable_n, 0))
for (y in c(2019, 2021, 2022)) num(paste0("stab", substr(y, 3, 4)), ye(A$stable_prev, y, "wt_pts"), f(ye(A$stable_prev, y, "wt_pts"), 0))
for (i in 1:4) num(paste0("p", i, "_rate"), A$period_patients$mean_annual_rate_per100k[i], f(A$period_patients$mean_annual_rate_per100k[i], 0))
pgd <- A$period_groups$pct[grepl("Dermatitis", A$period_groups$grp)]; pgi <- A$period_groups$pct[grepl("Skin Infections", A$period_groups$grp)]
num("pg_derm_min", min(pgd), pct(min(pgd), 1)); num("pg_derm_max", max(pgd), pct(max(pgd), 1)); num("pg_inf_first", pgi[1], pct(pgi[1], 1)); num("pg_inf_last", pgi[length(pgi)], pct(pgi[length(pgi)], 1))

# ---- RQ2: who the patients are ----------------------------------------------------------------------------------------------------------------------------
num("t1_age014", tv("0-14", "Overall"), pct(tv("0-14", "Overall"), 1)); num("gp_age014", tv("0-14", "GeneralPop"), pct(tv("0-14", "GeneralPop"), 1))
num("t1_age60", tv(">=60", "Overall"), pct(tv(">=60", "Overall"), 1)); num("gp_age60", tv(">=60", "GeneralPop"), pct(tv(">=60", "GeneralPop"), 1))
num("t1_female", tv("Female", "Overall"), pct(tv("Female", "Overall"), 1)); num("gp_female", tv("Female", "GeneralPop"), pct(tv("Female", "GeneralPop"), 1))
num("fkrtl_age60", tv(">=60", "FKRTL"), pct(tv(">=60", "FKRTL"), 1)); num("fktp_age60", tv(">=60", "FKTP"), pct(tv(">=60", "FKTP"), 1))
num("t1_ppu", tv("PPU", "Overall"), pct(tv("PPU", "Overall"), 1)); num("gp_ppu", tv("PPU", "GeneralPop"), pct(tv("PPU", "GeneralPop"), 1))
num("t1_apbd", tv("PBI APBD", "Overall"), pct(tv("PBI APBD", "Overall"), 1)); num("gp_apbd", tv("PBI APBD", "GeneralPop"), pct(tv("PBI APBD", "GeneralPop"), 1))
num("t1_cl3", tv("Class III", "Overall"), pct(tv("Class III", "Overall"), 1)); num("gp_cl3", tv("Class III", "GeneralPop"), pct(tv("Class III", "GeneralPop"), 1))
num("gp_mp", tv("Maluku-Papua", "GeneralPop"), pct(tv("Maluku-Papua", "GeneralPop"), 1))
gi_ <- A$geo_island; num("isl_java", gi_$pct[gi_$island == "Java"], pct(gi_$pct[gi_$island == "Java"], 1)); num("isl_mp", gi_$pct[gi_$island == "Maluku-Papua"], pct(gi_$pct[gi_$island == "Maluku-Papua"], 1))
num("prov_unknown", 100 * CK$prov_unknown_wt / sum(A$geo_prov$wt_pts), pct(100 * CK$prov_unknown_wt / sum(A$geo_prov$wt_pts), 1))
num("prov_unknown_raw", CK$prov_unknown_raw, f(CK$prov_unknown_raw, 0)); num("members99", CK$members99_wt, f(CK$members99_wt, 0))
num("prov99_raw", sum(A$geo_prov$raw_pts[A$geo_prov$prov %in% 99]), f(sum(A$geo_prov$raw_pts[A$geo_prov$prov %in% 99]), 0))
num("prov98_raw", sum(A$geo_prov$raw_pts[A$geo_prov$prov %in% 98]), f(sum(A$geo_prov$raw_pts[A$geo_prov$prov %in% 98]), 0))

# ---- RQ3: diagnostic groups, leprosy, chronic dermatitis, psoriasis -----------------------------------------------------------------------------------------
sp_ <- A$strata_patient; spg <- function(lab, col) sp_[[col]][as.character(sp_$grp) == lab]
for (k in list(c("g_derm", "Dermatitis & Eczema (L20-30)"), c("g_inf", "Skin Infections (L00-08)"), c("g_urt", "Urticaria (L50)"), c("g_oth", "Other Skin Disease (L60-99)"), c("g_psor", "Psoriasis (L40)"), c("g_lep", "Leprosy (A30)")))
  num(k[1], spg(k[2], "pct_w"), pct(spg(k[2], "pct_w"), 1))
num("g_derm_n", spg("Dermatitis & Eczema (L20-30)", "weighted"), f(spg("Dermatitis & Eczema (L20-30)", "weighted"), 0))
num("psor_grp_raw", spg("Psoriasis (L40)", "raw"), f(spg("Psoriasis (L40)", "raw"), 0)); num("lep_group_raw", spg("Leprosy (A30)", "raw"), f(spg("Leprosy (A30)", "raw"), 0))
lp_ <- A$leprosy
num("lep_any_raw", lp_$raw[1], f(lp_$raw[1], 0)); num("lep_withL_raw", lp_$raw[3], f(lp_$raw[3], 0)); num("lep_claims", lp_$raw[6], f(lp_$raw[6], 0)); num("lep_inp", lp_$raw[7], f(lp_$raw[7], 0)); num("lep_cost", lp_$wt[9], f(lp_$wt[9], 1))
cd_ <- A$chronic_derm
num("chr_derm_n", cd_$n_derm, f(cd_$n_derm, 0)); num("chr_n", cd_$n_chronic, f(cd_$n_chronic, 0)); num("chr_pct", cd_$pct, pct(cd_$pct, 1)); num("gap_median", A$visit_gap$median_gap, f(A$visit_gap$median_gap, 0))
num("ya1", A$years_active_dist$pct[A$years_active_dist$ya == 1], pct(A$years_active_dist$pct[A$years_active_dist$ya == 1], 1)); num("ya5", A$years_active_dist$pct[A$years_active_dist$ya == 5], pct(A$years_active_dist$pct[A$years_active_dist$ya == 5], 1))
num("chr_long", CK$chronic[[4]][2], pct(CK$chronic[[4]][2], 1))
pc_ <- A$psoriasis_care
num("psor_raw", pc_$n_psor, f(pc_$n_psor, 0)); num("psor_wt", pc_$wt_psor, f(pc_$wt_psor, 0)); num("psor_fkrtl", pc_$pct_fkrtl, pct(pc_$pct_fkrtl, 1)); num("psor_inp", pc_$pct_inp, pct(pc_$pct_inp, 1))
num("psor_chronic", pc_$pct_chronic, pct(pc_$pct_chronic, 1)); num("psor_median", pc_$median_cost, f(pc_$median_cost, 0)); num("psor_mean", pc_$mean_cost, f(pc_$mean_cost, 0))
num("psor_wt_share", 100 * pc_$wt_psor / sum(CL$ml$w), pct(100 * pc_$wt_psor / sum(CL$ml$w), 2))

# ---- RQ4: where the care is delivered -------------------------------------------------------------------------------------------------------------------------
cv_ <- A$coverage; cvp <- function(lab) cv_$pct[as.character(cv_$grpc) == lab]
num("cov_fktp", cvp("FKTP only"), pct(cvp("FKTP only"), 1)); num("cov_both", cvp("FKTP + FKRTL"), pct(cvp("FKTP + FKRTL"), 1)); num("cov_hosp", cvp("FKRTL only"), pct(cvp("FKRTL only"), 1))
t1_ <- function(lab, col) tv(lab, col)
num("t1_inf_fkrtl", t1_("Skin Infections (L00-08)", "FKRTL"), pct(t1_("Skin Infections (L00-08)", "FKRTL"), 1)); num("t1_inf_fktp", t1_("Skin Infections (L00-08)", "FKTP"), pct(t1_("Skin Infections (L00-08)", "FKTP"), 1))
num("t1_derm_fkrtl", t1_("Dermatitis & Eczema (L20-30)", "FKRTL"), pct(t1_("Dermatitis & Eczema (L20-30)", "FKRTL"), 1)); num("t1_derm_fktp", t1_("Dermatitis & Eczema (L20-30)", "FKTP"), pct(t1_("Dermatitis & Eczema (L20-30)", "FKTP"), 1))
fd_ <- A$fktp_dx; fds <- 100 * fd_$raw[as.character(fd_$grp) == "Dermatitis & Eczema (L20-30)"] / sum(fd_$raw); num("fktp_derm_share", fds, pct(fds, 1))
ss_ <- A$setting_split; sso <- ss_[as.character(ss_$setting) == "Outpatient (RJTL)", ]; ssi <- ss_[as.character(ss_$setting) == "Inpatient (RITL)", ]
num("out_raw", sso$raw, f(sso$raw, 0)); num("inp_raw", ssi$raw, f(ssi$raw, 0)); num("out_wt", sso$wt, f(sso$wt, 0)); num("inp_wt", ssi$wt, f(ssi$wt, 0))
num("out_share", 100 * sso$raw / (sso$raw + ssi$raw), pct(100 * sso$raw / (sso$raw + ssi$raw), 1)); num("inp_share_claims", 100 * ssi$raw / (sso$raw + ssi$raw), pct(100 * ssi$raw / (sso$raw + ssi$raw), 1))
lo_ <- A$los; lm <- sum(lo_$n_inp * lo_$mean_los) / sum(lo_$n_inp)
num("los_mean_all", lm, f(lm, 1)); num("los_inf_mean", lo_$mean_los[as.character(lo_$grp) == "Skin Infections (L00-08)"], f(lo_$mean_los[as.character(lo_$grp) == "Skin Infections (L00-08)"], 1))
num("los_lep_mean", lo_$mean_los[as.character(lo_$grp) == "Leprosy (A30)"], f(lo_$mean_los[as.character(lo_$grp) == "Leprosy (A30)"], 1))
lc_ <- A$los_class; num("los_a", lc_$mean_los[lc_$kelas_rs == "Hospital Class A"], f(lc_$mean_los[lc_$kelas_rs == "Hospital Class A"], 1)); num("los_d", lc_$mean_los[lc_$kelas_rs == "Hospital Class D"], f(lc_$mean_los[lc_$kelas_rs == "Hospital Class D"], 1))
ow_ <- A$ownership; owt <- sum(ow_$wt)
num("own_private", 100 * ow_$wt[ow_$owner == "Private"] / owt, pct(100 * ow_$wt[ow_$owner == "Private"] / owt, 1)); num("own_public", 100 * ow_$wt[ow_$owner == "Public"] / owt, pct(100 * ow_$wt[ow_$owner == "Public"] / owt, 1))
ey_ <- A$emergency_year; num("ed19", ye(ey_, 2019, "pct_igd"), pct(ye(ey_, 2019, "pct_igd"), 1)); num("ed24", ye(ey_, 2024, "pct_igd"), pct(ye(ey_, 2024, "pct_igd"), 1))

# ---- RQ5: referral and distance -----------------------------------------------------------------------------------------------------------------------------------
rr_ <- A$referral_rate_year
for (y in c(2018, 2019, 2020)) num(paste0("ref", substr(y, 3, 4)), ye(rr_, y, "pct_via_fktp"), pct(ye(rr_, y, "pct_via_fktp"), 1))
num("ref_min", min(rr_$pct_via_fktp[rr_$yr %in% 2019:2023]), pct(min(rr_$pct_via_fktp[rr_$yr %in% 2019:2023]), 1))
rt_ <- A$referrer_type; rtp <- function(lab) rt_$pct[as.character(rt_$perujuk) == lab]
num("refr_clinic", rtp("Primary Clinic"), pct(rtp("Primary Clinic"), 1)); num("refr_pusk", rtp("Community Health Centre (Puskesmas)"), pct(rtp("Community Health Centre (Puskesmas)"), 1))
num("refr_hosp", rtp("Hospital"), pct(rtp("Hospital"), 1)); num("refr_gp", rtp("General Practitioner"), pct(rtp("General Practitioner"), 1))
rg_ <- A$referral_geo
num("refgeo_cross", 100 * (rg_$cross_kab + rg_$cross_prov) / rg_$tot, pct(100 * (rg_$cross_kab + rg_$cross_prov) / rg_$tot, 1)); num("refgeo_prov", 100 * rg_$cross_prov / rg_$tot, pct(100 * rg_$cross_prov / rg_$tot, 1))
mf_ <- A$mf_geo; num("mf_prov", mf_$same_prov, pct(mf_$same_prov, 1)); num("mf_kab", mf_$same_kab, pct(mf_$same_kab, 1)); num("mf_tot", mf_$tot, f(mf_$tot, 0))
num("mf_jkt", A$mf_geo_prov$pct_same_kab[A$mf_geo_prov$prov == 31], pct(A$mf_geo_prov$pct_same_kab[A$mf_geo_prov$prov == 31], 1))

# ---- RQ6: severity, preventable admissions, outcomes and other diseases -------------------------------------------------------------------------------------------
as_ <- A$acsc_summary
num("acsc_pct", as_$pct_acsc, pct(as_$pct_acsc, 1)); num("acsc_adm", as_$raw_acsc_adm, f(as_$raw_acsc_adm, 0)); num("acsc_wt", as_$wt_acsc_adm, f(as_$wt_acsc_adm, 0))
num("acsc_all", as_$n_all_inp_adm, f(as_$n_all_inp_adm, 0)); num("acsc_pts", as_$n_acsc_pts, f(as_$n_acsc_pts, 0))
ay_ <- A$acsc_year; num("acsc15", ye(ay_, 2015, "pct_acsc_of_inp"), pct(ye(ay_, 2015, "pct_acsc_of_inp"), 1)); num("acsc24", ye(ay_, 2024, "pct_acsc_of_inp"), pct(ye(ay_, 2024, "pct_acsc_of_inp"), 1))
num("acsc_min", min(ay_$pct_acsc_of_inp), pct(min(ay_$pct_acsc_of_inp), 1)); num("acsc_lead_pct", CK$acsc[[4]][2], pct(CK$acsc[[4]][2], 1))
cs_ <- A$cellulitis_summary; cc_ <- A$cellulitis_cfr; ca_ <- A$cellulitis_cfr_age; cab <- function(b, col) ca_[[col]][ca_$age_band == b]
num("cell_pts", cs_$n_cell, f(cs_$n_cell, 0)); num("cell_inp_pct", cs_$pct_inp_of_cell, pct(cs_$pct_inp_of_cell, 1)); num("cfr_all", cc_$cfr_pct, pct(cc_$cfr_pct, 1))
num("cell_adm", cc_$n_adm, f(cc_$n_adm, 0)); num("cell_deaths", cc_$n_death, f(cc_$n_death, 0))
num("cfr_u45", cab("<45", "cfr_pct"), pct(cab("<45", "cfr_pct"), 1)); num("cfr_4559", cab("45-59", "cfr_pct"), pct(cab("45-59", "cfr_pct"), 1))
num("cfr_6074", cab("60-74", "cfr_pct"), pct(cab("60-74", "cfr_pct"), 1)); num("cfr_75", cab(">=75", "cfr_pct"), pct(cab(">=75", "cfr_pct"), 1))
num("cell_deaths_4559", cab("45-59", "n_death"), f(cab("45-59", "n_death"), 0)); num("cell_deaths_6074", cab("60-74", "n_death"), f(cab("60-74", "n_death"), 0))
cy_ <- A$cellulitis_year; num("cfr15", ye(cy_, 2015, "cfr"), pct(ye(cy_, 2015, "cfr"), 1)); num("cfr24", ye(cy_, 2024, "cfr"), pct(ye(cy_, 2024, "cfr"), 1))
num("cfr_lead", CK$cell[[4]][2], pct(CK$cell[[4]][2], 1)); num("cell_lead_n", CK$cell[[2]][2], f(CK$cell[[2]][2], 0))
dk_ <- A$dm_skininf_link
num("dm_pct", dk_$pct_dm, pct(dk_$pct_dm, 1)); num("inf_all", dk_$n_skininf, f(dk_$n_skininf, 0)); num("inf_dm", dk_$n_skininf_dm, f(dk_$n_skininf_dm, 0))
num("inf_hosp", CK$inf_hosp, f(CK$inf_hosp, 0)); num("dm_pct_h", CK$inf_dm_hosp_pct, pct(CK$inf_dm_hosp_pct, 1))
mo_ <- A$mort_overall; num("deaths_pstv18", mo_$deaths_pstv18, f(mo_$deaths_pstv18, 0)); num("crude_pct", mo_$crude_pct, pct(mo_$crude_pct, 2)); num("cfr_inp", A$cfr_inp$cfr_pct, pct(A$cfr_inp$cfr_pct, 2))
cm_ <- A$comorbid; cmv <- function(lab, col) cm_[[col]][as.character(cm_$komorbid) == lab]
num("cm_ht", cmv("Hypertension (I10-15)", "pct"), pct(cmv("Hypertension (I10-15)", "pct"), 1)); num("cm_dm", cmv("Diabetes (E10-14, skin-infection risk)", "pct"), pct(cmv("Diabetes (E10-14, skin-infection risk)", "pct"), 1))
nh <- sum(pt$any_fkrtl)
num("cm_ht_h", 100 * cmv("Hypertension (I10-15)", "n_pts") / nh, pct(100 * cmv("Hypertension (I10-15)", "n_pts") / nh, 1)); num("cm_dm_h", 100 * cmv("Diabetes (E10-14, skin-infection risk)", "n_pts") / nh, pct(100 * cmv("Diabetes (E10-14, skin-infection risk)", "n_pts") / nh, 1))
cn_ <- A$comorbid_count; for (k in c("0", "1", "2", "3+")) num(paste0("cc", sub("\\+", "", k)), cn_$pct[cn_$n_komorbid == k], pct(cn_$pct[cn_$n_komorbid == k], 1))

# ---- RQ7: cost ----------------------------------------------------------------------------------------------------------------------------------------------------------
co_ <- A$cost_year
num("cost24", ye(co_, 2024, "total_bil_idr"), f(ye(co_, 2024, "total_bil_idr"), 1)); num("cost15", ye(co_, 2015, "total_bil_idr"), f(ye(co_, 2015, "total_bil_idr"), 1))
num("cost_total_tn", A$cost_total_bil / 1000, f(A$cost_total_bil / 1000, 1))
num("mean15", ye(co_, 2015, "mean_cost"), f(ye(co_, 2015, "mean_cost"), 0)); num("mean24", ye(co_, 2024, "mean_cost"), f(ye(co_, 2024, "mean_cost"), 0))
num("med15", ye(co_, 2015, "median_cost"), f(ye(co_, 2015, "median_cost"), 0)); num("med24", ye(co_, 2024, "median_cost"), f(ye(co_, 2024, "median_cost"), 0))
num("inp_cost_bn", A$inp_cost_total_bil, f(A$inp_cost_total_bil, 0)); num("inp_cost_share", 100 * A$inp_cost_total_bil / A$cost_total_bil, pct(100 * A$inp_cost_total_bil / A$cost_total_bil, 1))
cs2 <- A$cost_setting; csv <- function(lab, col) cs2[[col]][as.character(cs2$kategori) == lab]
num("cost_inf_inp", csv("Inpatient other skin infection", "total_bil_idr"), f(csv("Inpatient other skin infection", "total_bil_idr"), 0)); num("cost_cell", csv("Inpatient cellulitis (L03)", "total_bil_idr"), f(csv("Inpatient cellulitis (L03)", "total_bil_idr"), 0))
num("cost_out", csv("Skin-disease outpatient", "total_bil_idr"), f(csv("Skin-disease outpatient", "total_bil_idr"), 0)); num("cost_out_mean", csv("Skin-disease outpatient", "mean_cost"), f(csv("Skin-disease outpatient", "mean_cost"), 0))
num("cost_cell_mean", csv("Inpatient cellulitis (L03)", "mean_cost"), f(csv("Inpatient cellulitis (L03)", "mean_cost"), 0))
cg_ <- A$cost_group; cgv <- function(lab, col) cg_[[col]][as.character(cg_$grp) == lab]; cgt <- sum(cg_$total_bil_idr)
num("cg_inf", cgv("Skin Infections (L00-08)", "total_bil_idr"), f(cgv("Skin Infections (L00-08)", "total_bil_idr"), 0)); num("cg_inf_share", 100 * cgv("Skin Infections (L00-08)", "total_bil_idr") / cgt, pct(100 * cgv("Skin Infections (L00-08)", "total_bil_idr") / cgt, 1))
num("cg_oth", cgv("Other Skin Disease (L60-99)", "total_bil_idr"), f(cgv("Other Skin Disease (L60-99)", "total_bil_idr"), 0)); num("cg_derm", cgv("Dermatitis & Eczema (L20-30)", "total_bil_idr"), f(cgv("Dermatitis & Eczema (L20-30)", "total_bil_idr"), 0))
num("cg_derm_claims", cgv("Dermatitis & Eczema (L20-30)", "n_claims"), f(cgv("Dermatitis & Eczema (L20-30)", "n_claims"), 0)); num("cg_derm_mean", cgv("Dermatitis & Eczema (L20-30)", "mean_cost"), f(cgv("Dermatitis & Eczema (L20-30)", "mean_cost"), 0))
num("cg_inf_mean", cgv("Skin Infections (L00-08)", "mean_cost"), f(cgv("Skin Infections (L00-08)", "mean_cost"), 0))
num("cg_psor", cgv("Psoriasis (L40)", "total_bil_idr"), f(cgv("Psoriasis (L40)", "total_bil_idr"), 0)); num("cg_lep", cgv("Leprosy (A30)", "total_bil_idr"), f(cgv("Leprosy (A30)", "total_bil_idr"), 0))
cb_ <- A$cbg_top
num("cbg1_bn", cb_$total_bil_idr[1], f(cb_$total_bil_idr[1], 0)); num("cbg1_n", cb_$n_claims[1], f(cb_$n_claims[1], 0))
num("cbg3_bn", cb_$total_bil_idr[3], f(cb_$total_bil_idr[3], 0)); num("cbg3_n", cb_$n_claims[3], f(cb_$n_claims[3], 0)); num("cbg3_mean", cb_$mean_cost[3], f(cb_$mean_cost[3], 0))
for (k in c(1, 5, 10, 20)) num(paste0("par", k), A$pareto$spend_share[A$pareto$top_pct == k], pct(A$pareto$spend_share[A$pareto$top_pct == k], 1))
num("cost_all_bn", CK$cost_all_bil, f(CK$cost_all_bil, 1)); num("cost_lead_bn", CK$cost_lead_bil, f(CK$cost_lead_bil, 1)); num("cost_lead_share", 100 * CK$cost_lead_bil / CK$cost_all_bil, pct(100 * CK$cost_lead_bil / CK$cost_all_bil, 1))

# ---- RQ8: equity ------------------------------------------------------------------------------------------------------------------------------------------------------------
ri_ <- A$repr_index; rv <- function(lab) ri_$repr[as.character(ri_$level) == lab]
num("ri_ppu", rv("PPU"), f(rv("PPU"), 2)); num("ri_apbd", rv("PBI APBD"), f(rv("PBI APBD"), 2)); num("ri_mp", rv("Maluku-Papua"), f(rv("Maluku-Papua"), 2)); num("ri_java", rv("Java"), f(rv("Java"), 2))
sr_ <- A$served_rate_prov[!grepl("diketahui|unknown", A$served_rate_prov$prov_name, ignore.case = TRUE), ]
stopifnot(sr_$prov_name[which.max(sr_$rate_per100k)] == "Aceh", sr_$prov_name[which.min(sr_$rate_per100k)] == "Papua")
num("prov_hi", max(sr_$rate_per100k), f(max(sr_$rate_per100k), 0)); num("prov_lo", min(sr_$rate_per100k), f(min(sr_$rate_per100k), 0)); num("prov_ratio", max(sr_$rate_per100k) / min(sr_$rate_per100k), f(max(sr_$rate_per100k) / min(sr_$rate_per100k), 1))
si_ <- A$served_rate_island; num("isl_rate_java", si_$rate_per100k[si_$island == "Java"], f(si_$rate_per100k[si_$island == "Java"], 0)); num("isl_rate_mp", si_$rate_per100k[si_$island == "Maluku-Papua"], f(si_$rate_per100k[si_$island == "Maluku-Papua"], 0))
num("icl_nonpbi", icl$r_nonpbi, f(icl$r_nonpbi, 1)); num("icl_pbi", icl$r_pbi, f(icl$r_pbi, 1)); num("icl_agg", icl$icl_aggregate, f(icl$icl_aggregate, 2)); num("icl_pbpu", icl$icl_pbpu, f(icl$icl_pbpu, 2))
num("ci", ci$CI, sprintf("%+.3f", ci$CI))
sg_ <- A$ses_gradient; num("seg_ppu", sg_$rate_per1000[sg_$segmen == "PPU"], f(sg_$rate_per1000[sg_$segmen == "PPU"], 1)); num("seg_apbd", sg_$rate_per1000[sg_$segmen == "PBI APBD"], f(sg_$rate_per1000[sg_$segmen == "PBI APBD"], 1))
sp2 <- A$ses_gradient_psor; pr <- function(s) sp2$rate_per100k[sp2$segmen == s]
num("psor_pbpu", pr("PBPU (Self-paying)"), f(pr("PBPU (Self-paying)"), 1)); num("psor_apbn", pr("PBI APBN"), f(pr("PBI APBN"), 1))
ratios <- c(pr("PPU") / pr("PBI APBD"), pr("PPU") / pr("PBI APBN"), pr("PBPU (Self-paying)") / pr("PBI APBD"), pr("PBPU (Self-paying)") / pr("PBI APBN"))
num("psor_ratio_lo", min(ratios), f(min(ratios), 1)); num("psor_ratio_hi", max(ratios), f(max(ratios), 1))

# ---- the statements of the text that rest on an order or a direction (the render stops when one fails) -------------------------------------------------------
stopifnot(which.max(pv_$wt_pts) == 10, pv_$wt_pts[6] < pv_$wt_pts[5], pv_$wt_pts[7] < pv_$wt_pts[6], rate_y(2023) > rate_y(2019), rate_y(2021) < rate_y(2019),
          which.min(ay_$pct_acsc_of_inp) == 3, all(diff(co_$total_bil_idr)[-c(1, 5)] > 0), diff(co_$total_bil_idr)[1] < 0, diff(co_$total_bil_idr)[5] < 0,
          cab(">=75", "cfr_pct") == max(ca_$cfr_pct), cab("<45", "cfr_pct") == min(ca_$cfr_pct), cab("60-74", "cfr_pct") < cab("45-59", "cfr_pct"),
          cm_$komorbid[1] == "Hypertension (I10-15)", cm_$komorbid[2] == "Diabetes (E10-14, skin-infection risk)",
          tv("0-14", "Overall") > tv("0-14", "GeneralPop"), tv(">=60", "Overall") < tv(">=60", "GeneralPop"), tv("PPU", "Overall") > tv("PPU", "GeneralPop"), tv("PBI APBD", "Overall") < tv("PBI APBD", "GeneralPop"),
          tv("Skin Infections (L00-08)", "FKRTL") > tv("Skin Infections (L00-08)", "FKTP"), tv(">=60", "FKRTL") > tv(">=60", "FKTP"),
          si_$island[which.max(si_$rate_per100k)] == "Java", si_$island[si_$island != "Unknown"][which.min(si_$rate_per100k[si_$island != "Unknown"])] == "Maluku-Papua",
          sg_$segmen[which.max(sg_$rate_per1000)] == "PPU", sg_$segmen[which.min(sg_$rate_per1000)] == "PBI APBD",
          cgv("Skin Infections (L00-08)", "total_bil_idr") == max(cg_$total_bil_idr), min(rr_$pct_via_fktp[rr_$yr %in% 2019:2023]) > 60, max(rr_$pct_via_fktp[rr_$yr %in% 2019:2023]) == ye(rr_, 2020, "pct_via_fktp"),
          A$strata_patient$pct_w[1] > 60, sum(A$ownership$wt[A$ownership$owner == "Private"]) > sum(A$ownership$wt[A$ownership$owner == "Public"]), mean(A$referral_geo$same_kab / A$referral_geo$tot) > 0.5,
          all(A$cellulitis_year$cfr[A$cellulitis_year$yr == 2015] > A$cellulitis_year$cfr[A$cellulitis_year$yr == 2024]),
          min(A$emergency_year$pct_igd[A$emergency_year$yr >= 2019]) == ye(ey_, 2024, "pct_igd"), A$mf_geo_prov$pct_same_kab[A$mf_geo_prov$prov == 31] == min(A$mf_geo_prov$pct_same_kab[A$mf_geo_prov$prov < 95]))

# ---- counts for the revision history -----------------------------------------------------------------------------------------------------------------------------
num("n_refs", length(grep("^@", readLines("references.bib"))), as.character(length(grep("^@", readLines("references.bib")))))
num("n_exh", nrow(read.csv(file.path("data", "exhibit_map.csv"))), as.character(nrow(read.csv(file.path("data", "exhibit_map.csv")))))
