# Step 10. Checks of the data and sizing of the choices of the analysis (the data chapter and Appendix A.1): the share of hospital claims with an empty field by
# year, the preventable-admission measure and the cellulitis case fatality on the published scope and on the claims whose leading diagnosis is the condition,
# the other diseases on two denominators, the amount verified in claims whose leading diagnosis is a skin code, the follow-up of the chronic-pattern measure, the
# patients without a named province and the weights of the sample against the totals of the national social security council.
# Reads the objects of R/05_load.R (A, CL) and R/06_house.R; writes the csv files outputs/tables/check_*.csv. Nothing here changes a table of the analysis.
CK <- list()
blank <- function(x) is.na(x) | trimws(as.character(x)) == ""
rt0 <- as.data.frame(CL$rtl)                      # the hospital claims that carry a skin code or A30 (the claims of the analysis)
sk0 <- as.data.frame(CL$skinrtl)                  # all hospital claims of the patients with a hospital claim
yrs <- 2015:2024
lead3 <- function(d) {                            # leading diagnosis of a claim: the first non-empty of the four main fields, as three characters
  x <- ifelse(!blank(d$FKL15A), d$FKL15A, ifelse(!blank(d$FKL16), d$FKL16, ifelse(!blank(d$FKL17A), d$FKL17A, d$FKL18)))
  toupper(substr(trimws(x), 1, 3)) }
lead_rt <- lead3(rt0)
lead_is_case <- !is.na(lead_rt) & grepl(CL$CASE_RX, lead_rt)             # the leading diagnosis of the claim is a skin code or A30

# ---- fields that are empty, by year of the claim ----------------------------------------------------------------------------------------
CK$empty <- data.frame(
  Year = as.character(yrs),
  `Hospital claims with a skin code (sample)` = as.numeric(table(factor(rt0$year, yrs))),
  `First diagnosis field empty (%)` = vapply(yrs, function(y) 100 * mean(blank(rt0$FKL15A[rt0$year == y])), 0),
  `Third diagnosis field empty (%)` = vapply(yrs, function(y) 100 * mean(blank(rt0$FKL17A[rt0$year == y])), 0),
  `Secondary diagnoses empty (%)` = vapply(yrs, function(y) 100 * mean(blank(rt0$SDX[rt0$year == y])), 0),
  `Referral number empty (%)` = vapply(yrs, function(y) 100 * mean(blank(sk0$FKP02[sk0$year == y])), 0),
  check.names = FALSE)
utils::write.csv(CK$empty, file.path(OUT_DIR, "tables", "check_empty.csv"), row.names = FALSE)
CK$n_nocost <- sum(is.na(rt0$FKL48) | rt0$FKL48 <= 0)
CK$n_hosp_claims <- nrow(rt0); CK$n_pat_claims <- nrow(sk0)
CK$lead_share_claims <- 100 * mean(lead_is_case)
CK$lead_empty_share <- 100 * mean(is.na(lead_rt))

# ---- preventable skin-infection admissions: the published definition against the leading diagnosis -----------------------------------------
inp_c <- rt0$FKL10 %in% 2
ac_pub  <- CL$mh$acsc[CL$mh$src == "FKRTL"]
CK$acsc <- data.frame(Definition = c("Used in the paper: an L00 to L08 code in the first or the second diagnosis field", "Leading diagnosis (first non-empty main field) is L00 to L08"),
  `Admissions with a skin code (sample)` = sum(inp_c), `Preventable admissions (sample)` = c(sum(ac_pub), sum(inp_c & !is.na(lead_rt) & grepl("^L0[0-8]", lead_rt))), check.names = FALSE)
CK$acsc[["Share of the admissions (%)"]] <- round(100 * CK$acsc[[3]] / CK$acsc[[2]], 1)
utils::write.csv(CK$acsc, file.path(OUT_DIR, "tables", "check_acsc.csv"), row.names = FALSE)

# ---- case fatality of the admissions with cellulitis: the published scope against the claims whose leading diagnosis is cellulitis -------------
cel_any <- inp_c & CL$mh$is_cell[CL$mh$src == "FKRTL"]
cel_lead <- inp_c & !is.na(lead_rt) & lead_rt == "L03"
CK$cell <- data.frame(Scope = c("Used in the paper: an L03 code in any diagnosis field", "Leading diagnosis (first non-empty main field) is L03"),
  `Admissions (sample)` = c(sum(cel_any), sum(cel_lead)), `Deaths in hospital (sample)` = c(sum(cel_any & rt0$FKL14 %in% 3), sum(cel_lead & rt0$FKL14 %in% 3)), check.names = FALSE)
CK$cell[["Case fatality (%)"]] <- round(100 * CK$cell[[3]] / CK$cell[[2]], 1)
utils::write.csv(CK$cell, file.path(OUT_DIR, "tables", "check_cellulitis.csv"), row.names = FALSE)

# ---- the other diseases on two denominators -------------------------------------------------------------------------------------------------
n_hosp <- sum(pt$any_fkrtl)
cmb <- A$comorbid
CK$comorb <- data.frame(Disease = dl(cmb$komorbid), `Patients with the disease (sample)` = cmb$n_pts,
                        `Per cent of all patients` = round(100 * cmb$n_pts / nrow(pt), 1),
                        `Per cent of patients with a hospital claim` = round(100 * cmb$n_pts / n_hosp, 1), check.names = FALSE)
CK$n_hosp_pts <- n_hosp
utils::write.csv(CK$comorb, file.path(OUT_DIR, "tables", "check_comorb.csv"), row.names = FALSE)

# ---- the verified amount by the field that carries the code ---------------------------------------------------------------------------------
amt <- ifelse(rt0$FKL48 > 0, rt0$FKL48, NA_real_) * rt0$PSTV15
CK$cost_lead_bil <- sum(amt[lead_is_case], na.rm = TRUE) / 1e9; CK$cost_all_bil <- sum(amt, na.rm = TRUE) / 1e9
CK$cost_by_lead <- data.frame(Scope = c("All hospital claims that carry a skin code (as used in the paper)", "Claims whose leading diagnosis is a skin code"),
                              `Claims (sample)` = c(nrow(rt0), sum(lead_is_case)), `Verified amount (IDR billion, weighted)` = round(c(CK$cost_all_bil, CK$cost_lead_bil), 1),
                              `Share of the amount (%)` = round(100 * c(1, CK$cost_lead_bil / CK$cost_all_bil), 1), check.names = FALSE)
utils::write.csv(CK$cost_by_lead, file.path(OUT_DIR, "tables", "check_cost_lead.csv"), row.names = FALSE)

# ---- the chronic pattern for patients with a long follow-up --------------------------------------------------------------------------------------
dpt <- pt[pt$any_derm, ]
CK$chronic <- data.frame(Scope = c("All patients with dermatitis or eczema (as used in the paper)", "Patients first seen in 2015 to 2019 (at least five years of follow-up)"),
  `Patients (sample)` = c(nrow(dpt), sum(dpt$first_yr <= 2019)), `Active in two or more years (sample)` = c(sum(dpt$chronic), sum(dpt$chronic[dpt$first_yr <= 2019])), check.names = FALSE)
CK$chronic[["Share (%)"]] <- round(100 * CK$chronic[[3]] / CK$chronic[[2]], 1)
utils::write.csv(CK$chronic, file.path(OUT_DIR, "tables", "check_chronic.csv"), row.names = FALSE)

# ---- patients without a named province and the code system of the province names ------------------------------------------------------------------
gp <- A$geo_prov
CK$prov_unknown_raw <- sum(gp$raw_pts[gp$prov_name %in% c("Unknown", "Tidak diketahui")]); CK$prov_unknown_wt <- sum(gp$wt_pts[gp$prov_name %in% c("Unknown", "Tidak diketahui")])
CK$prov98_raw <- sum(gp$raw_pts[gp$prov %in% 95:98], na.rm = TRUE)
CK$members99_wt <- sum(A$genpop_prov$wt[A$genpop_prov$prov == 99])

# ---- weights: the members of the sample against the totals of the national social security council --------------------------------------------
CK$members_wt <- sum(CL$ml$w); CK$members_raw <- sum(CL$ml$n)
utils::write.csv(data.frame(Measure = c("Members of the sample (weighted)", "Members in the totals of the council, 2024", "Ratio"),
                            Value = c(CK$members_wt, jkn24, CK$members_wt / jkn24)), file.path(OUT_DIR, "tables", "check_weights.csv"), row.names = FALSE)

# ---- patients with a skin infection and a diabetes code: all patients with a skin infection against the patients with a hospital claim ----------------
CK$inf_all <- A$dm_skininf_link$n_skininf; CK$inf_dm <- A$dm_skininf_link$n_skininf_dm
CK$inf_hosp <- sum(pt$any_skininf & pt$any_fkrtl)
CK$inf_dm_hosp_pct <- round(100 * CK$inf_dm / CK$inf_hosp, 1)
