# Step 12. Companion workbook: one workbook of the numbers behind the exhibits (outputs/skin_disease_tables_EN.xlsx, one sheet for each exhibit, with the 46 sheet
# names and in the order of the workbook of edition 3) and one csv for each sheet in outputs/tables/. Reads the list XL filled by addXL() in the chunks of the paper;
# writes the workbook and the csv files. The checks of R/13_check_edition3.R read the workbook.
SHEET_ORDER <- c("F0_cohort_flow", "F0_leprosy", "Table1_characteristics", "A1_served_prev_per100k", "A2_stable_cohort", "A3_diagnostic_subgroups", "A4_age_sex", "A4_age_dist",
  "A5_geo_island", "A5_geo_prov", "A6_period_patients", "A6_period_groups", "A6_period_care", "B1_coverage", "B2_fktp_dx", "C1_setting", "C2_los_group", "C2_los_class",
  "C3_ownership", "C4_emergency", "D1_referral_rate", "D2_referrer", "D3_referral_geo", "E1_member_facility", "E2_out_of_district", "F1_acsc_year", "F1_acsc_summary",
  "F2_years_active", "F3_psoriasis_tier", "F3_psoriasis_summary", "F4_cellulitis_year", "F4_cellulitis_cfr_age", "F5_dm_skininf_link", "F6_mortality", "G1_comorbidity",
  "G2_comorbid_count", "H1_cost_year", "H2_cost_setting", "H2_cost_group", "H3_pareto", "H4_cbg_top", "I1_representation_index", "I2_served_rate_prov",
  "I3_ses_gradient_skin", "I3_ses_gradient_psor", "I5_formal_equity")
write_workbook <- function() {
  XL2 <- XL[!vapply(XL, is.null, logical(1))]
  XL2 <- XL2[c(intersect(SHEET_ORDER, names(XL2)), setdiff(names(XL2), SHEET_ORDER))]
  XL2 <- lapply(XL2, function(d) { d <- as.data.frame(d)
    d[] <- lapply(d, function(c) if (inherits(c, "integer64")) as.numeric(c) else c); d })
  names(XL2) <- substr(make.unique(names(XL2)), 1, 31)
  writexl::write_xlsx(XL2, file.path(OUT_DIR, paste0("skin_disease_tables_", LANG, ".xlsx")))
  for (n in names(XL2)) utils::write.csv(XL2[[n]], file.path(OUT_DIR, "tables", paste0(n, ".csv")), row.names = FALSE)
  invisible(length(XL2))
}
