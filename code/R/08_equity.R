# Step 8. Equity measures and the arithmetic checks of the tables: the formal measures of the served rate by membership segment (Kakwani concentration index
# and inverse care law ratios, from R/arc_equity.R, computed as in the earlier editions) and the consistency checks of the tables. Reads A and pt (R/05_load.R and
# R/06_house.R); writes nothing. Result: the objects ci, icl (the equity measures), seg_tab (the rate of each segment) and qa (the checks).
source("R/arc_equity.R")
# Equity uses the canonical Indonesian segment labels made from the numeric segment code (never the display label, which the English relabelling renames), and the
# rate is recomputed from the raw numerator and denominator (never a rounded rate column), as in the earlier editions.
seg_map_id <- c(`1` = "Bukan Pekerja", `2` = "PBI APBN", `3` = "PBI APBD", `4` = "PBPU (Mandiri)", `5` = "PPU")
sg2 <- A$ses_gradient |> dplyr::mutate(seg_canon = seg_map_id[as.character(seg)], rate_prop = skin_wt / genpop_wt)
ci  <- arc_ci(sg2$seg_canon, sg2$genpop_wt, sg2$rate_prop, index = "kakwani")
icl <- arc_icl(sg2$seg_canon, sg2$genpop_wt, sg2$skin_wt / sg2$genpop_wt * 1000)
seg_tab <- A$ses_gradient

# ---- arithmetic checks over the tables of the analysis: strata sum = cohort, weighted >= raw, Table 1 columns sum to about 100, and the checks of the earlier
# editions (key rates plausible) ----------------------------------------------------------------------------------------------------------------------
qsp <- A$strata_patient
qa_c1o <- round(sum(qsp$raw)); qa_c1e <- round(as.numeric(A$cohort_flow$analytic_cohort))
qa_c2  <- as.integer(all(qsp$weighted >= qsp$raw))
qa_t1  <- A$table1 |> dplyr::group_by(char) |> dplyr::summarise(s = sum(Overall, na.rm = TRUE), .groups = "drop")
qa_c3o <- round(qa_t1$s[which.max(abs(qa_t1$s - 100))], 1)
srp_real <- A$served_rate_prov |> dplyr::filter(!grepl("diketahui|unknown", prov_name, ignore.case = TRUE))
qa_c4  <- as.integer(max(srp_real$rate_per100k) <= 40000)
qa_c5  <- as.integer(A$cellulitis_cfr$cfr_pct > 0 && A$cellulitis_cfr$cfr_pct <= 60)
qa_c6  <- as.integer(A$psoriasis_care$n_psor > 0)
qa <- tibble::tibble(
  check = c("Sum of the patients of the diagnostic groups equals the cohort", "Weighted patients at least the patients in the sample (diagnostic groups)",
            "Table 1: the shares of each characteristic sum to about 100", "Highest provincial rate is below 40,000 per 100,000 members",
            "Case fatality of cellulitis admissions is between 0 and 60 per cent", "The sample holds psoriasis patients"),
  observed = c(qa_c1o, qa_c2, qa_c3o, qa_c4, qa_c5, qa_c6), expected = c(qa_c1e, 1, 100, 1, 1, 1),
  status = c(ifelse(qa_c1o == qa_c1e, "OK", "FLAG"), ifelse(qa_c2 == 1, "OK", "FLAG"), ifelse(abs(qa_c3o - 100) <= 1, "OK", "FLAG"),
             ifelse(qa_c4 == 1, "OK", "FLAG"), ifelse(qa_c5 == 1, "OK", "FLAG"), ifelse(qa_c6 == 1, "OK", "FLAG")))
if (any(qa$status != "OK")) stop("arithmetic check failed: see qa")
