## ============================================================================
## NCD-Z-01  STEP 2: TABLES (mh + pt + skinrtl + ml -> list A)
##
## Needs the objects made by 01_clean.R. Builds every number the report shows
## into one list, A, organised by the report's pillars (A prevalence ... I equity).
## The report reads A$<name>. "wt" columns are weighted by PSTV15 (national
## projection); "raw" columns are sample counts.
##
## Rounding: pg_round() rounds halves away from zero, as the original PostgreSQL
## engine did for numeric values; round() (R) rounds halves to even and is kept
## where the original engine rounded a double or rounded in R.
## ============================================================================
suppressPackageStartupMessages({ library(dplyr); library(tidyr); library(data.table) })

pg_round <- function(x, digits = 0) sign(x) * floor(abs(x) * 10^digits + 0.5 + 1e-9) / 10^digits
wsum <- function(w) if (length(w) == 0 || all(is.na(w))) NA_real_ else pg_round(sum(w, na.rm = TRUE))
q7 <- function(x, p) { x <- x[!is.na(x)]; if (!length(x)) NA_real_ else unname(quantile(x, p, type = 7)) }   # = percentile_cont
cnt <- function(x) sum(x %in% TRUE)                                  # count(*) FILTER (WHERE x)
mhd <- as.data.table(mh)
rtd <- mhd[src == "FKRTL"]                                           # hospital contacts
seg_lab_map <- c(`1` = "Bukan Pekerja", `2` = "PBI APBN", `3` = "PBI APBD", `4` = "PBPU (Mandiri)", `5` = "PPU")
N_SKIN <- nrow(pt)

A <- list()
A$meta <- list(built=as.character(Sys.time()),
  source="the BPJS Kesehatan sample database (BPJS_DB_NAME) schema reguler (sampel rumah tangga 1% - frame tak bias untuk tren & rate populasi)",
  case_def="Pasien penyakit kulit & subkutan = >=1 klaim ICD-10 L00-L08 (infeksi kulit), L20-L30 (dermatitis & eksim), L40 (psoriasis), L50 (urtikaria), L60-L99 (penyakit kulit & subkutan lain) atau A30 (kusta, kelompok diagnostik tersendiri sejak 25 Okt 2026) di FKL15A/16/17A/18/SDX, 2015-2024. FKTP: FKP15 kode sama. Pasien dengan kusta dan kode L dihitung di kelompok L (peringkat terendah menang); kusta undercaptured di JKN (penyakit program vertikal).",
  tier2_note="TIER-2: penyakit kulit adalah penyebab YLD utama namun sangat didominasi rawat jalan / swamedikasi, sehingga klaim terlayani hanya sebagian kecil dari beban sebenarnya. Served-rate provinsi = gradien DETEKSI & AKSES (akses/kodifikasi dermatologi), BUKAN peta prevalensi/beban.",
  chronic_def="Dermatitis kronik: proksi kronisitas = aktif di >=2 tahun kalender berbeda (kunjungan berulang lintas tahun). Bukan pengukuran klinis keparahan.",
  psor_def="Psoriasis terapi sistemik/biologik: TIDAK terkode langsung (nama obat tak tersedia di klaim). Diproksikan via perawatan berbasis rumah sakit / spesialis (FKRTL) + rawat inap + ekor biaya tinggi; dinyatakan jujur sebagai proxy intensitas perawatan psoriasis, BUKAN dispensing biologik.",
  cellulitis_def="Selulitis (L03) = endpoint berat infeksi kulit: pangsa rawat inap + CFR in-hospital. ACSC infeksi kulit = rawat inap (FKL10=2) dengan diagnosis masuk infeksi kulit L00-08 (berpotensi dapat dicegah layanan primer baik).",
  cost_def="Biaya = FKL48 (biaya verifikasi / verified-paid), tertimbang PSTV15, /1e9 = miliar Rupiah. Scope biaya penyakit = klaim FKRTL ber-ICD kulit L atau kusta (A30).",
  years="2015-2024", weight="PSTV15 (proyeksi nasional)", rank_lab=RANK_LAB,
  ## labeled slot for future GBD triangulation (external approximate benchmark)
  gbd_benchmark="Benchmark eksternal (APROKSIMASI, dilabeli): GBD menempatkan penyakit kulit & subkutan sebagai salah satu penyebab YLD (years lived with disability) teratas secara global, dengan prevalensi titik populasi sangat tinggi (kira-kira seperlima hingga sepertiga populasi mengalami kondisi kulit pada satu waktu). Angka JKN yang terlayani adalah fraksi kecil dari beban ini; benchmark ini DISEDIAKAN sebagai konteks, bukan denominator langsung, dan menunggu triangulasi GBD/Riskesdas formal.",
  mh_rows=nrow(mh), mh_pids=length(mhpid), case_pids=length(case_pids), fktp_tabs=FKTP_TABLES)

## ---- LAYER 0 cohort flow (STROBE) ------------------------------------------
A$cohort_flow <- data.frame(
  member_cohort = ref_counts$member_cohort, any_fkrtl_claim = ref_counts$any_fkrtl_claim,
  skin_dx_pts = n_distinct(mh$pid[(mh$skin_strict %in% TRUE) & mh$src == "FKRTL" & !is.na(mh$code)]),
  cellulitis_pts = n_distinct(mh$pid[mh$is_cell %in% TRUE]), psoriasis_pts = n_distinct(mh$pid[mh$is_psor %in% TRUE]),
  derm_pts = n_distinct(mh$pid[mh$is_derm %in% TRUE]), fktp_skin_pts = n_distinct(mh$pid[mh$src == "FKTP"]),
  leprosy_pts = n_distinct(mh$pid[mh$is_lep %in% TRUE]),
  analytic_cohort = length(mhpid))

## leprosy A30 (own diagnostic group since 25 Oct 2026; the earlier context row read leprosy_a30_claims.rds and is retired,
## the file stays in data/ unused). Patient and claim counts of the group, from the same contacts as every other table.
lep_c <- mhd[is_lep %in% TRUE]                                          # contacts that carry A30 (also those that carry an L code too)
lep_pts_d <- pt[pt$any_lep, ]
lep_rc <- lep_c[src == "FKRTL" & !is.na(cost)]
A$leprosy <- data.frame(
  metric = c("Patients with an A30 code on any contact", "  of whom with A30 only (the leprosy group)", "  of whom also with an L code (counted in the L group)",
             "  of whom with an A30 primary-care (FKTP) contact", "  of whom with an A30 hospital (FKRTL) claim",
             "Hospital (FKRTL) claims with A30", "  of which inpatient", "Primary-care (FKTP) contacts with A30",
             "Verified cost of claims with A30, IDR billion (weighted)"),
  raw = c(nrow(lep_pts_d), sum(lep_pts_d$primary_rank == 6), sum(lep_pts_d$primary_rank < 6), uniqueN(lep_c$pid[lep_c$src == "FKTP"]), uniqueN(lep_c$pid[lep_c$src == "FKRTL"]),
          nrow(lep_c[src == "FKRTL"]), nrow(lep_c[lvl == "fkrtl_inp"]), nrow(lep_c[src == "FKTP"]), nrow(lep_rc)),
  wt = c(wsum(lep_pts_d$w), wsum(lep_pts_d$w[lep_pts_d$primary_rank == 6]), wsum(lep_pts_d$w[lep_pts_d$primary_rank < 6]),
         wsum(pt$w[pt$pid %in% lep_c$pid[lep_c$src == "FKTP"]]), wsum(pt$w[pt$pid %in% lep_c$pid[lep_c$src == "FKRTL"]]),
         wsum(lep_c$w[lep_c$src == "FKRTL"]), wsum(lep_c$w[lep_c$lvl == "fkrtl_inp"]), wsum(lep_c$w[lep_c$src == "FKTP"]),
         pg_round(sum(lep_rc$cost * lep_rc$w) / 1e9, 2)),
  stringsAsFactors = FALSE)

## ---- PATIENT-LEVEL backbone ------------------------------------------------
# bool_or() returns NULL when all rows are NULL: theme flags are already FALSE in that case (01_clean.R).
A$strata_patient <- pt |> count(grp, wt = w, name = "weighted") |>
  left_join(count(pt, grp, name = "raw"), by = "grp") |>
  mutate(pct_w = round(100 * weighted / sum(weighted), 1)) |> arrange(desc(weighted))

## ---- PILLAR A: prevalence / incidence / geo --------------------------------
vr <- mhd[, .(w = max(w), grank = min(grank)), by = .(pid, yr)]                       # one row per person-year
A$prev_year <- as.data.frame(vr[, .(raw_pts = .N, wt_pts = pg_round(sum(w))), by = .(yr, grank)][order(yr, grank)]) |>
  mutate(grp = factor(glab(grank), levels = RANK_LAB))
A$prev_year_total <- A$prev_year |> group_by(yr) |>
  summarise(raw_pts = sum(raw_pts), wt_pts = sum(wt_pts), .groups = "drop")
A$incidence <- pt |> filter(first_yr >= 2016) |> count(first_yr, wt = w, name = "wt_new") |>
  left_join(count(filter(pt, first_yr >= 2016), first_yr, name = "raw_new"), by = "first_yr") |> rename(yr = first_yr)
A$geo_prov <- pt |> count(prov, wt = w, name = "wt_pts") |> left_join(count(pt, prov, name = "raw_pts"), by = "prov") |>
  left_join(prov_lu, by = "prov") |> mutate(prov_name = coalesce(prov_name, "Tidak diketahui"),
  island = coalesce(island, "Tidak diketahui"), pct = round(100 * wt_pts / sum(wt_pts), 1)) |> arrange(desc(wt_pts))
A$geo_island <- A$geo_prov |> filter(island != "Tidak diketahui") |> group_by(island) |>
  summarise(wt_pts = sum(wt_pts), raw_pts = sum(raw_pts), .groups = "drop") |>
  mutate(pct = round(100 * wt_pts / sum(wt_pts), 1)) |> arrange(desc(wt_pts))
A$district_prev <- pt |> filter(!is.na(kab)) |> count(kab, wt = w, name = "wt_pts") |>
  left_join(count(filter(pt, !is.na(kab)), kab, name = "raw_pts"), by = "kab") |> arrange(desc(wt_pts))
# stable cohort (debias accrual): first seen by 2016 and still seen in 2023 or later
fl <- mhd[, .(fy = min(yr), ly = max(yr)), by = pid]
st <- fl$pid[fl$fy <= 2016 & fl$ly >= 2023]
A$stable_prev <- as.data.frame(vr[pid %in% st][, .(raw_pts = .N, wt_pts = pg_round(sum(w))), by = yr][order(yr)])
A$stable_n <- as.numeric(length(st))
# age / sex structure
A$age_dist <- pt |> filter(!is.na(age_kat)) |> count(age_kat, wt = w, name = "wt_pts") |>
  left_join(count(filter(pt, !is.na(age_kat)), age_kat, name = "raw_pts"), by = "age_kat") |>
  mutate(pct = round(100 * wt_pts / sum(wt_pts), 1))
A$age_sex <- pt |> filter(!is.na(age_kat), sex %in% c(1, 2)) |>
  count(age_kat, sex_lab, wt = w, name = "wt_pts") |>
  left_join(count(filter(pt, !is.na(age_kat), sex %in% c(1, 2)), age_kat, sex_lab, name = "raw_pts"),
            by = c("age_kat", "sex_lab"))

## ===========================================================================
## THEME-SPECIFIC pillar F: skin-disease quality / burden indicators
## ===========================================================================
## --- (1) CHRONIC DERMATITIS: multi-year chronicity among dermatitis patients ---
derm_pt <- pt |> filter(any_derm)
A$chronic_derm <- list(n_derm = nrow(derm_pt), n_chronic = sum(derm_pt$chronic),
  pct = round(100 * mean(derm_pt$chronic), 1),
  n_all = nrow(pt), n_chronic_all = sum(pt$chronic), pct_all = round(100 * mean(pt$chronic), 1))
A$years_active_dist <- pt |> mutate(ya = pmin(n_years_active, 5),
  ya_lab = ifelse(ya >= 5, "5+", as.character(ya))) |>
  count(ya, ya_lab, wt = w, name = "wt_pts") |>
  left_join(count(mutate(pt, ya = pmin(n_years_active, 5)), ya, name = "raw_pts"), by = "ya") |>
  mutate(pct = round(100 * wt_pts / sum(wt_pts), 1)) |> arrange(ya)
# visit-gap continuity (recurrence spacing between hospital contacts of the same person)
gp_d <- mhd[src == "FKRTL" & !is.na(d), .(pid, d)][order(pid, d)]
gp_d[, gap := as.integer(d - shift(d)), by = pid]
gg <- gp_d$gap[!is.na(gp_d$gap) & gp_d$gap > 0]
A$visit_gap <- data.frame(n_gaps = length(gg), median_gap = round(median(gg)), pct_gap_le90 = pg_round(100 * sum(gg <= 90) / length(gg), 1))

## --- (2) PSORIASIS systemic/hospital-based-care proxy (NO drug names) ---
psor_pt <- pt |> filter(any_psor)
A$psoriasis_care <- list(
  n_psor = nrow(psor_pt),
  wt_psor = round(sum(psor_pt$w)),
  pct_fkrtl = round(100 * mean(psor_pt$any_psor_fkrtl), 1),   # specialist/hospital care
  pct_inp = round(100 * mean(psor_pt$any_psor_inp), 1),       # inpatient (systemic-care proxy)
  pct_chronic = round(100 * mean(psor_pt$chronic), 1),
  median_cost = round(median(psor_pt$psor_cost[psor_pt$psor_cost > 0], na.rm = TRUE)),
  mean_cost = round(mean(psor_pt$psor_cost[psor_pt$psor_cost > 0], na.rm = TRUE)))
psor_tier_df <- psor_pt |>
  mutate(tier = case_when(any_psor_inp ~ "Rawat inap (proksi sistemik)",
                          any_psor_fkrtl ~ "Spesialis/RS rawat jalan",
                          TRUE ~ "Primer saja"))
A$psoriasis_tier <- psor_tier_df |> count(tier, wt = w, name = "wt") |>
  left_join(count(psor_tier_df, tier, name = "raw"), by = "tier") |>
  mutate(pct = round(100 * wt / sum(wt), 1)) |> arrange(desc(wt))

## --- (3) SKIN-INFECTION severe endpoint: cellulitis (L03) inpatient + CFR ---
A$cellulitis_year <- as.data.frame(rtd[, .(raw_adm = cnt(is_cell & lvl == "fkrtl_inp"),
    wt_adm = if (any(is_cell & lvl == "fkrtl_inp")) pg_round(sum(w[is_cell & lvl == "fkrtl_inp"])) else NA_real_,
    raw_death = cnt(is_cell & lvl == "fkrtl_inp" & fkl14 %in% 3)), by = yr][order(yr)]) |>
  mutate(cfr = round(100 * raw_death / pmax(raw_adm, 1), 1))
cel <- mhd[lvl == "fkrtl_inp" & is_cell]
A$cellulitis_cfr <- data.frame(n_adm = nrow(cel), n_death = cnt(cel$fkl14 == 3),
                               cfr_pct = pg_round(100 * cnt(cel$fkl14 == 3) / nrow(cel), 1))
cel_a <- cel[!is.na(birth)]; cel_a[, age := yr - year(birth)]; cel_a <- cel_a[age >= 0 & age <= 110]
cel_a[, age_band := fifelse(age < 45, "<45", fifelse(age < 60, "45-59", fifelse(age < 75, "60-74", ">=75")))]
A$cellulitis_cfr_age <- as.data.frame(cel_a[, .(n_adm = .N, n_death = cnt(fkl14 == 3),
    cfr_pct = pg_round(100 * cnt(fkl14 == 3) / .N, 1)), by = age_band])
# band order as published (the database sorted the band text in C order: 45-59, 60-74, <45, >=75)
A$cellulitis_cfr_age <- A$cellulitis_cfr_age[match(c("45-59", "60-74", "<45", ">=75"), A$cellulitis_cfr_age$age_band), ]
A$cellulitis_cfr_age <- A$cellulitis_cfr_age[!is.na(A$cellulitis_cfr_age$age_band), ]; rownames(A$cellulitis_cfr_age) <- NULL
A$cellulitis_summary <- list(
  n_cell = sum(pt$any_cell), wt_cell = round(sum(pt$w[pt$any_cell])),
  n_cell_inp = sum(pt$any_cell_inp), wt_cell_inp = round(sum(pt$w[pt$any_cell_inp])),
  pct_inp_of_cell = round(100 * sum(pt$any_cell_inp) / pmax(sum(pt$any_cell), 1), 1))

## --- (4) ACSC: skin infection FKTP-manageable-but-admitted (preventable) ---
A$acsc_year <- as.data.frame(rtd[, .(raw_acsc = cnt(acsc), wt_acsc = if (any(acsc)) pg_round(sum(w[acsc])) else NA_real_,
    raw_pts = uniqueN(pid[acsc]), raw_all_inp = cnt(lvl == "fkrtl_inp" & skin_strict)), by = yr][order(yr)]) |>
  mutate(pct_acsc_of_inp = round(100 * raw_acsc / pmax(raw_all_inp, 1), 1))
A$acsc_summary <- data.frame(raw_acsc_adm = cnt(rtd$acsc), wt_acsc_adm = wsum(rtd$w[rtd$acsc]),
  n_acsc_pts = uniqueN(rtd$pid[rtd$acsc]), n_all_inp_adm = cnt(rtd$lvl == "fkrtl_inp" & rtd$skin_strict),
  pct_acsc = pg_round(100 * cnt(rtd$acsc) / cnt(rtd$lvl == "fkrtl_inp" & rtd$skin_strict), 1))

## --- (5) DIABETES <-> SKIN-INFECTION link (diabetic skin/soft-tissue infection) ---
dm_pids <- unique(skinrtl$PSTV01[or3(rx3(toupper(skinrtl$FKL15A), "^E1[0-4]"), rx3(toupper(skinrtl$FKL16), "^E1[0-4]"),
                                     rx3(toupper(skinrtl$SDX), "(^|[^A-Z])E1[0-4]")) %in% TRUE])
sinf <- unique(mh$pid[mh$is_skininf %in% TRUE])
A$dm_skininf_link <- data.frame(n_skininf = length(sinf), n_skininf_dm = length(intersect(sinf, dm_pids)))
A$dm_skininf_link$pct_dm <- round(100 * A$dm_skininf_link$n_skininf_dm / pmax(A$dm_skininf_link$n_skininf, 1), 1)

## ---- PILLAR B: FKTP ---------------------------------------------------------
A$fktp_dx <- as.data.frame(mhd[src == "FKTP", .(raw = .N, wt = pg_round(sum(w))), by = grank][order(-wt)]) |>
  mutate(grp = factor(glab(grank), levels = RANK_LAB))
A$fktp_year <- as.data.frame(mhd[src == "FKTP", .(raw = .N, wt = pg_round(sum(w))), by = yr][order(yr)])
ptc <- pt |> mutate(grpc = case_when(any_fktp & any_fkrtl ~ "FKTP + FKRTL", any_fktp & !any_fkrtl ~ "FKTP saja",
                                     !any_fktp & any_fkrtl ~ "FKRTL saja", TRUE ~ "Lainnya"))
A$coverage <- ptc |> count(grpc, wt = w, name = "wt") |> left_join(count(ptc, grpc, name = "raw"), by = "grpc") |>
  mutate(pct = round(100 * wt / sum(wt), 1)) |> arrange(desc(wt))

## ---- PILLAR C: FKRTL severity/LOS/setting ----------------------------------
A$util_year <- as.data.frame(mhd[, .(raw_visits = .N, wt_visits = pg_round(sum(w))), by = .(yr, lvl)][order(yr, lvl)]) |>
  mutate(level = recode(lvl, fktp = "FKTP (Primer)", fkrtl_out = "FKRTL Rawat Jalan", fkrtl_inp = "FKRTL Rawat Inap"))
los_d <- mhd[lvl == "fkrtl_inp" & skin_strict & !is.na(dis) & !is.na(d)][, los := as.integer(dis - d)][los >= 0 & los <= 365]
A$los <- as.data.frame(los_d[, .(n_inp = .N, mean_los = pg_round(mean(los), 1), median_los = q7(los, .5),
                                q1 = q7(los, .25), q3 = q7(los, .75)), by = grank][order(grank)]) |>
  mutate(grp = factor(glab(grank), levels = RANK_LAB))
los_d[, kelas_rs := fcase(htype %in% c(1, 5, 9), "RS Kelas A", htype %in% c(2, 6, 10), "RS Kelas B",
                          htype %in% c(3, 7, 11), "RS Kelas C", htype %in% c(4, 8, 12), "RS Kelas D",
                          htype %in% 25, "Klinik", default = "RS Khusus/Lain")]
A$los_class <- as.data.frame(los_d[, .(n_inp = .N, mean_los = pg_round(mean(los), 1), median_los = q7(los, .5)), by = kelas_rs][order(-n_inp)])
A$setting_split <- as.data.frame(rtd[, .(raw = .N, wt = pg_round(sum(w))),
  by = .(setting = fifelse(lvl == "fkrtl_inp", "Rawat Inap (RITL)", "Rawat Jalan (RJTL)"))][order(-wt)])
A$ownership <- as.data.frame(rtd[, .(raw = .N, wt = pg_round(sum(w))),
  by = .(owner = fcase(own %in% 9, "Swasta", own %in% 1:8, "Publik", default = "Lainnya"))][order(-wt)])
A$emergency_year <- as.data.frame(rtd[, .(raw_igd = cnt(poli %in% c(7, 14)), tot_fkrtl = .N,
    wt_igd = if (any(poli %in% c(7, 14))) pg_round(sum(w[poli %in% c(7, 14)])) else NA_real_), by = yr][order(yr)]) |>
  mutate(pct_igd = round(100 * raw_igd / tot_fkrtl, 1))

## ---- PILLAR D: Inter - referral & connectivity -----------------------------
sr <- as.data.table(skinrtl)                                                     # all hospital claims of the case persons
A$referral_rate_year <- as.data.frame(sr[, .(pct_via_fktp = pg_round(100 * cnt(!is.na(FKP02) & trimws(FKP02) != "") / .N, 1)),
                                         by = .(yr = ri(year))][order(yr)])
A$referrer_type <- as.data.frame(sr[!is.na(FKL28) & FKL28 != 98, .(raw = .N), by = .(code = ri(FKL28))][order(-raw)]) |>
  mutate(perujuk = recode(code, `1` = "Puskesmas", `2` = "Rumah Sakit", `3` = "Klinik Pratama", `4` = "Dokter Umum",
    `5` = "Klinik Utama", `6` = "Apotik", `7` = "Dokter Gigi", `8` = "Laboratorium", `9` = "Pemerintah", .default = "Lainnya"),
    pct = round(100 * raw / sum(raw), 1))
rg <- sr[!is.na(FKL25) & FKL25 != 98]
A$referral_geo <- data.frame(same_kab = cnt(rg$FKL05 == rg$FKL25 & rg$FKL06 == rg$FKL26),
  cross_kab = cnt(rg$FKL05 == rg$FKL25 & rg$FKL06 != rg$FKL26), cross_prov = cnt(rg$FKL05 != rg$FKL25), tot = nrow(rg))

## ---- PILLAR E: member <-> facility geography -------------------------------
mem <- as.data.table(readRDS(file.path(DATA, "member_skin.rds")))
mem <- mem[PSTV01 %in% mhpid & !is.na(PSTV09) & !is.na(PSTV13)]                  # member-year rows of the analytic cohort
A$mf_geo <- data.frame(tot = nrow(mem), same_prov = pg_round(100 * cnt(mem$PSTV09 == mem$PSTV13) / nrow(mem), 1),
                       same_kab = pg_round(100 * cnt(mem$PSTV10 == mem$PSTV14) / nrow(mem), 1))
A$mf_geo_prov <- as.data.frame(mem[, .(members = .N, pct_same_kab = pg_round(100 * cnt(PSTV10 == PSTV14) / .N, 1)),
                                   by = .(prov = ri(PSTV09))][members >= 50])

## ---- PILLAR F: process / outcome / mortality (general) ---------------------
A$mort_inhosp <- as.data.frame(rtd[fkl14 %in% 3, .(raw_deaths = .N, wt_deaths = pg_round(sum(w))), by = yr][order(yr)])
A$mort_pstv18 <- pt |> filter(!is.na(dyear)) |> count(dyear, wt = w, name = "wt_deaths") |>
  left_join(count(filter(pt, !is.na(dyear)), dyear, name = "raw_deaths"), by = "dyear")
A$mort_overall <- list(n_pts = nrow(pt), deaths_pstv18 = sum(!is.na(pt$dyear)),
  deaths_pstv18_wt = round(sum(pt$w[!is.na(pt$dyear)])),
  crude_pct = round(100 * sum(!is.na(pt$dyear)) / nrow(pt), 2))
inp_d <- mhd[lvl == "fkrtl_inp" & skin_strict]
A$cfr_inp <- data.frame(n_inp = nrow(inp_d), n_death = cnt(inp_d$fkl14 == 3), cfr_pct = pg_round(100 * cnt(inp_d$fkl14 == 3) / nrow(inp_d), 2))

## ---- PILLAR G: comorbidity (FKL15A + SDX) ----------------------------------
A$n_skin_pts <- N_SKIN
cm_dx <- toupper(skinrtl$FKL15A); cm_sdx <- toupper(skinrtl$SDX)
cmd <- function(rx) length(unique(skinrtl$PSTV01[or3(rx3(cm_dx, paste0("^", rx)), rx3(cm_sdx, paste0("(^|[^A-Z])", rx))) %in% TRUE]))
A$comorbid <- data.frame(dm = cmd("E1[0-4]"), ht = cmd("I1[0-5]"), obes = cmd("E66"), anaemia = cmd("D5[0-9]"),
                         ckd = cmd("N1[789]"), ihd = cmd("I2[0-5]"), copd_asthma = cmd("J4[0-6]"), hiv = cmd("B2[0-4]")) |>
  tidyr::pivot_longer(everything(), names_to = "key", values_to = "n_pts") |>
  mutate(komorbid = recode(key, dm = "Diabetes (E10-14, risiko infeksi kulit)", ht = "Hipertensi (I10-15)",
    obes = "Obesitas (E66)", anaemia = "Anemia (D50-59)", ckd = "Penyakit Ginjal Kronik (N17-19)",
    ihd = "Penyakit Jantung Iskemik (I20-25)", copd_asthma = "Asma/PPOK (J40-46)", hiv = "HIV (B20-24)"),
    n_pts = as.numeric(n_pts), pct = round(100 * n_pts / N_SKIN, 1)) |> arrange(desc(n_pts)) |> select(komorbid, n_pts, pct)
# Number of comorbid groups per person (dm, ht, obesity, anaemia, ckd). The test of a claim is missing (NA) when the claim
# has no FKL15A or no SDX and no match; a person for whom one group could not be tested on any claim has no usable total.
# Editions 1 and 2 sent such persons to the last group "3+" (the SQL CASE sent NULL to ELSE). Edition 3 (15 Oct 2026) leaves
# them out of the table and reports how many were left out (A$comorbid_count_excluded); percentages are of the persons kept.
cc_flag <- function(rx) { # the per-claim test of the SQL: FKL15A ~ rx OR SDX ~ rx, on the raw (not upper-cased) text
  or3(rx3(skinrtl$FKL15A, paste0("^", rx)), rx3(skinrtl$SDX, paste0("(^|[^A-Z])", rx))) }
cc <- data.table(pid = skinrtl$PSTV01,
  a = as.integer(cc_flag("E1[0-4]")), b = as.integer(cc_flag("I1[0-5]")), c = as.integer(cc_flag("E66")),
  d = as.integer(cc_flag("D5[0-9]")), e = as.integer(cc_flag("N1[789]")))
suppressWarnings(cc <- cc[, .(a = max(a, na.rm = TRUE), b = max(b, na.rm = TRUE), c = max(c, na.rm = TRUE),
                              d = max(d, na.rm = TRUE), e = max(e, na.rm = TRUE)), by = pid])
cc[, ncc := a + b + c + d + e]                              # -Inf (all missing) propagates as missing below
cc[, ncc := fifelse(is.finite(ncc), ncc, NA_real_)]
cc[, n_komorbid := fifelse(is.na(ncc), NA_character_,
                           fifelse(ncc %in% 0, "0", fifelse(ncc %in% 1, "1", fifelse(ncc %in% 2, "2", "3+"))))]
A$comorbid_count_excluded <- as.numeric(cc[pid %in% mhpid & is.na(n_komorbid), .N])
A$comorbid_count <- as.data.frame(cc[pid %in% mhpid & !is.na(n_komorbid), .(n_pts = as.numeric(.N)), by = n_komorbid][order(n_komorbid)]) |>
  mutate(pct = round(100 * n_pts / sum(n_pts), 1))

## ---- PILLAR H: economics (FKL48 verified claim) ----------------------------
rcd <- rtd[!is.na(cost)]
A$cost_year <- as.data.frame(rcd[, .(n_claims = .N, total_bil_idr = pg_round(sum(cost * w) / 1e9, 1),
    mean_cost = pg_round(mean(cost)), median_cost = q7(cost, .5)), by = yr][order(yr)])
A$cost_setting <- as.data.frame(rcd[, .(n_claims = .N, total_bil_idr = pg_round(sum(cost * w) / 1e9, 2), mean_cost = pg_round(mean(cost))),
  by = .(kategori = fcase(is_cell & lvl == "fkrtl_inp", "Rawat inap selulitis (L03)",
                          grank == 6L & lvl == "fkrtl_inp", "Rawat inap kusta (A30)",
                          grank == 6L, "Rawat jalan kusta (A30)",
                          is_skininf & lvl == "fkrtl_inp", "Rawat inap infeksi kulit lain",
                          lvl == "fkrtl_inp", "Rawat inap penyakit kulit lain", default = "Rawat jalan penyakit kulit"))][order(-total_bil_idr)])
A$cost_group <- as.data.frame(rcd[, .(n_claims = .N, total_bil_idr = pg_round(sum(cost * w) / 1e9, 2), mean_cost = pg_round(mean(cost))),
  by = grank][order(-total_bil_idr)]) |> mutate(grp = factor(glab(grank), levels = RANK_LAB))
A$cbg_top <- as.data.frame(rcd[!is.na(cbg) & cbg != "", .(n_claims = .N, total_bil_idr = pg_round(sum(cost * w) / 1e9, 2),
    mean_cost = pg_round(mean(cost))), by = cbg][order(-total_bil_idr)][1:15])
pc <- pt |> filter(!is.na(total_cost) & total_cost > 0) |> arrange(desc(total_cost)) |>
  mutate(wc = total_cost * w, cum = cumsum(wc) / sum(wc), cump = cumsum(w) / sum(w))
A$pareto <- data.frame(top_pct = c(1, 5, 10, 20),
  spend_share = sapply(c(.01, .05, .10, .20), function(p) round(100 * pc$cum[which(pc$cump >= p)[1]], 1)))
A$cost_total_bil <- round(sum(pt$total_cost * pt$w, na.rm = TRUE) / 1e9, 1)
A$inp_cost_total_bil <- round(sum(pt$inp_cost * pt$w, na.rm = TRUE) / 1e9, 1)

## ===========================================================================
## Table 1 - sample characteristics (FKTP / FKRTL / Overall / General Pop)
## ===========================================================================
isl <- function(p) fcase(p >= 11 & p <= 21, "Sumatera", p >= 31 & p <= 36, "Jawa", p >= 51 & p <= 53, "Bali-Nusra",
                         p >= 61 & p <= 65, "Kalimantan", p >= 71 & p <= 76, "Sulawesi", p >= 81, "Maluku-Papua")
mlp <- as.data.table(ml)
age_b <- function(a) fcase(a < 15, "0-14", a < 30, "15-29", a < 45, "30-44", a < 60, "45-59", default = ">=60")
gen_part <- function(chr, level, keep) mlp[keep & !is.na(level), .(w = sum(w), n = sum(n)), by = .(level = level[keep & !is.na(level)])][, chr := chr]
gen <- rbindlist(list(
  gen_part("Jenis Kelamin", fcase(mlp$sex %in% 1, "Laki-laki", mlp$sex %in% 2, "Perempuan"), mlp$sex %in% c(1, 2)),
  gen_part("Kelompok Usia", age_b(mlp$age), mlp$age >= 0 & mlp$age <= 110 & !is.na(mlp$age)),
  gen_part("Segmentasi (Membership)", fcase(mlp$seg %in% 1, "Bukan Pekerja", mlp$seg %in% 2, "PBI APBN", mlp$seg %in% 3, "PBI APBD",
                                            mlp$seg %in% 4, "PBPU (Mandiri)", mlp$seg %in% 5, "PPU"), mlp$seg %in% 1:5),
  gen_part("Kelas Rawat", fcase(mlp$kelas %in% 1, "Kelas I", mlp$kelas %in% 2, "Kelas II", mlp$kelas %in% 3, "Kelas III"), mlp$kelas %in% 1:3),
  gen_part("Pulau", isl(mlp$prov), !is.na(mlp$prov))))
gen[, pct := pg_round(100 * w / sum(w), 1), by = chr]
A$genpop_dist <- as.data.frame(gen[, .(char = chr, level, pct, n)])
gp_n <- data.frame(raw = sum(ml$n), wt = pg_round(sum(ml$w)))
wdist <- function(df, var, lab){
  df |> filter(!is.na(.data[[var]]) & !.data[[var]] %in% c("Missing", "Tidak diketahui")) |>
    count(level = as.character(.data[[var]]), wt = w, name = "n") |>
    mutate(pct = round(100 * n / sum(n), 1), char = lab) |> select(char, level, pct) }
col_long <- function(df, with_grp){
  out <- bind_rows(wdist(df, "sex_lab", "Jenis Kelamin"), wdist(df, "age_kat", "Kelompok Usia"),
    wdist(df, "seg_lab", "Segmentasi (Membership)"), wdist(df, "kelas_lab", "Kelas Rawat"),
    wdist(df, "island", "Pulau"))
  if(with_grp) out <- bind_rows(out, wdist(df, "grp", "Kelompok Diagnostik"))
  out }
char_order <- c("Jenis Kelamin", "Kelompok Usia", "Segmentasi (Membership)", "Kelas Rawat", "Pulau", "Kelompok Diagnostik")
o  <- col_long(pt, TRUE)                |> rename(Overall = pct)
ff <- col_long(filter(pt, any_fktp), TRUE)  |> rename(FKTP = pct)
fr <- col_long(filter(pt, any_fkrtl), TRUE) |> rename(FKRTL = pct)
gpp <- A$genpop_dist |> transmute(char, level, GeneralPop = pct)
A$table1 <- ff |> full_join(fr, by = c("char", "level")) |> full_join(o, by = c("char", "level")) |>
  full_join(gpp, by = c("char", "level")) |>
  mutate(char = factor(char, levels = char_order)) |> arrange(char, desc(Overall)) |>
  select(char, level, FKTP, FKRTL, Overall, GeneralPop)
A$table1_n <- data.frame(kolom = c("FKTP", "FKRTL", "Overall", "GeneralPop"),
  wt = c(round(sum(pt$w[pt$any_fktp])), round(sum(pt$w[pt$any_fkrtl])), round(sum(pt$w)), as.numeric(gp_n$wt)),
  raw = c(sum(pt$any_fktp), sum(pt$any_fkrtl), nrow(pt), as.numeric(gp_n$raw)))

## ===========================================================================
## Pillar I - equity & representation vs general pop
## ===========================================================================
A$genpop_prov <- as.data.frame(mlp[!is.na(prov), .(raw = sum(n), wt = pg_round(sum(w))), by = prov])
A$genpop_seg  <- as.data.frame(mlp[seg %in% 1:5, .(raw = sum(n), wt = pg_round(sum(w))), by = seg])
A$served_rate_prov <- A$geo_prov |> select(prov, prov_name, island, skin_wt = wt_pts) |>
  left_join(A$genpop_prov |> select(prov, genpop_wt = wt), by = "prov") |>
  filter(!is.na(genpop_wt) & genpop_wt > 0 & !is.na(prov_name)) |>
  mutate(rate_per100k = round(skin_wt / genpop_wt * 1e5, 0)) |> arrange(desc(rate_per100k))
skin_seg <- pt |> filter(seg %in% 1:5) |> count(seg, wt = w, name = "skin_wt")
A$ses_gradient <- skin_seg |> left_join(A$genpop_seg |> select(seg, genpop_wt = wt), by = "seg") |>
  mutate(segmen = seg_lab_map[as.character(seg)],
         pbi = ifelse(seg %in% c(2, 3), "PBI (disubsidi)", "Non-PBI"),
         rate_per1000 = round(skin_wt / genpop_wt * 1000, 2)) |> arrange(desc(rate_per1000))
# PSORIASIS specialist-care served-rate by segment (equity of specialist access)
psor_seg <- pt |> filter(seg %in% 1:5, any_psor) |> count(seg, wt = w, name = "psor_wt")
A$ses_gradient_psor <- psor_seg |> left_join(A$genpop_seg |> select(seg, genpop_wt = wt), by = "seg") |>
  mutate(segmen = seg_lab_map[as.character(seg)],
         pbi = ifelse(seg %in% c(2, 3), "PBI (disubsidi)", "Non-PBI"),
         rate_per100k = round(psor_wt / genpop_wt * 1e5, 1)) |> arrange(desc(rate_per100k))
A$repr_index <- A$table1 |> filter(!is.na(GeneralPop) & GeneralPop > 0) |>
  mutate(repr = round(Overall / GeneralPop, 2)) |> select(char, level, Overall, GeneralPop, repr)
A$served_rate_island <- A$served_rate_prov |> group_by(island) |>
  summarise(skin_wt = sum(skin_wt), genpop_wt = sum(genpop_wt), .groups = "drop") |>
  mutate(rate_per100k = round(skin_wt / genpop_wt * 1e5, 0)) |> arrange(desc(rate_per100k))
# 2024 served rate per 100k (national): the denominators are the DJSN JKN membership series (hard-coded, in millions)
A$served_rate_year <- A$prev_year_total |>
  left_join(tibble::tibble(yr = 2015:2024,
    jkn = c(156.79, 171.94, 187.98, 208.05, 224.15, 222.46, 235.72, 248.77, 267.31, 277.86) * 1e6), by = "yr") |>
  mutate(rate_per100k = round(wt_pts / jkn * 1e5, 1))

## ---- FORMAL EQUITY: Kakwani concentration index + inverse-care-law (arc_equity.R) -----
# arc_ci takes the canonical Indonesian segment labels and the rate recomputed from raw numerator and denominator.
A$equity_ci <- tryCatch({
  source("R/arc_equity.R", local = TRUE)
  seg_ci <- A$ses_gradient |> transmute(seg = seg_lab_map[as.character(seg)], pop = genpop_wt, num = skin_wt)
  ci <- arc_ci(seg = seg_ci$seg, pop = seg_ci$pop, rate = seg_ci$num / seg_ci$pop, index = "kakwani")
  icl <- tryCatch(arc_icl(seg = seg_ci$seg, pop = seg_ci$pop, rate = seg_ci$num / seg_ci$pop), error = function(e) NULL)
  list(ci = ci, icl = icl, caveat = get0("ARC_CI_CAVEAT"))
}, error = function(e) list(err = conditionMessage(e)))

## ---- PILLAR A.4: three-year periods (added in edition 3) --------------------
# Periods are set in 01_clean.R (PERIODS): 2015-2017, 2018-2020, 2021-2023 and the single year 2024. Patients are
# counted once per period; "mean annual" values are the average of the calendar-year values inside the period.
ny <- vapply(PERIODS, length, 1L)
mhp <- copy(mhd)[, period := period_of(yr)]
vp <- mhp[, .(w = max(w), grank = min(grank)), by = .(pid, period)]                       # one row per person and period
A$period_patients <- as.data.frame(vp[, .(raw_pts = .N, wt_pts = pg_round(sum(w))), by = period][order(period)]) |>
  mutate(years = unname(ny[as.character(period)])) |>
  left_join(A$served_rate_year |> mutate(period = period_of(yr), rate = wt_pts / jkn * 1e5) |> group_by(period) |>
              summarise(mean_annual_wt = round(mean(wt_pts)), mean_annual_rate_per100k = round(mean(rate)), .groups = "drop"),
            by = "period") |>
  transmute(period = as.character(period), years, raw_pts, wt_pts, mean_annual_wt, mean_annual_rate_per100k)
A$period_groups <- as.data.frame(vp[, .(wt = pg_round(sum(w))), by = .(period, grank)]) |>
  mutate(grp = factor(glab(grank), levels = RANK_LAB)) |> group_by(period) |>
  mutate(pct = round(100 * wt / sum(wt), 1)) |> ungroup() |> arrange(period, grp) |>
  transmute(period = as.character(period), grp, wt, pct)
rtp <- copy(rtd)[, period := period_of(yr)]
rcp <- rtp[!is.na(cost)]
pc_lvl <- mhp[, .(fktp_contacts_wt = pg_round(sum(w[lvl == "fktp"])), fkrtl_outpatient_wt = pg_round(sum(w[lvl == "fkrtl_out"])),
                  fkrtl_inpatient_wt = pg_round(sum(w[lvl == "fkrtl_inp"]))), by = period]
pc_out <- rtp[, .(acsc_pct_of_inpatient = round(100 * cnt(acsc) / cnt(lvl == "fkrtl_inp" & skin_strict), 1),
                  cellulitis_admissions = cnt(is_cell & lvl == "fkrtl_inp"),
                  cellulitis_deaths = cnt(is_cell & lvl == "fkrtl_inp" & fkl14 %in% 3)), by = period]
pc_out[, cellulitis_cfr_pct := round(100 * cellulitis_deaths / pmax(cellulitis_admissions, 1), 1)]
pc_cost <- rcp[, .(cost_bil_idr = pg_round(sum(cost * w) / 1e9, 1)), by = period]
A$period_care <- as.data.frame(merge(merge(pc_lvl, pc_out, by = "period"), pc_cost, by = "period")[order(period)]) |>
  mutate(cost_bil_idr_per_year = round(cost_bil_idr / unname(ny[as.character(period)]), 1), period = as.character(period)) |>
  select(period, fktp_contacts_wt, fkrtl_outpatient_wt, fkrtl_inpatient_wt, acsc_pct_of_inpatient,
         cellulitis_admissions, cellulitis_deaths, cellulitis_cfr_pct, cost_bil_idr, cost_bil_idr_per_year)

A$pt <- pt
