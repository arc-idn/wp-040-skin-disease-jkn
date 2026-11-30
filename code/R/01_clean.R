## ============================================================================
## NCD-Z-01  STEP 1: CLEANING (analysis/data/ -> skin-disease contacts and patients)
##
## Reads only files in analysis/data/ (made once by 00_extract.R) and builds:
##   skinrtl   every FKRTL claim 2015-2024 of every person with a skin diagnosis on a hospital claim
##   mh        one row per contact: FKRTL claims that carry a skin diagnosis or leprosy (A30) plus FKTP claims coded
##             L00-L08 / L20-L30 / L40 / L50 / L60-L99 or A30, with the member's demographics attached
##   pt        one row per patient (all their contacts summarised)
##   ml        the general JKN membership (latest record per person, grouped) used as comparison
##
## Sourced by the report (report_skin_disease.qmd); can also be run on its own:
##   source("R/01_clean.R")  with analysis/ as the working directory.
##
## Every decision that shapes the numbers is in section 1 and is written out in
## words next to the code. Change it there, render again, and every table follows.
##
## SQL semantics kept on purpose (the numbers were first made in PostgreSQL):
##   NULL is not FALSE: a test on a missing value is missing (NA), and a row is kept
##   only when the whole condition is TRUE; max/min/sum/bool_or ignore missing values.
## ============================================================================
suppressPackageStartupMessages({ library(dplyr); library(tidyr); library(lubridate); library(data.table) })
DATA <- if (dir.exists("data")) "data" else "analysis/data"

## ---- 1. DECISIONS -------------------------------------------------------------

YEARS <- 2015:2024

# Case definition. A person is a skin-disease patient when ANY hospital (FKRTL) claim of 2015-2024
# carries an ICD-10 code of chapter L in the skin set
#   L00-L08 (skin infections), L20-L30 (dermatitis and eczema), L40 (psoriasis), L50 (urticaria),
#   L60-L99 (other skin and subcutaneous disease)
# (a) in FKL15A, FKL16, FKL17A or FKL18 (the 3-character code starts the field; FKL15A is empty in
#     2015-2016, so the diagnosis is read from all four fields); or
# (b) in the secondary diagnoses SDX (the code is not glued to a letter before it).
# A primary-care (FKTP) contact counts when the 3-character code of FKP15 is in the same set.
# Leprosy (A30, PI decision 25 Oct 2026) is analysed with the skin conditions as its own diagnostic group, defined the
# same way: A30 in FKL15A, FKL16, FKL17A, FKL18 or SDX of a hospital claim, or the 3-character code of FKP15 of a
# primary-care claim. LEP_RX / LEP_SDXRX below are the leprosy counterparts of SKIN_RX / SKIN_SDXRX.
SKIN_RX    <- "^L(0[0-8]|2[0-9]|30|40|50|[6-9][0-9])"
SKIN_SDXRX <- "L(0[0-8]|2[0-9]|30|40|50|[6-9][0-9])"
LEP_RX     <- "^A30"
LEP_SDXRX  <- "A30"
CASE_RX    <- "^(L(0[0-8]|2[0-9]|30|40|50|[6-9][0-9])|A30)"      # a primary-care code of the skin set or leprosy
CASE_SDXRX <- "(L(0[0-8]|2[0-9]|30|40|50|[6-9][0-9])|A30)"       # a hospital diagnosis of the skin set or leprosy (dx_test anchors it)

# Theme flags (any diagnosis field): dermatitis L20-L30, skin infection L00-L08, psoriasis L40,
# urticaria L50 and cellulitis L03 (the severe skin-infection endpoint).
DERM_RX <- "L(2[0-9]|30)"; SKININF_RX <- "L0[0-8]"; PSOR_RX <- "L40"; CELL_RX <- "L03"

# Diagnostic group of a contact (lowest rank wins per patient): 1 dermatitis/eczema, 2 skin infection,
# 3 psoriasis, 4 urticaria, 5 other skin disease (also the group of any contact whose code is not
# recognised, for example a secondary diagnosis found only in SDX), 6 leprosy (A30). Leprosy ranks last, so a patient
# with leprosy and an L code stays in the L group: adding leprosy leaves the patient counts of groups 1 to 5 unchanged,
# and a patient is in group 6 only when every contact of the patient is leprosy.
RANK_LAB <- c("Dermatitis & Eksim (L20-30)", "Infeksi Kulit (L00-08)", "Psoriasis (L40)",
              "Urtikaria (L50)", "Penyakit Kulit Lain (L60-99)", "Kusta (A30)")
glab <- function(r) ifelse(!is.na(r) & r >= 1 & r <= 6, RANK_LAB[r], "Penyakit Kulit Lain (L60-99)")

# Three-year periods of the period tables (Pillar A.4): the last period is the single year 2024.
PERIODS <- list(`2015-2017` = 2015:2017, `2018-2020` = 2018:2020, `2021-2023` = 2021:2023, `2024` = 2024L)
period_of <- function(yr) { out <- rep(NA_character_, length(yr))
  for (nm in names(PERIODS)) out[yr %in% PERIODS[[nm]]] <- nm; factor(out, levels = names(PERIODS)) }

# Cost field: FKL48 (verified claim), kept when above zero. Unit IDR; weighted by PSTV15.
# Inpatient = FKL10 equal to 2; every other FKRTL claim is outpatient.
# Chronicity proxy and age bands are set where the patient table is built, below.

# Province lookup (Kemendagri code -> name, island).
prov_lu <- tibble::tribble(~prov, ~prov_name, ~island,
 11,"Aceh","Sumatera",12,"Sumatera Utara","Sumatera",13,"Sumatera Barat","Sumatera",14,"Riau","Sumatera",
 15,"Jambi","Sumatera",16,"Sumatera Selatan","Sumatera",17,"Bengkulu","Sumatera",18,"Lampung","Sumatera",
 19,"Kep. Bangka Belitung","Sumatera",21,"Kepulauan Riau","Sumatera",31,"DKI Jakarta","Jawa",
 32,"Jawa Barat","Jawa",33,"Jawa Tengah","Jawa",34,"DI Yogyakarta","Jawa",35,"Jawa Timur","Jawa",36,"Banten","Jawa",
 51,"Bali","Bali-Nusra",52,"Nusa Tenggara Barat","Bali-Nusra",53,"Nusa Tenggara Timur","Bali-Nusra",
 61,"Kalimantan Barat","Kalimantan",62,"Kalimantan Tengah","Kalimantan",63,"Kalimantan Selatan","Kalimantan",
 64,"Kalimantan Timur","Kalimantan",65,"Kalimantan Utara","Kalimantan",71,"Sulawesi Utara","Sulawesi",
 72,"Sulawesi Tengah","Sulawesi",73,"Sulawesi Selatan","Sulawesi",74,"Sulawesi Tenggara","Sulawesi",
 75,"Gorontalo","Sulawesi",76,"Sulawesi Barat","Sulawesi",81,"Maluku","Maluku-Papua",82,"Maluku Utara","Maluku-Papua",
 91,"Papua Barat","Maluku-Papua",94,"Papua","Maluku-Papua",95,"Papua Barat Daya","Maluku-Papua",
 96,"Papua Selatan","Maluku-Papua",97,"Papua Tengah","Maluku-Papua",98,"Papua Pegunungan","Maluku-Papua")

## ---- 2. HELPERS (SQL semantics) -----------------------------------------------

rx3 <- function(x, rx) { o <- grepl(rx, x); o[is.na(x)] <- NA; o }            # x ~ rx   (NULL stays NULL)
or3 <- function(...) {                                                        # a OR b OR ... (NULL logic)
  l <- list(...); yes <- Reduce(`|`, lapply(l, function(v) v %in% TRUE)); na <- Reduce(`|`, lapply(l, is.na))
  ifelse(yes, TRUE, ifelse(na, NA, FALSE)) }
# a diagnosis test over the five diagnosis fields of an FKRTL claim table
dx_test <- function(d, rx) or3(rx3(toupper(d$FKL15A), paste0("^", rx)), rx3(toupper(d$FKL16), paste0("^", rx)),
                               rx3(toupper(d$FKL17A), paste0("^", rx)), rx3(toupper(d$FKL18), paste0("^", rx)),
                               rx3(toupper(d$SDX), paste0("(^|[^A-Z])", rx)))
nc <- function(col, rx = SKIN_RX) { t <- toupper(substr(trimws(col), 1, 3)); ifelse(!is.na(t) & grepl(rx, t), t, NA_character_) }
ri <- function(x) as.integer(round(x))                                        # double -> integer, as ::int
grank <- function(code) {                                                     # diagnostic group rank of a 3-character code
  r <- rep(5L, length(code))
  r[grepl("^L(2[0-9]|30)", code) & !is.na(code)] <- 1L
  r[grepl("^L0[0-8]", code) & !is.na(code)] <- 2L
  r[code %in% "L40"] <- 3L; r[code %in% "L50"] <- 4L; r[code %in% "A30"] <- 6L; r }

## ---- 3. HOSPITAL CLAIMS (FKRTL) -----------------------------------------------

fk <- readRDS(file.path(DATA, "fkrtl_skin_claims.rds"))
fk <- fk[fk$year >= min(YEARS) & fk$year <= max(YEARS), ]
fk$is_case_claim <- dx_test(fk, CASE_SDXRX) %in% TRUE          # claim carries a skin code or leprosy (A30) in any diagnosis field
case_pids <- unique(fk$PSTV01[fk$is_case_claim])
skinrtl <- fk[fk$PSTV01 %in% case_pids, ]                      # all claims of the case persons
rtl <- skinrtl[skinrtl$is_case_claim, ]                        # the claims that carry the skin code or A30

# 3-character code of the claim: first of FKL15A, FKL17A, FKL16, FKL18; else the first skin code found in SDX.
# Edition 3 (15 Oct 2026): the code taken from SDX keeps its letter L ("L21"). Editions 1 and 2 kept only the digits
# after the L ("21", the SQL substring() of the old engine), so 72,570 of 214,820 hospital contacts fell into the
# group "Other skin disease (L60-99)" whatever their code was; the group of a contact now follows its code.
code <- dplyr::coalesce(nc(rtl$FKL15A), nc(rtl$FKL17A), nc(rtl$FKL16), nc(rtl$FKL18))
need <- which(is.na(code))
if (length(need)) {
  m <- regexec(SKIN_SDXRX, toupper(rtl$SDX[need]))
  code[need] <- vapply(regmatches(toupper(rtl$SDX[need]), m), function(z) if (length(z) >= 1) z[1] else NA_character_, "")
}
# Leprosy (25 Oct 2026): a claim takes the leprosy code A30 only when it carries no L code at all, so every contact that
# was coded before keeps its code and group; A30 is read from the same fields in the same order, then from SDX
# (the code is not glued to a letter before it).
code_lep <- dplyr::coalesce(nc(rtl$FKL15A, LEP_RX), nc(rtl$FKL17A, LEP_RX), nc(rtl$FKL16, LEP_RX), nc(rtl$FKL18, LEP_RX))
need_lep <- which(is.na(code_lep))
if (length(need_lep)) code_lep[need_lep] <- ifelse(grepl("(^|[^A-Z])A30", toupper(rtl$SDX[need_lep])), "A30", NA_character_)
code <- dplyr::coalesce(code, code_lep)
inp <- rtl$FKL10 %in% 2
mh_rtl <- data.frame(
  pid = rtl$PSTV01, w = rtl$PSTV15, sex = ri(rtl$PSTV05), birth = rtl$PSTV03, seg = ri(rtl$PSTV08),
  kelas = ri(rtl$PSTV07), prov = ri(rtl$PSTV09), kab = ri(rtl$PSTV10), dyear = ri(rtl$PSTV18),
  yr = ri(rtl$year), src = "FKRTL", lvl = ifelse(inp, "fkrtl_inp", "fkrtl_out"),
  d = rtl$FKL03, dis = rtl$FKL04, cost = ifelse(rtl$FKL48 > 0, rtl$FKL48, NA_real_), fkl14 = ri(rtl$FKL14),
  own = ri(rtl$FKL07), htype = ri(rtl$FKL09), poli = ri(rtl$FKL11), cbg = toupper(trimws(rtl$FKL19A)),
  code = code, skin_strict = TRUE,
  is_derm = dx_test(rtl, DERM_RX) %in% TRUE, is_skininf = dx_test(rtl, SKININF_RX) %in% TRUE,
  is_psor = dx_test(rtl, PSOR_RX) %in% TRUE, is_cell = dx_test(rtl, CELL_RX) %in% TRUE,
  is_lep = dx_test(rtl, LEP_SDXRX) %in% TRUE,     # claim carries leprosy A30 in any diagnosis field (also when it has an L code)
  # skin-infection admission to hospital with a skin-infection admission diagnosis (potentially preventable)
  acsc = (rtl$FKL10 %in% 2) & (or3(rx3(toupper(rtl$FKL15A), "^L0[0-8]"), rx3(toupper(rtl$FKL16), "^L0[0-8]")) %in% TRUE),
  stringsAsFactors = FALSE)

## ---- 4. PRIMARY-CARE CLAIMS (FKTP) --------------------------------------------

ft <- readRDS(file.path(DATA, "fktp_skin_claims.rds"))
FKTP_TABLES <- sort(unique(ft$source_table))
ft$yr <- lubridate::year(ft$date_kap)
ft$code <- toupper(substr(trimws(ft$FKP15), 1, 3))
ft <- ft[ft$yr >= min(YEARS) & ft$yr <= max(YEARS) & !is.na(ft$code) & grepl(CASE_RX, ft$code), ]
mh_ft <- data.frame(
  pid = ft$PSTV01, w = ft$PSTV15, sex = ri(ft$PSTV05), birth = ft$PSTV03, seg = ri(ft$PSTV08),
  kelas = ri(ft$PSTV07), prov = ri(ft$PSTV09), kab = ri(ft$PSTV10), dyear = NA_integer_,
  yr = as.integer(ft$yr), src = "FKTP", lvl = "fktp", d = ft$date_kap, dis = ft$date_kap,
  cost = NA_real_, fkl14 = NA_integer_, own = NA_integer_, htype = NA_integer_, poli = NA_integer_, cbg = NA_character_,
  code = ft$code, skin_strict = TRUE,
  is_derm = grepl("^L(2[0-9]|30)", ft$code), is_skininf = grepl("^L0[0-8]", ft$code),
  is_psor = ft$code == "L40", is_cell = ft$code == "L03", is_lep = ft$code == "A30", acsc = FALSE, stringsAsFactors = FALSE)

mh <- rbind(mh_rtl, mh_ft)
mh$grank <- grank(mh$code)
mhpid <- unique(mh$pid)

## ---- 5. PATIENTS (one row per person) -----------------------------------------

dt <- as.data.table(mh)
dt[, `:=`(birth_n = as.numeric(birth), i_fktp = lvl == "fktp", i_rjtl = lvl == "fkrtl_out", i_ritl = lvl == "fkrtl_inp",
          f_derm = is_derm, f_skininf = is_skininf, f_psor = is_psor, f_cell = is_cell, f_lep = is_lep, f_acsc = acsc,
          f_cell_inp = is_cell & lvl == "fkrtl_inp", f_psor_fkrtl = is_psor & src == "FKRTL",
          f_psor_inp = is_psor & lvl == "fkrtl_inp",
          cost_inp = fifelse(lvl == "fkrtl_inp", cost, NA_real_), cost_psor = fifelse(is_psor, cost, NA_real_))]
nz <- function(x) sum(!is.na(x))
for (v in c("sex", "seg", "kelas", "prov", "kab", "dyear")) set(dt, j = v, value = as.numeric(dt[[v]]))   # one numeric type so max() of an all-missing group (-Inf) can be reset to NA
suppressWarnings(
  pt <- dt[, .(w = max(w, na.rm = TRUE), sex = max(sex, na.rm = TRUE), birth_n = min(birth_n, na.rm = TRUE),
               seg = max(seg, na.rm = TRUE), kelas = max(kelas, na.rm = TRUE), prov = max(prov, na.rm = TRUE),
               kab = max(kab, na.rm = TRUE), dyear = max(dyear, na.rm = TRUE),
               first_yr = min(yr), last_yr = max(yr),
               n_fktp = sum(i_fktp), n_rjtl = sum(i_rjtl), n_ritl = sum(i_ritl), n_years_active = uniqueN(yr),
               any_derm = any(f_derm), any_skininf = any(f_skininf), any_psor = any(f_psor), any_cell = any(f_cell), any_lep = any(f_lep),
               any_acsc = any(f_acsc), any_inp_flag = any(i_ritl), any_cell_inp = any(f_cell_inp),
               any_psor_fkrtl = any(f_psor_fkrtl), any_psor_inp = any(f_psor_inp),
               total_cost = sum(cost, na.rm = TRUE), n_c = nz(cost),
               inp_cost = sum(cost_inp, na.rm = TRUE), n_ci = nz(cost_inp),
               psor_cost = sum(cost_psor, na.rm = TRUE), n_cp = nz(cost_psor),
               primary_rank = min(grank)), by = pid])
pt <- as.data.frame(pt)
for (v in c("w", "sex", "birth_n", "seg", "kelas", "prov", "kab", "dyear")) pt[[v]][is.infinite(pt[[v]])] <- NA   # all missing -> NA
pt$total_cost[pt$n_c == 0] <- NA; pt$inp_cost[pt$n_ci == 0] <- NA; pt$psor_cost[pt$n_cp == 0] <- NA
pt$birth <- as.Date(pt$birth_n, origin = "1970-01-01")
for (v in c("sex", "seg", "kelas", "prov", "kab", "dyear")) pt[[v]] <- as.integer(pt[[v]])
pt <- pt[, c("pid", "w", "sex", "birth", "seg", "kelas", "prov", "kab", "dyear", "first_yr", "last_yr", "n_fktp", "n_rjtl",
             "n_ritl", "n_years_active", "any_derm", "any_skininf", "any_psor", "any_cell", "any_lep", "any_acsc", "any_inp_flag",
             "any_cell_inp", "any_psor_fkrtl", "any_psor_inp", "total_cost", "inp_cost", "psor_cost", "primary_rank")]
pt <- pt |> mutate(grp = factor(glab(primary_rank), levels = RANK_LAB),
  age = first_yr - year(birth), age = ifelse(age < 0 | age > 110, NA, age),
  age_kat = cut(age, c(-Inf, 14, 29, 44, 59, Inf), labels = c("0-14", "15-29", "30-44", "45-59", ">=60")),
  sex_lab = recode(sex, `1` = "Laki-laki", `2` = "Perempuan", .default = "Tidak diketahui"),
  seg_lab = recode(seg, `1` = "Bukan Pekerja", `2` = "PBI APBN", `3` = "PBI APBD", `4` = "PBPU (Mandiri)", `5` = "PPU", .default = "Missing"),
  pbi = case_when(seg %in% c(2, 3) ~ "PBI (Disubsidi)", seg %in% c(1, 4, 5) ~ "Non-PBI", TRUE ~ "Missing"),
  kelas_lab = recode(kelas, `1` = "Kelas I", `2` = "Kelas II", `3` = "Kelas III", .default = "Missing"),
  # chronicity proxy: active in >= 2 distinct calendar years
  chronic = n_years_active >= 2,
  visits_total = coalesce(n_fktp, 0L) + coalesce(n_rjtl, 0L) + coalesce(n_ritl, 0L),
  any_inp = n_ritl > 0, any_fktp = n_fktp > 0, any_fkrtl = (n_rjtl + n_ritl) > 0)
pt$island <- coalesce(prov_lu$island[match(pt$prov, prov_lu$prov)], "Tidak diketahui")

## ---- 6. GENERAL MEMBERSHIP (comparison population) ------------------------------

ml <- readRDS(file.path(DATA, "member_latest.rds"))          # seg x prov x sex x class x age, with n and weight
ref_counts <- readRDS(file.path(DATA, "ref_counts.rds"))
