## ============================================================================
## NCD-E-03  STEP 1: CLEANING (analysis/data/ -> AMI claims and patients)
##
## Reads only files in analysis/data/ (made once by 00_extract.R) and builds:
##   ami_claims    one row per FKRTL claim that meets the AMI case
##                definition, with the claimant's demographics attached
##   ami_patients  one row per AMI patient (all their AMI claims summarised)
##
## Sourced by the report (HF_JKN_Analysis.Rmd); can also be run on
## its own:  source("R/01_clean.R")  with analysis/ as the working directory.
##
## Every decision that shapes the numbers is in section 1 and is written out in
## words next to the code. Change it there, knit again, and every table follows.
## ============================================================================
suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
})
DATA <- if (dir.exists("data")) "data" else "analysis/data"

## ---- 1. DECISIONS -------------------------------------------------------------

YEARS <- 2015:2024

# Case definition preserved from engine_ami.R: admission FKL15A I21/I22
# or a boundary-matched SDX I21/I22. Exclude secondary-only Z09 contacts.
# FKL16/17A/18 are in the wide extract but not added to the published definition.
# SQL NULL semantics are retained: an unknown exclusion predicate excludes a row.
rx_na <- function(x, pattern) ifelse(is.na(x), NA, grepl(pattern, toupper(x)))
in_sdx <- function(x, pattern) rx_na(x, paste0("(^|;|[^A-Z0-9])(", pattern, ")"))
is_ami_claim <- function(fkl15a, sdx) rx_na(fkl15a, "^I2[12]") | in_sdx(sdx, "I2[12]")
claim_subtype <- function(fkl15a, sdx) {
  case_when(
    rx_na(fkl15a, "^I22") | in_sdx(sdx, "I22") ~ "MI berulang (I22)",
    rx_na(fkl15a, "^I21") | in_sdx(sdx, "I21") ~ "MI akut (I21)",
    TRUE ~ NA_character_
  )
}

# Procedures and intensity are read from the INA-CBG package description (FKL19A).
# A missing FKL19A gives NA (unknown), not FALSE.
cbg_has <- function(fkl19a, pattern) ifelse(is.na(fkl19a), NA, grepl(pattern, toupper(fkl19a)))

AGE_BANDS <- c("<40", "40-54", "55-64", "65-74", "75+")
age_band <- function(age) cut(age, c(-Inf, 39, 54, 64, 74, Inf), labels = AGE_BANDS)

## ---- 2. DEMOGRAPHICS: one record per person ----------------------------------
# From the membership file, keep records with a date of birth and take the
# latest membership year per person. Death year = the largest PSTV18 on any record.
# The complete raw membership file also supplies general-population denominators.
# data.table avoids repeatedly copying 15.7 million membership rows.
suppressPackageStartupMessages(library(data.table))
if (!file.exists(file.path(DATA, "member_raw.rds"))) stop("Missing data/member_raw.rds: run R/00_extract.R once")
members <- as.data.table(readRDS(file.path(DATA, "member_raw.rds")))
members[, birth_year := data.table::year(PSTV03)]
setorderv(members, c("PSTV01", "member_year"), c(1L, -1L), na.last = TRUE)
latest <- members[!duplicated(PSTV01)]
pop_latest <- as.data.frame(latest[, .(n = .N, w = sum(PSTV15, na.rm = TRUE)),
  by = .(
    seg = as.integer(PSTV08), prov = as.integer(PSTV09), sex = as.integer(PSTV05),
    kelas = as.integer(PSTV07), birth_year = birth_year
  )
])
member_faskes_geo <- as.data.frame(members[
  !is.na(PSTV09) & !is.na(PSTV13),
  .(n_rows = .N, n_same_prov = sum(PSTV09 == PSTV13, na.rm = TRUE), n_same_kab = sum(PSTV10 == PSTV14, na.rm = TRUE))
])
birth_rows <- members[!is.na(PSTV03) & birth_year %in% 1900:2019]
birth_latest <- birth_rows[!duplicated(PSTV01)]
pop_latest_birth <- as.data.frame(birth_latest[, .(n = .N, w = sum(PSTV15, na.rm = TRUE)),
  by = .(birth_year = birth_year)
])
# Cohort demographics use the latest record WITH a birth date, unlike latest above.
candidates <- readRDS(file.path(DATA, "fkrtl_ami_candidates.rds"))
members_cohort <- as.data.frame(members[PSTV01 %in% candidates$PSTV01])
rm(latest, birth_rows, birth_latest, members)
gc(FALSE)
demographics <- members_cohort |>
  filter(!is.na(PSTV03)) |>
  distinct(PSTV01, .keep_all = TRUE) |>
  transmute(
    pid = PSTV01, birth = as.Date(PSTV03), sex = as.integer(PSTV05), seg = as.integer(PSTV08),
    kelas = as.integer(PSTV07), prov = as.integer(PSTV09), kab = as.integer(PSTV10)
  )
death_year <- members_cohort |>
  filter(!is.na(PSTV18)) |>
  group_by(pid = PSTV01) |>
  summarise(dyear = as.integer(max(PSTV18)), .groups = "drop")

## ---- 3. HEART-FAILURE CLAIMS ----------------------------------------------------
# Apply the case definition, keep claimants found in the membership file, and
# derive the fields the tables use. Weight = PSTV15 on the claim.
candidates <- readRDS(file.path(DATA, "fkrtl_ami_candidates.rds"))
trim_spaces <- function(x) gsub("^ +| +$", "", x)

ami_claims <- candidates |>
  filter(
    year %in% YEARS, is_ami_claim(FKL15A, SDX),
    !(!rx_na(FKL15A, "^I2[12]") & toupper(substr(trim_spaces(FKL15A), 1, 3)) == "Z09")
  ) |>
  inner_join(demographics, by = c("PSTV01" = "pid")) |>
  left_join(death_year, by = c("PSTV01" = "pid")) |>
  transmute(
    pid = PSTV01,
    w = PSTV15,
    sex, birth, seg, kelas, prov, kab, dyear,
    yr = as.integer(year),
    mon = as.integer(format(as.Date(FKL03), "%m")),
    age = yr - as.integer(format(birth, "%Y")),
    lvl = ifelse(FKL10 %in% 2, "RI", "RJ"), # RI = inpatient, RJ = outpatient
    d = as.Date(FKL03), # admission date
    dis = as.Date(FKL04), # discharge date
    cost = ifelse(FKL48 > 0, FKL48, NA), # verified paid amount; 0 = not paid
    fkl14 = as.integer(FKL14), # discharge status, 3 = died
    poli = as.integer(FKL11),
    sev = as.integer(FKL23), # severity 2 mild, 3 moderate, 4 severe
    htype = as.integer(FKL09), # hospital type / class
    own = as.integer(FKL07), # ownership, 9 = private
    cbg = toupper(trim_spaces(FKL19A)),
    code = toupper(substr(trim_spaces(FKL15A), 1, 3)),
    prim_ami = rx_na(FKL15A, "^I2[12]"),
    mtype = claim_subtype(FKL15A, SDX),
    pci = cbg_has(FKL19A, "KARDIOVASKULAR PERKUTAN"),
    cath = cbg_has(FKL19A, "KATETERISASI JANTUNG"),
    cabg = cbg_has(FKL19A, "BYPASS"),
    icu = cbg_has(FKL19A, "INTENSIF|ICU|ICCU|VENTILASI")
  )

## ---- 4. HEART-FAILURE PATIENTS ----------------------------------------------------
# One row per patient. "ever_*" = on at least one HF claim; NA when never recorded.
any_true <- function(x) if (all(is.na(x))) NA else any(x, na.rm = TRUE)
max_or_na <- function(x) if (all(is.na(x))) NA else max(x, na.rm = TRUE)
sum_or_na <- function(x) if (all(is.na(x))) NA else sum(x, na.rm = TRUE)

province_lookup <- read.csv(file.path(DATA, "province_lookup.csv"))

ami_patients <- ami_claims |>
  group_by(pid) |>
  summarise(
    w = max_or_na(w), sex = max_or_na(sex), birth = min(birth), age = max_or_na(age),
    seg = max_or_na(seg), kelas = max_or_na(kelas), prov = max_or_na(prov), kab = max_or_na(kab),
    dyear = max_or_na(dyear), first_yr = min(yr), last_yr = max(yr),
    n_ri = sum(lvl == "RI"), n_rj = sum(lvl == "RJ"),
    ever_recur = any_true(mtype == "MI berulang (I22)"),
    died_inhosp = any_true(fkl14 == 3),
    ever_pci = any_true(pci), ever_cath = any_true(cath), ever_cabg = any_true(cabg), ever_icu = any_true(icu),
    total_cost = sum_or_na(cost),
    .groups = "drop"
  ) |>
  mutate(
    ageband = age_band(age),
    sex_lab = recode(sex, `1` = "Laki-laki", `2` = "Perempuan", .default = "Tidak diketahui"),
    seg_lab = recode(seg,
      `1` = "Bukan Pekerja", `2` = "PBI APBN", `3` = "PBI APBD",
      `4` = "PBPU (Mandiri)", `5` = "PPU", .default = "Missing"
    ),
    pbi = case_when(seg %in% c(2, 3) ~ "PBI (Disubsidi)", seg %in% c(1, 4, 5) ~ "Non-PBI", TRUE ~ "Missing"),
    kelas_lab = recode(kelas, `1` = "Kelas I", `2` = "Kelas II", `3` = "Kelas III", .default = "Tidak diketahui"),
    type = ifelse(ever_recur, "MI berulang (I22)", "MI akut (I21)"),
    island = coalesce(province_lookup$island[match(prov, province_lookup$prov)], "Tidak diketahui"),
    any_ri = n_ri > 0, revasc = ever_pci | ever_cabg
  )

message(sprintf("01_clean: %d AMI claims, %d AMI patients", nrow(ami_claims), nrow(ami_patients)))
