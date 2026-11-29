# Step 21. Loads the objects of the paper: list A (cleaning and tables of Pillars A to J), lists O, P and FU (outcomes, pathways and follow-up of
# Pillars K to N), the companion-table writer wcsv(), the number formats, the chart colours and the English display labels. The code is that of the
# earlier editions, moved here from the report file without change. Reads data/ (through R/01_clean.R, 02_tables.R, 03_published.R, 04_outcomes.R,
# 11_pathway.R, 12_followup.R); writes outputs/tables/*.csv (through wcsv).
# Rerun cleaning and all recoverable analysis from local data on every Knit.
if (!dir.exists("data")) stop("Missing analysis/data/: restore the local extracts")
A <- local({
  source("R/01_clean.R", local = TRUE)
  source("R/02_tables.R", local = TRUE)
  A
})
# Pillars K to N: first admissions, outcomes, route into care and equity (R/04_outcomes.R,
# reads data/ and data/published_inputs/; writes outputs/tables/O_*.csv, which the slide deck reads)
# R/11_pathway.R classifies the primary care of the year before each first admission into the six pathways of ARC's
# ACSC analysis (list P); R/12_followup.R reads outpatient follow-up within 30 days of a live discharge, the total and
# by place, and readmission within 30 days and one year (list FU).
OPF <- local({
  source("R/04_outcomes.R", local = TRUE)
  source("R/11_pathway.R", local = TRUE)
  source("R/12_followup.R", local = TRUE)
  list(O = O, P = P, FU = FU)
})
O <- OPF$O
P <- OPF$P
FU <- OPF$FU
rm(OPF)
OUT_DIR <- "outputs"
if (!dir.exists(OUT_DIR)) dir.create(OUT_DIR)
TBL <- file.path(OUT_DIR, "tables")
if (!dir.exists(TBL)) dir.create(TBL)
wcsv <- function(df, name) {
  write.csv(df, file.path(TBL, paste0(name, ".csv")), row.names = FALSE)
  df
}
# Names of the three-character ICD-10 codes: the dictionary labels of the claims files (data/icd10_3char.csv, columns icd3 and name).
ICDLAB <- tryCatch(setNames(read.csv("data/icd10_3char.csv", stringsAsFactors = FALSE)[, c("icd3", "name")], c("icd3", "disease")), error = function(e) data.frame(icd3 = character(), disease = character()))
icdname <- function(code) {
  d <- ICDLAB$disease[match(code, ICDLAB$icd3)]
  ifelse(is.na(d) | d == "", "(see ICD-10)", d)
}
## ARC house multi-hue palette
NAVY <- "#1E3A5F"
BLUE <- "#5f8fbf"
TEAL <- "#1F5E6B"
AMBER <- ARC_GOLD
RED <- ARC_DEEP
PURPLE <- "#6E1A34"
GREEN <- "#51766f"
ORANGE <- ARC_RUST
GREY <- ARC_MUTED
ARCBR <- c(NAVY, BLUE, TEAL, AMBER, RED, PURPLE, GREEN, ORANGE, GREY)
INK <- NAVY
NAVY2 <- NAVY
STEEL <- BLUE
MIST <- "#93b4d6"
LGRAY <- "#eef2f6"
PANEL <- "#f7f9fb"
GRID <- "#dbe3ea"
INKLAB <- NAVY
ABLAB <- c("<40", "40-54", "55-64", "65-74", "75+")
TYPE_COLS <- c("MI akut (I21)" = BLUE, "MI berulang (I22)" = RED)
SEV_COLS <- c("2 Ringan" = TEAL, "3 Sedang" = AMBER, "4 Berat" = RED, "9 Lainnya" = GREY)
LVL_COLS <- c("Rawat Jalan" = BLUE, "Rawat Inap" = NAVY, "RJ" = BLUE, "RI" = NAVY)
ABAND_COLS <- c("<40" = TEAL, "40-54" = GREEN, "55-64" = AMBER, "65-74" = ORANGE, "75+" = RED)
ISL_COLS <- c("Jawa" = NAVY, "Sumatera" = BLUE, "Sulawesi" = TEAL, "Kalimantan" = AMBER, "Bali-Nusra" = GREEN, "Maluku-Papua" = PURPLE, "Unknown" = GREY)
SEQ <- ARC_HEAT # sequential navy ramp for gt heat
SEQ_R <- c("#f6e7dc", ARC_DEEP) # sequential red ramp for mortality
fmt <- function(x) formatC(round(as.numeric(x)), format = "d", big.mark = ",")
pc1 <- function(x) paste0(formatC(x, format = "f", digits = 1), "%")
pc2 <- function(x) paste0(formatC(x, format = "f", digits = 2), "%")
yrx <- function() scale_x_continuous(breaks = 2015:2024, labels = function(x) paste0("'", substr(x, 3, 4)))
th <- function(b = 12) theme_arc(b)
gfmt <- function(g) gt_arc(g)
CAP <- "Source: BPJS Kesehatan Sample Data 2017-2024 (member-joined FKRTL cohort) | regular sample (households ~1%) | AMI I21/I22 (FKL15A or SDX) | weighted PSTV15 (national projection of JKN members)"

## ---- English relabel lookups (fix Indonesian factor levels coming from the shared engine; province & other proper nouns kept as-is) ----
EN_LEVEL <- c(
  # sex
  "Laki-laki" = "Male", "Perempuan" = "Female",
  # ward class
  "Kelas I" = "Class I", "Kelas II" = "Class II", "Kelas III" = "Class III", "Tidak diketahui" = "Unknown",
  # segment
  "Bukan Pekerja" = "Non-worker (BP)", "PPU" = "Formal-sector employee (PPU)", "PBPU (Mandiri)" = "Informal self-paying (PBPU)",
  "PBI APBN" = "PBI central-subsidised", "PBI APBD" = "PBI regional-subsidised",
  # island / island-unknown handled above via Tidak diketahui
  # severity
  "2 Ringan" = "2 Mild", "3 Sedang" = "3 Moderate", "4 Berat" = "4 Severe", "9 Lainnya" = "9 Other",
  # care level
  "RJ" = "Outpatient", "RI" = "Inpatient", "Rawat Jalan" = "Outpatient", "Rawat Inap" = "Inpatient",
  # MI type
  "MI akut (I21)" = "Acute MI (I21)", "MI berulang (I22)" = "Subsequent MI (I22)",
  # hospital class / ownership
  "RS Kelas A" = "Hospital Class A", "RS Kelas B" = "Hospital Class B", "RS Kelas C" = "Hospital Class C",
  "RS Kelas D" = "Hospital Class D", "RS Khusus" = "Specialty hospital", "Lainnya/Missing" = "Other/Missing",
  "Publik" = "Public", "Swasta" = "Private",
  # coverage / service pattern
  "Pernah rawat inap" = "Ever inpatient", "Hanya rawat jalan FKRTL" = "FKRTL outpatient only",
  # referrer type
  "Rumah Sakit" = "Hospital", "Puskesmas" = "Puskesmas", "Klinik Pratama" = "Primary clinic", "Dokter Umum" = "General practitioner",
  "Klinik Utama" = "Main clinic", "Apotik" = "Pharmacy", "Pemerintah" = "Government",
  # comorbidity
  "Hipertensi (I10-15)" = "Hypertension (I10-15)", "Gagal Jantung (I50)" = "Heart failure (I50)", "Diabetes (E10-14)" = "Diabetes (E10-14)",
  "Dislipidemia (E78)" = "Dyslipidaemia (E78)", "Penyakit Pernapasan Kronik (J40-47)" = "Chronic respiratory disease (J40-47)",
  "Penyakit Ginjal Kronik (N17-19)" = "Chronic kidney disease (N17-19)", "Stroke (I60-69)" = "Stroke (I60-69)",
  "Obesitas/Metabolik (E65-68)" = "Obesity/Metabolic (E65-68)",
  # cost revasc / modality
  "Dengan revaskularisasi" = "With revascularisation", "Tanpa revaskularisasi" = "Without revascularisation",
  "Dengan revaskularisasi (PCI/CABG)" = "With revascularisation (PCI/CABG)",
  "CABG (bedah pintas)" = "CABG (bypass surgery)", "PCI (intervensi perkutan)" = "PCI (percutaneous intervention)",
  "Kateterisasi saja (tanpa PCI/CABG)" = "Catheterisation only (no PCI/CABG)", "Tanpa prosedur revaskularisasi" = "No revascularisation procedure",
  # PBI grouping
  "PBI (disubsidi)" = "PBI (subsidised)", "PBI (Disubsidi)" = "PBI (subsidised)", "Non-PBI" = "Non-PBI",
  # case-definition pathways
  "AMI diagnosis utama (FKL15A I21/I22)" = "AMI primary diagnosis (FKL15A I21/I22)",
  "AMI hanya diagnosis sekunder (SDX)" = "AMI secondary diagnosis only (SDX)",
  "FKL15A diagnosis utama (I21/I22)" = "FKL15A primary diagnosis (I21/I22)",
  "SDX diagnosis sekunder saja (utama bukan AMI)" = "SDX secondary diagnosis only (primary not AMI)",
  "Hanya Z09 administratif (dikeluarkan)" = "Z09 administrative only (excluded)"
)
## table1 characteristic (group) names
EN_CHAR <- c("Jenis Kelamin" = "Sex", "Kelas Rawat" = "Ward class", "Kelompok Usia" = "Age group", "Pulau" = "Island", "Segmentasi" = "Segment")
enlab <- function(x) {
  x <- as.character(x)
  ifelse(is.na(EN_LEVEL[x]), x, EN_LEVEL[x])
}
enchar <- function(x) {
  x <- as.character(x)
  ifelse(is.na(EN_CHAR[x]), x, EN_CHAR[x])
}
## relabel any named vector's names (for TYPE_COLS etc.)
enkey <- function(v) {
  names(v) <- enlab(names(v))
  v
}
TYPE_COLS <- enkey(TYPE_COLS)
SEV_COLS <- enkey(SEV_COLS)
LVL_COLS <- enkey(LVL_COLS)
## English-ify engine-generated inverse-care-law sentence (keeps the numbers, translates the Indonesian words)
if (!is.null(A$icl_text)) {
  A$icl_text <- A$icl_text |>
    gsub("PBPU \\(mandiri\\)", "PBPU (self-paying)", x = _) |>
    gsub("mandiri", "self-paying", x = _) |>
    gsub("served-rate", "served rate", x = _)
}
## English gloss for official INA-CBG group descriptions (word-level; source labels are the Indonesian INA-CBG scheme names)
CBG_WORDS <- c(
  "INFARK" = "INFARCTION", "MYOKARD" = "MYOCARDIAL", "MIOKARD" = "MYOCARDIAL", "AKUT" = "ACUTE",
  "RINGAN" = "MILD", "SEDANG" = "MODERATE", "BERAT" = "SEVERE", "PENYAKIT" = "DISEASE", "KRONIS" = "CHRONIC",
  "KECIL" = "MINOR", "BESAR" = "MAJOR", "LAIN-LAIN" = "OTHER", "LAINLAIN" = "OTHER", "LAIN" = "OTHER",
  "PROSEDUR" = "PROCEDURE", "EKOKARDIOGRAFI" = "ECHOCARDIOGRAPHY", "KARDIOVASKULAR" = "CARDIOVASCULAR",
  "KARDIOVASKULER" = "CARDIOVASCULAR", "PERKUTAN" = "PERCUTANEOUS", "KONSULTASI" = "CONSULTATION",
  "ATAU" = "OR", "PEMERIKSAAN" = "EXAMINATION", "DAN" = "AND", "ARITMIA" = "ARRHYTHMIA",
  "ANGINA" = "ANGINA", "PEKTORIS" = "PECTORIS", "NYERI" = "CHEST", "DADA" = "PAIN", "GAGAL" = "FAILURE", "JANTUNG" = "HEART"
)
en_cbg <- function(x) {
  x <- toupper(as.character(x))
  for (k in names(CBG_WORDS)) x <- gsub(paste0("\\b", k, "\\b"), CBG_WORDS[[k]], x)
  x <- gsub("CHEST PAIN", "CHEST PAIN", x)
  x <- gsub("\\s+", " ", trimws(x))
  x
}
