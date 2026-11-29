# Step 24. Objects that several exhibits of the paper share (headline numbers of 2024 and of revascularisation, readers of the pathway list,
# shorthand of the equity chapters). The code is that of the earlier editions. Reads lists A, O, P and FU; writes nothing.
# ---- from the earlier report, chunk c03 ----
# Foundation, 2024 highlights (most policy-relevant): headline numbers of A$y2024, A$y2024_inp; reads A (built
# by R/01_clean.R, 02_tables.R, 03_published.R from data/)
y <- A$y2024
yi <- A$y2024_inp

# ---- from the earlier report, chunk c82 ----
# Pillar J, Revascularisation (interventional-cardiology access): headline numbers of A$revasc_overall; reads A
# (built by R/01_clean.R, 02_tables.R, 03_published.R from data/)
rv <- A$revasc_overall

# ---- from the earlier report, chunk l04p ----
# The six pathways of ARC's ambulatory-care-sensitive-condition analysis (HFN-C-01, Section4_Failure_Pathway.qmd),
# applied to the primary care of the year before each first AMI admission (R/11_pathway.R, list P).
PDV <- function(dim, group, code) { r <- P$path_dist[P$path_dist$dimension == dim & P$path_dist$group == group & P$path_dist$code == code, ]
  if (nrow(r) == 0) c(NA, NA, NA) else c(r$pct, r$lo, r$hi) }
POv <- function(code, m) { r <- P$path_outcome[P$path_outcome$code == code, ]; c(r[[m]], r[[paste0(m, "_lo")]], r[[paste0(m, "_hi")]]) }
PSm <- P$path_summary
PCOL <- c(A = "#475569", B = "#94A3B8", C = NAVY, D = "#4A7BB0", E = "#7B8BA1", F = "#CBD5E1")
PLAB <- c(A = "A. No primary care in the year", B = "B. Primary care, risk not recorded",
          C = "C. Risk managed, last control within 90 days", D = "D. Risk managed, control lapsed",
          E = "E. Referred by primary care", F = "F. Other closure")
P_CAP <- paste("Source: BPJS Kesehatan Sample Data, regular sample (households ~1%) | adults with a first AMI admission (I21/I22 in FKL15A or FKL16)",
               "arriving in 2018 to 2023, active members in the year before, and their primary-care records 1 to 365 days before the admission | weighted PSTV15")

# ---- from the earlier report, chunk m00 ----
# Shorthand for the service and survival tables of this pillar.
oV <- function(dim, grp, m) O$service[O$service$dimension == dim & O$service$group == grp, m]
oVci <- function(dim, grp, m) ci_lab(oV(dim, grp, m), oV(dim, grp, paste0(m, "_lo")), oV(dim, grp, paste0(m, "_hi")))
SA <- O$incidence_agestd
sa_ci <- function(g) ci_lab(SA$age_std[SA$segment == g], SA$age_std_lo[SA$segment == g], SA$age_std_hi[SA$segment == g])
MA <- O$mort30_agestd
ma_ci <- function(g) ci_lab(MA$mort30_age_std[MA$segment == g], MA$mort30_age_std_lo[MA$segment == g], MA$mort30_age_std_hi[MA$segment == g])

# ---- from the earlier report, chunk n00 ----
# Pillar N: code of this chunk
gp_ <- O$gap[O$gap$dimension == "segment" & O$gap$metric == "per100k" & O$gap$year >= 2018, ]

# ---- from the earlier report, chunk c95 ----
# Treatment-gap triangulation: headline numbers of A$rkd; reads A (built by R/01_clean.R, 02_tables.R,
# 03_published.R from data/)
RKD <- !is.null(A$rkd)

# ---- objects that the captions of some exhibits read (each is also computed again, identically, inside the chunk of its exhibit) ----
sx <- A$sex_split |> dplyr::mutate(sex_en = enlab(sex_lab))
co_all <- A$cfr_overall
m30 <- A$mort30
mk <- O$markov
PCS <- "Primary care"; OPS <- "Hospital outpatient"; IPS <- "Hospital admission"
mv <- function(f, t) mk[mk$from == f & mk$to == t, ]
cp <- A$cfr_pathway |> dplyr::mutate(jalur = enlab(jalur), jalur = factor(jalur, levels = rev(jalur)))
allm <- oS("all", "All patients", "mort30")
allS <- oS("all", "All patients", "surv1")
mkn <- O$markov_panel
DR <- O$death_record_group
DRseg <- function(g) DR$pct[DR$dimension == "segment" & DR$group == g]
DRo <- DR$pct[DR$dimension == "segment" & DR$group != "Subsidised, central"]
