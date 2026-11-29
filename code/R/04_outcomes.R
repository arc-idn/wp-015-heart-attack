## ============================================================================
## NCD-E-03  STEP 4: OUTCOMES, ROUTE INTO CARE AND EQUITY (report Pillars K to N)
##
## Reads only analysis/data/ and builds list O, which the four pillars
## "After the admission", "How patients reach care", "Who is treated and who
## survives" and "Is the gap changing?" draw from. Every table is also written to
## outputs/tables/O*.csv, which is what the slide deck reads, so the deck and the
## report cannot disagree.
##
## Inputs (all in analysis/data/):
##   member_raw.rds               membership editions (00_extract.R)
##   member_status_raw.rds        status of each edition (00b_extract_outcomes.R)
##   fkrtl_cohort_claims_raw.rds  every hospital claim of the candidate patients (00b)
##   cohort_fktp_contacts_raw.rds every primary-care visit of the candidate patients (00b)
##   fkrtl_ami_candidates.rds     the INA-CBG package text (FKL19A) of the claims (00_extract.R)
##   published_inputs/            outputs of OTHER works, read only for the
##                                comparisons with the other four conditions
##
## The cohort rule is the one used for every cardiovascular condition in the
## NCD-E-20 survival analysis and the cardiovascular outcome engine, written out
## here in R line by line so the AMI figures re-run from this folder.
## Sourced by the report inside local(); can be run alone with analysis/ as the
## working directory:  O <- local({ source("R/04_outcomes.R", local = TRUE); O })
## ============================================================================
suppressPackageStartupMessages({
  library(data.table)
})
BASE <- if (dir.exists("data")) "." else "analysis"
DATA <- file.path(BASE, "data")
for (f in c("member_raw.rds", "member_status_raw.rds", "fkrtl_cohort_claims_raw.rds", "cohort_fktp_contacts_raw.rds")) {
  if (!file.exists(file.path(DATA, f))) stop("Missing data/", f, ": run R/00_extract.R and R/00b_extract_outcomes.R once")
}

## ---- 1. DECISIONS (each one changes a number; change it here and knit) --------

# Condition: AMI on the admission diagnosis fields FKL15A or FKL16 (the strict
# admission rule of the outcome analyses; wider than nothing, narrower than the
# FKL15A-or-SDX claim definition of chapters 1-16, which counts every AMI contact).
O_CODES <- c("I21", "I22")
# An inpatient episode: FKL10 = 2, both dates present, stay of 0 to 365 days.
O_MAX_STAY <- 365
# Index admission: the person's first AMI episode since 2015 (2015 is the look-back
# year, so a 2015 first episode leaves the person out), discharged 2016 to 2023,
# aged 18 or over (year of admission minus year of birth), with a membership
# edition for the discharge year, whose weight PSTV15 weights the person.
O_DISCHARGE_YEARS <- 2016:2023
O_MIN_AGE <- 18
# Follow-up ends on 31 December 2024; a person is followed while an ACTIVE member.
O_END_YEAR <- 2024
# No cell is reported on fewer than 30 sampled people.
O_MIN_N <- 30
# Return to care is followed for 180 days after a live discharge.
O_BACK_DAYS <- 180
# Codes that make a primary-care visit "cardiometabolic" (as NCD-E-20 c09).
O_CM <- c(
  "E10", "E11", "E12", "E13", "E14", "G45", "I10", "I11", "I110", "I12", "I13", "I130", "I132", "I15",
  "I20", "I21", "I22", "I23", "I24", "I25", "I50", "I60", "I61", "I62", "I63", "I64", "I69", "N18"
)
# Route into the first admission: the window before the arrival date searched for
# a primary-care referral (FKP13 = 2, "rujuk lanjut") and for other contacts.
O_REF_DAYS <- 7
O_PRIOR_DAYS <- 30
# The primary-care tables hold fewer visits before 2017 (1.7 million rows for
# 2015-2016 against 4.3 million for 2017-2018), so the route is read for first
# admissions discharged 2017 to 2023.
O_ROUTE_YEARS <- 2017:2023
# Revascularisation proxy: the INA-CBG package text of the admission (as 01_clean.R).
O_REVASC <- "KARDIOVASKULAR PERKUTAN|BYPASS"
# Periods compared when yearly cells are too small to read one by one.
O_PERIODS <- list("2017 to 2019" = 2017:2019, "2022 to 2023" = 2022:2023)

O_SEG <- c(
  "1" = "Non-worker", "2" = "Subsidised, central", "3" = "Subsidised, regional",
  "4" = "Informal self-paying", "5" = "Formal-sector employee"
)
O_SEG_ORDER <- c("Formal-sector employee", "Informal self-paying", "Non-worker", "Subsidised, central", "Subsidised, regional")
O_AGE <- c("18 to 39", "40 to 54", "55 to 64", "65 to 74", "75 and over")
O_ISLAND_ORDER <- c("Sumatra", "Java", "Bali and Nusa Tenggara", "Kalimantan", "Sulawesi", "Maluku", "Papua")
age_band5 <- function(a) {
  as.character(cut(a, c(17, 39, 54, 64, 74, Inf), labels = O_AGE))
}
island_of <- function(p) {
  fcase(
    p >= 11 & p <= 21, "Sumatra", p >= 31 & p <= 36, "Java", p >= 51 & p <= 53, "Bali and Nusa Tenggara",
    p >= 61 & p <= 65, "Kalimantan", p >= 71 & p <= 76, "Sulawesi", p >= 81 & p <= 82, "Maluku",
    p >= 91 & p <= 96, "Papua"
  )
}
# A code field matches when, upper-cased and without dots, it starts with a prefix.
has_prefix <- function(x, prefixes) {
  y <- gsub(".", "", toupper(fcoalesce(as.character(x), "")), fixed = TRUE)
  Reduce(`|`, lapply(prefixes, function(p) startsWith(y, p)))
}
year_of <- function(d) data.table::year(d)
`%||%` <- function(a, b) if (is.null(a)) b else a
wmean <- function(x, w) sum(x * w) / sum(w)

## ---- 2. MEMBERSHIP: one row per person and covered year -------------------------
# An edition such as "2017-2018" covers both years. One row per person and edition
# (the highest weight where a person appears twice; none does in this extract).
mr <- as.data.table(readRDS(file.path(DATA, "member_raw.rds")))[
  , .(PSTV01, member_year, PSTV03, PSTV05, PSTV08, PSTV09, PSTV15, PSTV18)
]
ms <- as.data.table(readRDS(file.path(DATA, "member_status_raw.rds")))
mr[ms, st := i.member_status, on = .(PSTV01, member_year)]
rm(ms)
setorder(mr, member_year, PSTV01, -PSTV15, na.last = TRUE)
mr <- unique(mr, by = c("member_year", "PSTV01"))
mr[, `:=`(
  pid = as.numeric(PSTV01), y1 = as.integer(substr(member_year, 1, 4)),
  y2 = as.integer(substring(member_year, nchar(member_year) - 3))
)]
stopifnot(all(mr$y2 - mr$y1 %in% 0:1))
pick <- function(d) {
  d[, .(
    pid, w = PSTV15, st, dyear = as.integer(PSTV18), dob = PSTV03,
    sex = fcase(PSTV05 == 1, "Male", PSTV05 == 2, "Female"),
    segment = unname(O_SEG[as.character(as.integer(PSTV08))]), island = island_of(as.integer(PSTV09))
  )]
}
mem <- rbindlist(list(
  pick(mr)[, year := mr$y1],
  pick(mr[y2 > y1])[, year := mr[y2 > y1]$y2]
))
rm(mr)
setkey(mem, pid, year)
death <- mem[!is.na(dyear), .(dyear = min(dyear)), by = pid]

## ---- 3. HOSPITAL EPISODES --------------------------------------------------------
# Claims of one person with the same arrival and discharge dates are one episode.
# Died in hospital: any claim of the episode with FKL14 = 3. Discharged alive:
# every claim with a status has FKL14 1, 2 or 5 (an episode with no status at all
# is neither).
cl <- as.data.table(readRDS(file.path(DATA, "fkrtl_cohort_claims_raw.rds")))
cl[, pid := as.numeric(PSTV01)]
ip <- cl[FKL10 %in% 2 & !is.na(FKL03) & !is.na(FKL04)]
ip <- ip[as.integer(FKL04 - FKL03) >= 0 & as.integer(FKL04 - FKL03) <= O_MAX_STAY]
ip[, ami := has_prefix(FKL15A, O_CODES) | has_prefix(FKL16, O_CODES)]
ep <- ip[, .(
  ami = any(ami), died = any(FKL14 == 3, na.rm = TRUE),
  alive = if (all(is.na(FKL14))) FALSE else all(FKL14[!is.na(FKL14)] %in% c(1, 2, 5))
), by = .(pid, arr = FKL03, dis = FKL04)]
ipdeath <- ep[died == TRUE, .(ipd = min(dis)), by = pid]
# The referral field: an admission claim that names a primary-care facility (FKP02).
gate <- cl[FKL10 %in% 2 & !is.na(FKL03), .(via_fktp = any(fcoalesce(FKP02, "") != "")), by = .(pid, arr = FKL03)]
# Outpatient hospital contacts, for the return to care and the route into care.
op <- unique(cl[FKL10 %in% 1 & !is.na(FKL03), .(pid, d = FKL03)])
rm(ip)

## ---- 4. THE INDEX COHORT ---------------------------------------------------------
steps <- list()
fa <- ep[ami == TRUE][order(pid, arr, dis)]
steps[["AMI inpatient episodes, 2015 to 2024"]] <- nrow(fa)
fa <- fa[!duplicated(pid)]
steps[["People with an AMI episode (first episode kept)"]] <- nrow(fa)
fa <- fa[year_of(arr) >= 2016 & year_of(dis) %in% O_DISCHARGE_YEARS]
steps[["First episode discharged 2016 to 2023 (2015 is the look-back)"]] <- nrow(fa)
fa[, y0 := year_of(dis)]
idx <- mem[fa, on = .(pid, year = y0), nomatch = 0][
  , .(pid, arr, dis, y0 = year, died, alive, w, sex, segment, island, dob)
]
steps[["With a membership edition for the discharge year"]] <- nrow(idx)
idx[, age := year_of(arr) - year_of(dob)]
idx <- idx[!is.na(age) & age >= O_MIN_AGE]
steps[["Aged 18 or over at admission"]] <- nrow(idx)
idx[, `:=`(los = as.integer(dis - arr), age_band = age_band5(age))]
idx <- gate[idx, on = .(pid, arr)]
idx[, via_fktp := fcoalesce(via_fktp, FALSE)]

# readmission after a live discharge: the next inpatient episode of any cause, and
# the next one for AMI itself
nx <- merge(idx[alive == TRUE, .(pid, dis0 = dis)], ep[, .(pid, arr, ami)], by = "pid")[arr > dis0]
re <- nx[, .(
  dd_any = min(as.integer(arr - dis0)),
  dd_same = if (any(ami)) min(as.integer(arr[ami] - dis0[1])) else NA_integer_
), by = pid]
idx <- re[idx, on = "pid"]
idx[, `:=`(
  mort30 = as.integer(died & los <= 30), # died in hospital, within 30 days of arrival
  re30 = as.integer(alive & fcoalesce(dd_any, 1000000L) <= 30),
  re90_same = as.integer(alive & fcoalesce(dd_same, 1000000L) <= 90)
)]

# survival in whole years after the discharge year (as NCD-E-20 c09):
# a death is an in-hospital death (dated) or a death year in the membership file;
# a person is censored at the end of the year before the first later year with no
# ACTIVE edition. A death year recorded before the admission is a record error.
idx <- death[idx, on = "pid"]
idx <- ipdeath[idx, on = "pid"]
idx[, dy := pmin(fcoalesce(dyear, 9999L), fcoalesce(year_of(ipd), 9999L))]
idx[died == TRUE, dy := y0]
steps[["Excluding a death year recorded before the admission"]] <- nrow(idx[!(dy < y0)])
O_excluded_death_before <- nrow(idx[dy < y0])
idx_all <- copy(idx) # before that exclusion; kept to reproduce the NCD-E-20 return-to-care method exactly
idx <- idx[!(dy < y0)]
act <- mem[st == "Active" & pid %in% idx_all$pid & year >= 2017, .(pid, year)]
grid <- CJ(pid = idx_all$pid, year = 2017:O_END_YEAR)[idx_all[, .(pid, y0)], on = "pid"][year > y0]
gap <- grid[!act, on = .(pid, year)][, .(gap = min(year)), by = pid]
idx <- gap[idx, on = "pid"]
idx[, gap := fcoalesce(gap, 9999L)]
idx[, dead := dy <= O_END_YEAR & dy <= gap]
idx[, t := fifelse(dead, dy - y0, pmin(gap - 1L, O_END_YEAR) - y0)]
idx[, t_adj := fifelse(dead, as.numeric(t), t + 0.5)] # deaths in year k precede censoring at its end
O_cohort_steps <- data.frame(step = names(steps), people = unlist(steps), row.names = NULL)

## ---- 5. ESTIMATES AND THEIR 95% CONFIDENCE INTERVALS -----------------------------
# One rule for every interval in Pillars K to N: the sampled patients (or, for the
# admission rates, the sampled member-years) are the units, weighted by PSTV15, with
# no strata or clusters, as in survey::svydesign(ids = ~1, weights = ~w).
#   proportions        survey::svyciprop(method = "logit")
#   rates per 100,000  the ratio estimator of survey::svyratio (numerator first
#                      admissions, denominator active members, both weighted), written
#                      out below because the denominator has millions of rows; checked
#                      against svyratio itself (O$ratio_check)
#   Kaplan-Meier       survival::survfit with the weights, a robust (design-based)
#                      variance and log-log intervals. Without robust = TRUE survfit
#                      treats the weights as counts of people and the interval would
#                      be that of a sample of 300,000.
z95 <- stats::qnorm(0.975)
prop_ci <- function(y, w) {
  ok <- !is.na(y)
  y <- as.numeric(y[ok])
  w <- w[ok]
  if (!length(y)) {
    return(c(est = NA_real_, lo = NA_real_, hi = NA_real_, se = NA_real_))
  }
  p <- sum(w * y) / sum(w)
  if (p <= 0 || p >= 1) { # the logit interval does not exist at 0 or 1
    return(100 * c(est = p, lo = p, hi = p, se = 0))
  }
  des <- survey::svydesign(ids = ~1, weights = ~w, data = data.frame(y = y, w = w))
  r <- survey::svyciprop(~ I(y == 1), des, method = "logit", level = 0.95)
  ci <- as.numeric(attr(r, "ci"))
  100 * c(est = as.numeric(r), lo = ci[1], hi = ci[2], se = as.numeric(survey::SE(r)))
}
km_ci <- function(t, e, w, times) {
  f <- survival::survfit(survival::Surv(t, e) ~ 1,
    weights = w, robust = TRUE, id = seq_along(t),
    conf.type = "log-log"
  )
  s <- summary(f, times = times, extend = TRUE)
  data.frame(
    time = times, S = s$surv, lo = s$lower, hi = s$upper,
    at_risk = vapply(times, function(g) sum(t >= g), 1L),
    events = vapply(times, function(g) sum(t <= g & e == 1), 1L)
  )
}
# the ratio estimator and its linearised standard error, as svyratio computes it
# for a design with ids = ~1 (with-replacement, no finite population correction)
ratio_se <- function(y, x, w) {
  R <- sum(w * y) / sum(w * x)
  n <- length(y)
  c(R = R, se = sqrt(n / (n - 1) * sum((w * (y - R * x))^2)) / sum(w * x))
}
surv_at <- function(d, g = 1) km_ci(d$t_adj, as.integer(d$dead), d$w, g)

O <- list(meta = list(
  built = as.character(Sys.time()),
  rule = "First AMI episode (I21/I22 in FKL15A or FKL16) since 2015, discharged 2016-2023, age 18+, weighted PSTV15",
  ci = "95% CI from the survey design (ids = ~1, weights PSTV15): logit for proportions, ratio estimator for rates, robust log-log for Kaplan-Meier",
  excluded_death_before = O_excluded_death_before
))
O$cohort <- O_cohort_steps
O$km <- km_ci(idx$t_adj, as.integer(idx$dead), idx$w, 0:6)
di <- prop_ci(idx$died, idx$w)
O$index <- data.frame(
  n = nrow(idx), weighted = sum(idx$w), died_index = sum(idx$died),
  pct_died_index = di[["est"]], pct_died_index_lo = di[["lo"]], pct_died_index_hi = di[["hi"]],
  mean_age = wmean(idx$age, idx$w)
)

## ---- 6. OUTCOMES BY GROUP AND YEAR -----------------------------------------------
pc_cols <- function(v, name) setNames(as.list(v[c("est", "lo", "hi", "se")]), paste0(name, c("", "_lo", "_hi", "_se")))
na_cols <- function(name) setNames(as.list(rep(NA_real_, 4)), paste0(name, c("", "_lo", "_hi", "_se")))
cell <- function(d) {
  if (nrow(d) < O_MIN_N) {
    return(NULL)
  }
  a <- d[alive == TRUE]
  s1 <- surv_at(d)
  big <- nrow(a) >= O_MIN_N
  data.frame(c(
    list(n = nrow(d), weighted = sum(d$w), mean_age = wmean(d$age, d$w)),
    pc_cols(prop_ci(d$mort30, d$w), "mort30"),
    list(surv1 = 100 * s1$S, surv1_lo = 100 * s1$lo, surv1_hi = 100 * s1$hi),
    if (big) pc_cols(prop_ci(a$re30, a$w), "re30") else na_cols("re30"),
    if (big) pc_cols(prop_ci(a$re90_same, a$w), "re90_same") else na_cols("re90_same"),
    list(via_fktp = 100 * wmean(d$via_fktp, d$w), los_mean = wmean(d$los, d$w))
  ))
}
DIMS <- c(sex = "sex", age = "age_band", segment = "segment", island = "island")
strata_of <- function(d, year = "all") {
  out <- list(cbind(dimension = "all", group = "All patients", year = year, cell(d)))
  for (dim in names(DIMS)) {
    col <- DIMS[[dim]]
    for (g in sort(unique(na.omit(d[[col]])))) {
      x <- cell(d[get(col) == g])
      if (!is.null(x)) out[[length(out) + 1]] <- cbind(dimension = dim, group = g, year = year, x)
    }
  }
  do.call(rbind, out)
}
O$strata <- rbind(
  strata_of(idx),
  do.call(rbind, lapply(sort(unique(idx$y0)), function(y) strata_of(idx[y0 == y], as.character(y))))
)

# the yearly national outcomes with their intervals, and a test for a trend over
# 2017 to 2023 (2016 carries patients whose earlier admissions predate the
# records): weighted logistic regression with a design-based variance
O$trend <- do.call(rbind, lapply(O_DISCHARGE_YEARS, function(y) {
  d <- idx[y0 == y]
  a <- d[alive == TRUE]
  k <- surv_at(d)
  m <- prop_ci(d$mort30, d$w)
  r <- prop_ci(a$re30, a$w)
  data.frame(
    year = y, n = nrow(d), n_alive = nrow(a),
    mort30 = m[["est"]], mort30_lo = m[["lo"]], mort30_hi = m[["hi"]],
    re30 = r[["est"]], re30_lo = r[["lo"]], re30_hi = r[["hi"]],
    surv1 = 100 * k$S, surv1_lo = 100 * k$lo, surv1_hi = 100 * k$hi, mean_age = wmean(d$age, d$w)
  )
}))
trend_test <- function(d, outcome, adjust = NULL, label = outcome) {
  d <- d[y0 >= 2017]
  des <- survey::svydesign(ids = ~1, weights = ~w, data = as.data.frame(d))
  rhs <- paste(c("I(y0 - 2017)", adjust), collapse = " + ")
  f <- survey::svyglm(stats::as.formula(paste(outcome, "~", rhs)), design = des, family = stats::quasibinomial())
  b <- stats::coef(f)[["I(y0 - 2017)"]]
  se <- sqrt(stats::vcov(f)["I(y0 - 2017)", "I(y0 - 2017)"])
  data.frame(
    outcome = label, or_per_year = exp(b), lo = exp(b - z95 * se), hi = exp(b + z95 * se),
    p = 2 * stats::pnorm(-abs(b / se))
  )
}
O$trend_test <- rbind(
  trend_test(idx, "mort30"), trend_test(idx[alive == TRUE], "re30"),
  # does the trend survive the change in who is admitted? the year term, adjusted for age
  trend_test(idx, "mort30", adjust = "age", label = "mort30, adjusted for age")
)

# Survival here is RECORDED survival. If death years were recorded more fully in
# later years, recorded survival would fall without any change in care: the share
# of in-hospital deaths at the index admission that also carry a death year in
# the membership file (that year or the next) shows how complete recording is.
O$death_record <- as.data.frame(idx[died == TRUE, .(
  deaths = .N, with_death_year = sum(!is.na(dyear) & dyear >= y0 & dyear <= y0 + 1L)
), by = .(year = y0)][order(year)][, pct := 100 * with_death_year / deaths][])
# the same completeness by group: a group whose in-hospital deaths are recorded less fully
# in the membership file has its recorded survival overstated (sampled deaths, unweighted)
O$death_record_group <- as.data.frame(rbindlist(lapply(c("sex", "segment", "island"), function(dc) {
  d <- idx[died == TRUE & !is.na(get(dc)), .(
    deaths = .N, with_death_year = sum(!is.na(dyear) & dyear >= y0 & dyear <= y0 + 1L)
  ), by = dc]
  setnames(d, dc, "group")
  d[, `:=`(dimension = names(DIMS)[DIMS == dc], pct = 100 * with_death_year / deaths)][]
}), use.names = TRUE)[, .(dimension, group, deaths, with_death_year, pct)])

## ---- 6b. EVERY ADMISSION BY YEAR: first and repeat admissions (PI, 10 October 2026) ----
# Pillar F counts deaths over every inpatient claim with AMI anywhere on it (FKL15A or SDX), unweighted; this
# pillar follows each patient's FIRST admission. To read the two on one basis: every AMI admission (an inpatient
# episode with I21/I22 on an admission diagnosis field, the rule of the index cohort), adults, discharged
# 2016-2024, is a FIRST admission when it is the patient's first AMI episode since 2015 and a REPEAT admission
# otherwise. Each admission is weighted by the membership weight of its discharge year. Death in hospital during
# the stay (any length) and within a stay of 30 days; readmission = the next inpatient episode of any cause within
# 30 days of a live discharge, for discharges 2016-2023 (a 2024 discharge has no complete 30 days). Intervals as
# above (prop_ci). Trend tests: death within a 30-day stay 2017-2024, readmission 2017-2023, survey logistic
# regression clustered on the patient, because one patient can contribute several admissions.
adm <- ep[ami == TRUE][order(pid, arr, dis)]
adm[, first := !duplicated(pid)]
adm[, y0 := year_of(dis)]
adm <- mem[adm, on = .(pid, year = y0), nomatch = 0][, .(pid, arr, dis, y0 = year, first, died, alive, w, dob)]
adm[, age := year_of(arr) - year_of(dob)]
adm <- adm[year_of(arr) >= 2016 & y0 %in% 2016:2024 & !is.na(age) & age >= O_MIN_AGE]
adm[, `:=`(los = as.integer(dis - arr), age_band = age_band5(age))]
# the next inpatient episode of any cause after each live discharge
anx <- merge(unique(adm[alive == TRUE, .(pid, dis0 = dis)]), ep[, .(pid, arr)], by = "pid", allow.cartesian = TRUE)[
  arr > dis0, .(dd = min(as.integer(arr - dis0))), by = .(pid, dis0)
]
adm <- anx[adm, on = .(pid, dis0 = dis)]
setnames(adm, "dis0", "dis")
adm[, `:=`(died30 = as.integer(died & los <= 30), re30 = as.integer(alive & fcoalesce(dd, 1000000L) <= 30))]
# a cell of fewer than 30 sampled admissions keeps its counts but reports no estimate (O_MIN_N)
adm_cell <- function(s) {
  a <- s[alive == TRUE & y0 <= 2023]
  none <- c(est = NA_real_, lo = NA_real_, hi = NA_real_, se = NA_real_)
  m <- if (nrow(s) >= O_MIN_N) prop_ci(s$died, s$w) else none
  m30 <- if (nrow(s) >= O_MIN_N) prop_ci(s$died30, s$w) else none
  r <- if (nrow(a) >= O_MIN_N) prop_ci(a$re30, a$w) else none
  data.frame(
    n = nrow(s), weighted = sum(s$w), deaths = sum(s$died), deaths30 = sum(s$died30),
    died = m[["est"]], died_lo = m[["lo"]], died_hi = m[["hi"]],
    died30 = m30[["est"]], died30_lo = m30[["lo"]], died30_hi = m30[["hi"]],
    alive_n = nrow(a), re30 = r[["est"]], re30_lo = r[["lo"]], re30_hi = r[["hi"]],
    los_mean = wmean(s$los, s$w), mean_age = wmean(s$age, s$w)
  )
}
ADM_TYPES <- c("All admissions", "First admission", "Repeat admission")
adm_split <- function(s) list(s, s[first == TRUE], s[first == FALSE])
O$adm_year <- as.data.frame(rbindlist(lapply(2016:2024, function(y) {
  sp <- adm_split(adm[y0 == y])
  rbindlist(lapply(1:3, function(k) cbind(data.table(year = y, type = ADM_TYPES[k]), adm_cell(sp[[k]]))))
})))
# the share of each year's admissions that are repeat admissions
O$adm_repeat_share <- as.data.frame(rbindlist(lapply(2016:2024, function(y) {
  s <- adm[y0 == y]
  r <- prop_ci(!s$first, s$w)
  data.table(year = y, n = nrow(s), repeat_pct = r[["est"]], repeat_lo = r[["lo"]], repeat_hi = r[["hi"]])
})))
# every admission by age band, 2017-2024 pooled (the burden chapter's age panel on the same weighted basis),
# with all ages together in the first rows
O$adm_age <- as.data.frame(rbindlist(lapply(c("All ages", O_AGE), function(g) {
  sp <- adm_split(adm[y0 %in% 2017:2024 & (g == "All ages" | age_band %in% g)])
  rbindlist(lapply(1:3, function(k) cbind(data.table(age_band = g, type = ADM_TYPES[k]), adm_cell(sp[[k]]))))
})))
adm_trend <- function(s, lab, outcome) {
  s <- if (outcome == "re30") s[alive == TRUE & y0 %in% 2017:2023] else s[y0 %in% 2017:2024]
  des <- survey::svydesign(ids = ~pid, weights = ~w, data = as.data.frame(s))
  f <- survey::svyglm(stats::as.formula(paste(outcome, "~ I(y0 - 2017)")), design = des, family = stats::quasibinomial())
  b <- stats::coef(f)[["I(y0 - 2017)"]]
  se <- sqrt(stats::vcov(f)["I(y0 - 2017)", "I(y0 - 2017)"])
  data.frame(
    type = lab, outcome = outcome, or_per_year = exp(b), lo = exp(b - z95 * se), hi = exp(b + z95 * se),
    p = 2 * stats::pnorm(-abs(b / se)), n = nrow(s), patients = length(unique(s$pid))
  )
}
O$adm_trend <- do.call(rbind, lapply(c("died30", "re30"), function(o) {
  sp <- adm_split(adm)
  do.call(rbind, lapply(1:3, function(k) adm_trend(sp[[k]], ADM_TYPES[k], o)))
}))

# Kaplan-Meier by year of discharge: each yearly cohort of first admissions its own curve, followed to the end of
# 2024 (PI, 10 October 2026). Same estimator, follow-up rule and interval as O$km; the completeness of the death
# record for each cohort is O$death_record above.
O$km_year <- as.data.frame(rbindlist(lapply(sort(unique(idx$y0)), function(y) {
  s <- idx[y0 == y]
  cbind(data.table(year = y, n = nrow(s)), km_ci(s$t_adj, as.integer(s$dead), s$w, 0:(O_END_YEAR - y)))
})))

## ---- 7. ADMISSION RATES (SERVICE INCIDENCE) -------------------------------------
# First admissions in year Y per 100,000 ACTIVE members of the group in year Y,
# both weighted. One row per member-year: x = 1 for an active member-year (the
# denominator), y = 1 for the member-year of a first admission (the numerator).
# A patient whose discharge-year edition is not active still counts in the
# numerator, as in the outcome engine, on a row of its own with x = 0.
# The denominator is ACTIVE members aged 18 and over that year (the numerator is adults,
# so members of every age would dilute the groups with more children); the age bands
# divide by the members of that band.
RATE_YEARS <- 2017:2023
rr <- mem[st == "Active" & year %in% RATE_YEARS, .(pid, year, w, sex, segment, island, dob)]
rr[, `:=`(x = 1, y = 0)]
rr[idx[y0 %in% RATE_YEARS, .(pid, year = y0)], y := 1, on = .(pid, year)]
extra <- idx[y0 %in% RATE_YEARS][!rr, on = .(pid, y0 = year)]
rr <- rbind(rr, extra[, .(pid, year = y0, w, sex, segment, island, dob, x = 0, y = 1)])
rr[, age_band := age_band5(year - year_of(dob))]
rr <- rr[y == 1 | !is.na(age_band)]   # adult member-years only (every patient is an adult)
rate_by <- function(by_col, pooled = FALSE) {
  grp <- c(if (!pooled) "year", by_col)
  d <- if (is.null(by_col)) rr else rr[!is.na(get(by_col))]
  x <- d[, {
    v <- ratio_se(y, x, w)
    .(patients = sum(w * y), n = sum(y), members = sum(w * x), per100k = 1e5 * v[["R"]], se = 1e5 * v[["se"]])
  }, by = grp]
  x[, `:=`(lo = pmax(0, per100k - z95 * se), hi = per100k + z95 * se)]
  if (is.null(by_col)) x[, group := "All adult members"] else setnames(x, by_col, "group")
  x[, dimension := if (is.null(by_col)) "all" else names(DIMS)[DIMS == by_col]]
  x[patients > 0 & members > 0]
}
cols_rate <- c("dimension", "group", "patients", "n", "members", "per100k", "lo", "hi", "se")
O$incidence <- as.data.frame(rbindlist(lapply(list(NULL, "sex", "segment", "island", "age_band"), rate_by), use.names = TRUE)[
  , c(cols_rate[1:2], "year", cols_rate[3:9]), with = FALSE
][order(dimension, group, year)])
# pooled 2017 to 2023, the steadier reading for a cross-section
O$incidence_pooled <- as.data.frame(rbindlist(lapply(list(NULL, "sex", "segment", "island", "age_band"), rate_by, pooled = TRUE), use.names = TRUE)[
  , cols_rate,
  with = FALSE
])
# the closed form against survey::svyratio, on one island group (all its member-years)
chk <- rr[island %in% "Papua"]
des <- survey::svydesign(ids = ~1, weights = ~w, data = as.data.frame(chk[, .(y, x, w)]))
sr <- survey::svyratio(~y, ~x, des)
O$ratio_check <- data.frame(
  rows = nrow(chk), svyratio = 1e5 * as.numeric(coef(sr)), svyratio_se = 1e5 * as.numeric(survey::SE(sr)),
  closed_form = 1e5 * ratio_se(chk$y, chk$x, chk$w)[["R"]], closed_form_se = 1e5 * ratio_se(chk$y, chk$x, chk$w)[["se"]]
)
stopifnot(abs(O$ratio_check$svyratio_se - O$ratio_check$closed_form_se) < 1e-6 * O$ratio_check$svyratio_se)
rm(chk, des, sr)
# age-standardised admission rate by segment, adults only: the segments differ in
# age, and the non-worker segment is the oldest. Standard = all active adult
# member-years 2017 to 2023. Variance: the sum of the squared standard weights
# times each age band's variance (bands are independent samples).
ad <- rr[!is.na(age_band)]
std <- ad[x == 1, .(std = sum(w)), by = age_band][, std := std / sum(std)]
sa <- ad[!is.na(segment), {
  v <- ratio_se(y, x, w)
  .(n = sum(y), members = sum(w * x), R = v[["R"]], se = v[["se"]])
}, by = .(segment, age_band)]
sa <- merge(sa, std, by = "age_band")
crude_ad <- ad[!is.na(segment), {
  v <- ratio_se(y, x, w)
  .(crude_adult = 1e5 * v[["R"]], crude_adult_se = 1e5 * v[["se"]])
}, by = segment]
O$incidence_agestd <- as.data.frame(merge(sa[, .(
  n = sum(n), age_std = 1e5 * sum(std * R), age_std_se = 1e5 * sqrt(sum(std^2 * se^2)),
  share_65plus = 100 * sum(members[age_band %in% O_AGE[4:5]]) / sum(members)
), by = segment], crude_ad, by = "segment")[, `:=`(
  age_std_lo = pmax(0, age_std - z95 * age_std_se), age_std_hi = age_std + z95 * age_std_se,
  crude_adult_lo = pmax(0, crude_adult - z95 * crude_adult_se), crude_adult_hi = crude_adult + z95 * crude_adult_se
)][])
# 30-day death by segment, standardised to the cohort's own age mix, same variance rule
cs <- idx[!is.na(segment), {
  v <- ratio_se(mort30, rep(1, .N), w)
  .(m = v[["R"]], se = v[["se"]], n = .N)
}, by = .(segment, age_band)]
cstd <- idx[, .(s = sum(w)), by = age_band][, s := s / sum(s)]
ms <- merge(cs, cstd, by = "age_band")[, .(
  n = sum(n), mort30_age_std = 100 * sum(s * m) / sum(s), se = 100 * sqrt(sum((s / sum(s))^2 * se^2))
), by = segment]
ms[, `:=`(mort30_age_std_lo = pmax(0, mort30_age_std - z95 * se), mort30_age_std_hi = mort30_age_std + z95 * se)]
crude_m <- as.data.table(subset(O$strata, dimension == "segment" & year == "all"))[
  , .(segment = group, mort30_crude = mort30, mort30_crude_lo = mort30_lo, mort30_crude_hi = mort30_hi)
]
O$mort30_agestd <- as.data.frame(merge(ms[, -"se"], crude_m, by = "segment"))

## ---- 8. THE GAP BETWEEN GROUPS, YEAR BY YEAR ------------------------------------
# For each dimension and year: the highest group over the lowest, both named, with
# a 95% interval for the ratio by the delta method on the log scale, from the two
# groups' standard errors (the groups are independent samples).
# Only cells of 30 or more sampled patients enter, for rates as for outcomes.
gap_of <- function(df, metric, value, se_col) {
  d <- as.data.table(df)[dimension %in% c("sex", "segment", "island", "age") & !is.na(get(value))]
  d[, {
    h <- which.max(get(value))
    l <- which.min(get(value))
    vh <- get(value)[h]
    vl <- get(value)[l]
    s <- sqrt((get(se_col)[h] / vh)^2 + (get(se_col)[l] / vl)^2)
    .(
      metric = metric, high_group = group[h], high = vh, low_group = group[l], low = vl,
      ratio = vh / vl, lo = exp(log(vh / vl) - z95 * s), hi = exp(log(vh / vl) + z95 * s), groups = .N
    )
  }, by = .(dimension, year)][groups >= 2]
}
O$gap <- as.data.frame(rbind(
  gap_of(subset(O$incidence, dimension != "age" & n >= O_MIN_N), "per100k", "per100k", "se"),
  gap_of(subset(O$strata, year != "all"), "mort30", "mort30", "mort30_se")
))
# outcome by segment in two periods, each pooled: the reading the sample supports
O$segment_periods <- do.call(rbind, lapply(names(O_PERIODS), function(p) {
  d <- idx[y0 %in% O_PERIODS[[p]] & !is.na(segment)]
  do.call(rbind, lapply(O_SEG_ORDER, function(g) {
    x <- d[segment == g]
    m <- prop_ci(x$mort30, x$w)
    data.frame(period = p, segment = g, n = nrow(x), mort30 = m[["est"]], lo = m[["lo"]], hi = m[["hi"]])
  }))
}))

## ---- 9. SERVICE AFTER THE ADMISSION: revascularisation, return to care ----------
# PCI or bypass surgery during the first admission, read from the INA-CBG package
# text of the admission's claims (a proxy: the package names the procedure).
cand <- as.data.table(readRDS(file.path(DATA, "fkrtl_ami_candidates.rds")))[
  FKL10 %in% 2, .(pid = as.numeric(PSTV01), arr = FKL03, dis = FKL04, FKL19A)
]
rv <- cand[idx[, .(pid, arr, dis)], on = .(pid, arr, dis), nomatch = 0][
  , .(revasc = if (all(is.na(FKL19A))) NA else any(grepl(O_REVASC, toupper(FKL19A)), na.rm = TRUE)),
  by = .(pid)
]
idx <- rv[idx, on = "pid"]
rm(cand)

# Return to care after a live discharge (as NCD-E-20 c10): first primary-care visit
# of any kind; first one recording a cardiometabolic condition; first test billed
# under the chronic-disease programme label (PRB/Prolanis); first hospital
# outpatient claim. Kaplan-Meier on days, censored at 180 days, at 31 December
# 2024, at an in-hospital death at a later admission, and at 31 December of the
# discharge year when the person has no active edition the next year.
tp <- as.data.table(readRDS(file.path(DATA, "cohort_fktp_contacts_raw.rds")))
tp[, pid := as.numeric(PSTV01)]
tpu <- unique(tp[!is.na(date_kap), .(
  pid, d = date_kap, cm = has_prefix(FKP15, O_CM),
  prb = grepl("PRB/Prolanis", fcoalesce(PNK16, ""), fixed = TRUE)
)])
back_km <- function(cohort, grid = c(7, 14, 30, 60, 90, 120, 150, 180)) {
  dc <- cohort[alive == TRUE & y0 <= 2023, .(pid, dis, y0, w)]
  nxt_act <- mem[dc[, .(pid, year = y0 + 1L)], on = .(pid, year)][, .(act = any(st %in% "Active")), by = pid]
  dc <- nxt_act[dc, on = "pid"]
  dc <- ipdeath[dc, on = "pid"]
  dc[, cens := pmin(
    O_BACK_DAYS, as.integer(as.Date("2024-12-31") - dis),
    fifelse(!is.na(ipd) & ipd > dis, as.integer(ipd - dis), 999L),
    fifelse(fcoalesce(act, FALSE), 999L, as.integer(as.Date(paste0(y0, "-12-31")) - dis))
  )]
  src <- list(
    fktp_any = tpu[, .(pid, d)], fktp_cm = tpu[cm == TRUE, .(pid, d)],
    prb_test = tpu[prb == TRUE, .(pid, d)], hosp_op = op
  )
  rbindlist(lapply(names(src), function(k) {
    x <- merge(dc[, .(pid, dis)], src[[k]], by = "pid")[d > dis & d <= dis + O_BACK_DAYS]
    nx <- x[, .(dd = min(as.integer(d - dis))), by = pid]
    z <- nx[dc, on = "pid"]
    ev <- !is.na(z$dd) & z$dd <= z$cens
    tt <- fifelse(ev, as.numeric(z$dd), z$cens + 0.5)
    k_ <- km_ci(tt, as.integer(ev), z$w, grid)
    data.table(outcome = k, k_,
      cum = 100 * (1 - k_$S), cum_lo = 100 * (1 - k_$hi), cum_hi = 100 * (1 - k_$lo),
      n_discharges = nrow(z)
    )
  }))
}
O$back <- as.data.frame(back_km(idx))
O$back_ncde20_method <- as.data.frame(back_km(idx_all)) # the cohort before the death-year exclusion, for the cross-check

# per person, for the equity tables: seen in primary care within 30 and 90 days
pp <- idx[alive == TRUE & y0 <= 2023, .(pid, dis)]
first_after <- function(src) merge(pp, src, by = "pid")[d > dis, .(dd = min(as.integer(d - dis))), by = pid]
fa_any <- first_after(tpu[, .(pid, d)])
fa_cm <- first_after(tpu[cm == TRUE, .(pid, d)])
idx[, back_any30 := pid %in% fa_any[dd <= 30]$pid]
idx[, back_cm90 := pid %in% fa_cm[dd <= 90]$pid]
service_cell <- function(d) {
  a <- d[alive == TRUE & y0 <= 2023]
  r <- d[!is.na(revasc)]
  if (nrow(d) < O_MIN_N) {
    return(NULL)
  }
  big_a <- nrow(a) >= O_MIN_N
  data.frame(c(
    list(n = nrow(d)),
    if (nrow(r) >= O_MIN_N) pc_cols(prop_ci(r$revasc, r$w), "revasc") else na_cols("revasc"),
    if (big_a) pc_cols(prop_ci(a$re30, a$w), "re30") else na_cols("re30"),
    if (big_a) pc_cols(prop_ci(a$back_any30, a$w), "back_any30") else na_cols("back_any30"),
    if (big_a) pc_cols(prop_ci(a$back_cm90, a$w), "back_cm90") else na_cols("back_cm90"),
    list(los_mean = wmean(d$los, d$w))
  ))
}
O$service <- do.call(rbind, c(
  list(cbind(dimension = "all", group = "All patients", service_cell(idx))),
  unlist(lapply(names(DIMS), function(dim) {
    col <- DIMS[[dim]]
    lapply(sort(unique(na.omit(idx[[col]]))), function(g) {
      x <- service_cell(idx[get(col) == g])
      if (!is.null(x)) cbind(dimension = dim, group = g, x)
    })
  }), recursive = FALSE)
))

## ---- 10. THE ROUTE INTO THE FIRST ADMISSION -------------------------------------
# What the records show in the days before the first AMI admission, in order:
#   referred onward by primary care (FKP13 = 2) in the 7 days up to the arrival day;
#   else a hospital outpatient claim in the 30 days before arrival;
#   else a primary-care visit in the 30 days before arrival, not referred;
#   else no recorded contact in the 30 days before arrival.
tpr <- unique(tp[!is.na(date_kap), .(pid, d = date_kap, ref = FKP13 %in% 2)])
pre <- function(src, lo, hi) {
  x <- merge(idx[y0 %in% O_ROUTE_YEARS, .(pid, arr)], src, by = "pid")
  unique(x[d >= arr - lo & d <= arr - hi]$pid)
}
ref7 <- pre(tpr[ref == TRUE, .(pid, d)], O_REF_DAYS, 0)
op30 <- pre(op, O_PRIOR_DAYS, 1)
pc30 <- pre(tpr[, .(pid, d)], O_PRIOR_DAYS, 1)
ROUTES <- c(
  "Referred by primary care in the week before", "Hospital clinic visit in the month before",
  "Primary-care visit in the month before, not referred", "No recorded contact in the month before"
)
idx[, route := fcase(
  !y0 %in% O_ROUTE_YEARS, NA_character_,
  pid %in% ref7, ROUTES[1], pid %in% op30, ROUTES[2], pid %in% pc30, ROUTES[3],
  default = ROUTES[4]
)]
rt <- idx[!is.na(route)]
# each route's share of the group's first admissions, with its interval
route_tab <- function(d, by_col = NULL) {
  groups <- if (is.null(by_col)) list(d) else split(d[!is.na(get(by_col))], by = by_col, keep.by = TRUE)
  rbindlist(lapply(groups, function(g) {
    rbindlist(lapply(ROUTES, function(r) {
      v <- prop_ci(g$route == r, g$w)
      out <- data.table(route = r, w = sum(g$w[g$route == r]), n = sum(g$route == r),
                        pct = v[["est"]], lo = v[["lo"]], hi = v[["hi"]], n_group = nrow(g))
      if (!is.null(by_col)) out[, (by_col) := g[[by_col]][1]]
      out
    }))
  }))
}
O$route <- as.data.frame(route_tab(rt))
O$route_year <- as.data.frame(route_tab(rt, "y0")[order(y0, match(route, ROUTES))])
O$route_segment <- as.data.frame(route_tab(rt, "segment")[order(segment, match(route, ROUTES))])
O$route_island <- as.data.frame(route_tab(rt, "island")[order(island, match(route, ROUTES))])
O$route_outcome <- as.data.frame(rbindlist(lapply(ROUTES, function(r) {
  g <- rt[route == r]
  m <- prop_ci(g$mort30, g$w)
  data.table(route = r, n = nrow(g), mort30 = m[["est"]], mort30_lo = m[["lo"]], mort30_hi = m[["hi"]], mean_age = wmean(g$age, g$w))
})))
# the referral field against the referral seen in primary-care records
O$route_key <- data.frame(
  index_admissions = nrow(rt), via_fktp_pct = 100 * wmean(rt$via_fktp, rt$w),
  referred_week_before = sum(rt$route == ROUTES[1]),
  referred_with_key = sum(rt$route == ROUTES[1] & rt$via_fktp)
)

## ---- 10b. TRANSITIONS BETWEEN PLACES OF CARE: a Markov view after the first admission (PI, 10 October 2026) ----
# Panel: adults with a first AMI admission arriving 2017-2022 (so that 24 months fall inside the records), members
# through the two editions after the admission year (an active or dead status each year, or a recorded death),
# followed for 24 months from the arrival day. Every cardiometabolic contact in those 24 months is a state: primary
# care (a visit recording an O_CM code), hospital outpatient (an outpatient claim with an O_CM code on FKL15A or
# FKL16) or hospital admission (an inpatient claim with the same; stay of 0 to 365 days); the first admission is every
# patient's first state. The next state is the next contact within 90 days (counted from discharge after an
# admission), death in hospital at an admission, or no contact within 90 days, so each origin's transitions sum to
# 100%. Same-day contacts count once, at the highest level (admission, then hospital outpatient, then primary care);
# a contact during a stay belongs to the stay. Origins whose 90 days run past the 24 months are left out, so each
# transition is fully observed. A death outside hospital has no date in the records, so it shows as no contact.
# Weighted by the person's membership weight; 95% CI from the survey design clustered on the person, because one
# person contributes several transitions (logit; at 0 or 100% no interval, as prop_ci).
O_MK_DAYS <- 90
O_MK_WINDOW <- 730
O_MK_YEARS <- 2017:2022
MK_STATE <- c(`1` = "Primary care", `2` = "Hospital outpatient", `3` = "Hospital admission")
MK_TO <- c(unname(MK_STATE), "Died in hospital", "No contact within 90 days")
prop_ci_clu <- function(y, w, id) {
  y <- as.numeric(y)
  p <- sum(w * y) / sum(w)
  if (p <= 0 || p >= 1) {
    return(100 * c(est = p, lo = p, hi = p))
  }
  des <- survey::svydesign(ids = ~id, weights = ~w, data = data.frame(y = y, w = w, id = id))
  ci <- as.numeric(attr(survey::svyciprop(~ I(y == 1), des, method = "logit", level = 0.95), "ci"))
  100 * c(est = p, lo = ci[1], hi = ci[2])
}
mkp <- idx[year_of(arr) %in% O_MK_YEARS, .(pid, d0 = arr, E = year_of(arr), w, dy)]
mk_grid <- mkp[, .(year = E + 1:2), by = .(pid, E, dy)]
mk_grid <- mem[, .(pid, year, st)][mk_grid, on = .(pid, year)]
mk_ok <- mk_grid[, .(ok = all((!is.na(st) & st %in% c("Active", "Dead")) | dy <= year)), by = pid]
O_mk_steps <- c(first_admissions_2017_2022 = nrow(mkp), members_next_two_editions = sum(mk_ok$ok))
mkp <- mkp[pid %in% mk_ok[ok == TRUE]$pid]
mk_h <- cl[pid %in% mkp$pid & FKL10 %in% 1:2 & !is.na(FKL03) & !is.na(FKL04) & FKL04 >= FKL03 &
             (has_prefix(FKL15A, O_CM) | has_prefix(FKL16, O_CM))]
mk_h <- mk_h[!(FKL10 == 2 & as.integer(FKL04 - FKL03) > O_MAX_STAY)]
mk_h <- mk_h[, .(pid, d = FKL03, lvl = fifelse(FKL10 == 2, 3L, 2L), dis = fifelse(FKL10 == 2, FKL04, FKL03),
                 died = FKL10 == 2 & FKL14 %in% 3)]
mk_p <- tp[pid %in% mkp$pid & !is.na(date_kap) & has_prefix(FKP15, O_CM), .(pid, d = date_kap, lvl = 1L, dis = date_kap, died = FALSE)]
mk <- rbind(mk_h, mk_p)[mkp, on = "pid", nomatch = 0][d >= d0 & d <= d0 + O_MK_WINDOW]
# same-day contacts once, at the highest level
mk <- mk[, .SD[lvl == max(lvl)], by = .(pid, d)][, .(lvl = lvl[1], dis = max(dis), died = any(died), d0 = d0[1], w = w[1]), by = .(pid, d)]
setorder(mk, pid, d)
# a contact inside an earlier stay belongs to that stay (a transfer extends it)
mk[, stay_end := cummax(as.numeric(fifelse(lvl == 3L, dis, as.Date("1900-01-01")))), by = pid]
mk[, prev_end := shift(stay_end, fill = -Inf), by = pid]
mk <- mk[as.numeric(d) > prev_end]
mk[, `:=`(end = fifelse(lvl == 3L, dis, d), nxt = shift(lvl, type = "lead"), entry = seq_len(.N) == 1L), by = pid]
mk[, gap := as.integer(shift(d, type = "lead") - end), by = pid]
mk[, `:=`(
  from = unname(MK_STATE[as.character(lvl)]),
  to = fcase(died, "Died in hospital", !is.na(gap) & gap <= O_MK_DAYS, unname(MK_STATE[as.character(nxt)]),
             default = "No contact within 90 days"),
  observed = died | as.numeric(end) + O_MK_DAYS <= as.numeric(d0) + O_MK_WINDOW
)]
# every patient enters at the first admission (the index episode carries an AMI admission diagnosis)
stopifnot(all(mk[entry == TRUE]$lvl == 3L), uniqueN(mk$pid) == nrow(mkp))
O$markov <- as.data.frame(rbindlist(lapply(unname(MK_STATE), function(f) {
  s <- mk[observed == TRUE & from == f]
  rbindlist(lapply(MK_TO, function(t) {
    if (t == "Died in hospital" && f != "Hospital admission") return(NULL)
    v <- prop_ci_clu(s$to == t, s$w, s$pid)
    data.table(from = f, to = t, transitions = sum(s$to == t), origin_transitions = nrow(s), people = uniqueN(s$pid),
               pct = v[["est"]], lo = v[["lo"]], hi = v[["hi"]])
  }))
})))
O$markov_panel <- data.frame(step = c(names(O_mk_steps), "contacts", "contacts_fully_observed"),
                             n = c(unname(O_mk_steps), nrow(mk), sum(mk$observed)))
stopifnot(all(abs(tapply(O$markov$pct, O$markov$from, sum) - 100) < 1e-6))
rm(mk_grid, mk_ok, mk_h, mk_p)

## ---- 11. PUBLISHED INPUTS FROM OTHER WORKS (comparison panels only) --------------
PUB <- file.path(DATA, "published_inputs")
pub <- function(f) read.csv(file.path(PUB, f), stringsAsFactors = FALSE, check.names = FALSE)
O$pub_strata <- subset(pub("cv_outcomes_strata.csv"), dimension == "all" & year == "all")
O$pub_km <- pub("c09_survival.csv")
O$pub_flow_condition <- pub("c07b_flow_condition.csv")
O$pub_flow_nodes <- pub("c07b_flow_nodes.csv")
O$pub_km_index <- pub("c09_survival_index.csv")
O$pub_back <- pub("c10_back.csv")

## ---- 12. COMPANION TABLES FOR THE DECK AND THE WORKBOOK -------------------------
OT <- file.path(BASE, "outputs", "tables")
dir.create(OT, showWarnings = FALSE, recursive = TRUE)
for (k in c(
  "cohort", "km", "index", "ratio_check", "strata", "trend", "trend_test", "incidence", "incidence_pooled", "incidence_agestd",
  "mort30_agestd", "gap", "segment_periods", "back", "service", "route", "route_year", "route_segment",
  "route_outcome", "route_key", "route_island", "death_record", "death_record_group",
  "adm_year", "adm_repeat_share", "adm_age", "adm_trend", "km_year", "markov", "markov_panel"
)) {
  write.csv(O[[k]], file.path(OT, paste0("O_", k, ".csv")), row.names = FALSE)
}
O$idx_n <- nrow(idx)
# mem, tp and tpu stay for R/11_pathway.R and R/12_followup.R, which remove them (edition 6, 15 October 2026)
rm(cl, ep, tpr, rr, ad, idx_all, adm, anx, mk, mkp)
invisible(gc(FALSE))
message(sprintf("04_outcomes: %d first AMI admissions, 1-year survival %.1f%%", nrow(idx), 100 * O$km$S[O$km$time == 1]))
