## ============================================================================
## NCD-E-03  STEP 12: OUTPATIENT FOLLOW-UP AND READMISSION AFTER A LIVE DISCHARGE
##
## Follow-up after a heart-attack discharge read as one total first, an outpatient visit within 30 days in
## primary care (FKTP) or at a hospital clinic (FKRTL outpatient) counted together, and only then by place:
## primary care only, hospital clinic only, both. A return as an inpatient is a readmission, not follow-up;
## readmission within one year is a performance indicator. Every measure by year of discharge, membership
## segment, age band and island group, with 95% intervals. The same measures as on the stroke and
## heart-failure cards (NCD-N-04 R/06_followup.R, NCD-E-06 R/12_followup.R); PI, 15 October 2026.
##
## Runs after R/04_outcomes.R and R/11_pathway.R in the same environment (it reads idx, mem, tpu, op, ipdeath,
## prop_ci(), km_ci(), O$strata). Builds list FU and writes every table to outputs/followup/*.csv, which the deck
## also reads; then removes mem, tp and tpu, which R/04_outcomes.R kept for it.
## ============================================================================
suppressPackageStartupMessages(library(dplyr))
stopifnot(exists("idx"), exists("mem"), exists("tpu"), exists("op"))
f_ <- function(x) !is.na(x) & x
ci3 <- function(y, w) unname(prop_ci(y, w)[c("est", "lo", "hi")])

## ---- 1. DECISIONS (each one changes a number; change it here and knit) ------------------------
FU_DAYS <- 30          # an outpatient record dated 1 to 30 days after the discharge day
READMIT_ANY <- 30
READMIT_YEAR <- 365
# Who is followed: live discharges of 2016-2023 (as the return to care of R/04_outcomes.R section 9) who were
# alive and still members on day 30: follow-up stops at an in-hospital death at a later admission, at the end of
# 2024, and at the end of the discharge year when there is no active edition the next year. A patient who died
# or left JKN before day 30 could not be seen and is not counted as unseen; the three places add up to the total.
# Readmission: a later inpatient episode 1 to 30 and 1 to 365 days after a live discharge, any cause, over every
# live discharge (as the 30-day readmission of Pillar K). A death before a readmission counts as not readmitted
# (a cumulative incidence with death as a competing event); discharges end in 2023 and claims run to the end of
# 2024, so no one is cut short by the end of data. A member whose membership lapses cannot be readmitted under
# JKN, so the one-year share is a floor; ra_lapse counts the patients with no active membership in the year
# after discharge and no death recorded by then.

## ---- 2. FOLLOW-UP WITHIN 30 DAYS: the total, then by place ------------------------------------------
act <- as.data.frame(mem[st %in% "Active", .(pid, year)]) |> distinct()
ipd_ <- as.data.frame(ipdeath)
base <- as.data.frame(idx[alive == TRUE & y0 <= 2023]) |>
  left_join(act |> transmute(pid, y0 = year - 1L, act_next = TRUE), by = c("pid", "y0")) |>
  mutate(act_next = coalesce(act_next, FALSE),
         cens = pmin(O_BACK_DAYS, as.integer(as.Date("2024-12-31") - dis),
                     ifelse(!is.na(ipd) & ipd > dis, as.integer(ipd - dis), 999L),
                     ifelse(act_next, 999L, as.integer(as.Date(paste0(y0, "-12-31")) - dis))))
first_dd <- function(src) base |> select(pid, dis) |> inner_join(as.data.frame(src)[, c("pid", "d")], by = "pid", relationship = "many-to-many") |>
  filter(d > dis, d <= dis + O_BACK_DAYS) |> group_by(pid) |> summarise(dd = min(as.integer(d - dis)), .groups = "drop")
base <- base |> left_join(first_dd(tpu) |> rename(dd_fktp_any = dd), by = "pid") |>
  left_join(first_dd(op) |> rename(dd_hosp_op = dd), by = "pid")
fu <- base |> filter(cens >= FU_DAYS) |>
  mutate(fk = f_(dd_fktp_any <= FU_DAYS), hs = f_(dd_hosp_op <= FU_DAYS),
         op_any = as.integer(fk | hs), fktp_only = as.integer(fk & !hs), hosp_only = as.integer(hs & !fk),
         both = as.integer(fk & hs), none = as.integer(!fk & !hs), fktp_any = as.integer(fk), hosp_any = as.integer(hs))
stopifnot(all(fu$fktp_only + fu$hosp_only + fu$both == fu$op_any), all(fu$op_any + fu$none == 1))
FU_M <- c("op_any", "fktp_only", "hosp_only", "both", "none", "fktp_any", "hosp_any")

## ---- 3. READMISSION WITHIN 30 DAYS AND ONE YEAR ------------------------------------------------------
ra <- as.data.frame(idx[alive == TRUE]) |>
  left_join(act |> transmute(pid, y0 = year - 1L, act_next = TRUE), by = c("pid", "y0")) |>
  mutate(re30 = as.integer(f_(dd_any <= READMIT_ANY)), re365 = as.integer(f_(dd_any <= READMIT_YEAR)),
         act_next = coalesce(act_next, FALSE), lapse = as.integer(!act_next & !(dy <= y0 + 1L)))
RA_M <- c("re30", "re365")

## ---- 4. EVERY MEASURE BY GROUP, POOLED AND YEAR BY YEAR, WITH 95% INTERVALS ---------------------------
FDIMS <- c(segment = "segment", age = "age_band", island = "island")
shares <- function(s, ms) {
  if (nrow(s) < O_MIN_N) return(NULL)
  bind_rows(lapply(ms, function(m) { v <- ci3(s[[m]], s$w)
    data.frame(measure = m, pct = v[1], lo = v[2], hi = v[3], n = nrow(s), weighted = sum(s$w)) }))
}
by_group <- function(d, ms) {
  one <- function(s, dim, g, y) { r <- shares(s, ms); if (!is.null(r)) cbind(dimension = dim, group = g, year = y, r) }
  out <- list(one(d, "all", "All patients", "all"))
  for (dim in names(FDIMS)) for (g in sort(unique(na.omit(d[[FDIMS[[dim]]]]))))
    out[[length(out) + 1]] <- one(d[f_(d[[FDIMS[[dim]]]] == g), ], dim, g, "all")
  for (y in sort(unique(d$y0))) {
    s <- d[d$y0 == y, ]
    out[[length(out) + 1]] <- one(s, "all", "All patients", as.character(y))
    for (g in sort(unique(na.omit(s$segment)))) out[[length(out) + 1]] <- one(s[f_(s$segment == g), ], "segment", g, as.character(y))
  }
  bind_rows(out)
}
fu_strata <- by_group(fu, FU_M)
ra_strata <- by_group(ra, RA_M)
ra_lapse <- shares(ra, "lapse")
# the 30-day readmission here is the one of Pillar K (O$strata), over the same patients
stopifnot(abs(ra_strata$pct[ra_strata$dimension == "all" & ra_strata$year == "all" & ra_strata$measure == "re30"] -
                O$strata$re30[O$strata$dimension == "all" & O$strata$year == "all"]) < 1e-9)

## ---- 5. THE FIRST OUTPATIENT VISIT DAY BY DAY (weighted Kaplan-Meier, censored as Figure K.5) -----------
base$dd_op_any <- pmin(base$dd_fktp_any, base$dd_hosp_op, na.rm = TRUE)
fu_curve <- bind_rows(lapply(c("op_any", "hosp_op", "fktp_any"), function(o) {
  dd <- base[[paste0("dd_", o)]]; ev <- !is.na(dd) & dd <= base$cens
  k <- km_ci(ifelse(ev, dd, base$cens + 0.5), as.integer(ev), base$w, c(7, 14, 30, 60, 90, 120, 150, 180))
  cbind(outcome = o, k, cum = 100 * (1 - k$S), cum_lo = 100 * (1 - k$hi), cum_hi = 100 * (1 - k$lo), n_discharges = nrow(base))
}))
fu_cohort <- data.frame(step = c("live discharges (R/04_outcomes.R section 9)", "alive and still members on day 30",
                                 "live discharges of the outcome cohort (readmission)"),
                        n = c(nrow(base), nrow(fu), nrow(ra)), weighted = c(sum(base$w), sum(fu$w), sum(ra$w)))

## ---- 6. EVERYTHING THE REPORT AND THE DECK READ ------------------------------------------------------
FU <- list(fu_strata = fu_strata, ra_strata = ra_strata, ra_lapse = ra_lapse, fu_curve = fu_curve, fu_cohort = fu_cohort)
OUTF <- file.path(BASE, "outputs", "followup")
dir.create(OUTF, recursive = TRUE, showWarnings = FALSE)
for (nm in names(FU)) write.csv(FU[[nm]], file.path(OUTF, paste0(nm, ".csv")), row.names = FALSE)
message(sprintf("12_followup: %d live discharges followed 30 days, %d for readmission", nrow(fu), nrow(ra)))
rm(mem, tp, tpu)
invisible(gc(FALSE))
