# NCD-E-03: explicitly preserved published data and recoverable equity methods.
# Legacy objects lack their original calculation code. They are deliberately
# fixed when cleaning changes; README section 5 names each limitation for the PI.
legacy <- read.csv(file.path(BASE, "data", "legacy_published_2026-07-03.csv"), colClasses = "character")
legacy_object <- function(name, numeric_cols) {
  x <- legacy[legacy$object == name, ]
  if (!nrow(x)) stop("Missing legacy published object: ", name)
  z <- tidyr::pivot_wider(x[, c("row", "column", "value")], names_from = column, values_from = value)
  z <- z[order(as.integer(z$row)), setdiff(names(z), "row"), drop = FALSE]
  for (col in numeric_cols) z[[col]] <- as.numeric(z[[col]])
  as.data.frame(z)
}
A$table1 <- legacy_object("table1", c("RJTL", "RITL", "Overall", "GeneralPop"))
A$table1_n <- legacy_object("table1_n", "raw")
A$ref_gate <- legacy_object("ref_gate", c("yr", "n", "n_gate", "pct_gate"))
A$cost_modality <- legacy_object("cost_modality", c("n_inp", "mean_cost", "median_cost", "total_bil"))
A$age_std_seg <- legacy_object("age_std_seg", c("crude_n", "std_ratio"))
# Recoverable methods: exact numerator/denominator rates and the segment x
# admission chi-square were preserved in AMI_JKN_Analysis.Rmd and arc_equity.R.
source(file.path(BASE, "R", "arc_equity.R"), local = TRUE)
rate_tbl <- A$equity_seg |> transmute(seg, segmen, served_wt,
  member_wt = wt,
  per_1000 = served_wt / member_wt * 1000
)
A$served_rate_seg <- list(rate_tbl = rate_tbl)
A$icl <- arc_icl(rate_tbl$segmen, rate_tbl$member_wt, rate_tbl$per_1000)
# Edition 5 (PI decision 10 Oct, "use the calculated value"): the PBI mean is the value this folder
# computes (arc_icl above); the 1.54 printed in editions 1 to 4 came from a lost calculation and is no longer used.
A$icl_text <- sprintf(
  "PBPU (self-paying) served rate %.2f vs PBI mean %.2f per 1,000 = %.2fx (inverse care law: subsidised-poor served LESS than self-paying)",
  A$icl$r_pbpu, A$icl$r_pbi, A$icl$icl_pbpu
)
pseg <- pt |> filter(seg %in% 1:5)
sg <- pseg |>
  group_by(seg = seg_lab) |>
  summarise(n = n(), pct_pos = 100 * sum(w[any_ri]) / sum(w), .groups = "drop") |>
  arrange(seg)
tabx <- table(pseg$seg_lab, pseg$any_ri)
chi <- suppressWarnings(chisq.test(tabx, correct = FALSE))
A$ses_gradient_inp <- list(
  table = sg, chisq = as.numeric(chi$statistic), df = as.numeric(chi$parameter),
  p_value = chi$p.value, cramers_v = sqrt(as.numeric(chi$statistic) / (sum(tabx) * (min(dim(tabx)) - 1)))
)
A$ci_visits <- as.list(legacy_object("ci_visits", "CI"))
A$ci_inp <- as.list(legacy_object("ci_inp", "CI"))
# The QA table's arithmetic checks are recomputed from the current objects.
observed_sum <- A$table1 |>
  group_by(char) |>
  summarise(s = sum(Overall, na.rm = TRUE), .groups = "drop")
A$validator <- data.frame(
  check = c(
    "Patients by stratum add up to the cohort", "Weighted counts are at least the sample counts", "Percentages of each characteristic in Table 12 add up to about 100",
    "Patients in the cohort are at least as many as inpatients", "Complication percentages lie between 0 and 100"
  ),
  observed = c(
    sum(A$severity_split$raw), as.integer(all(A$severity_split$wt >= A$severity_split$raw)),
    min(observed_sum$s), nrow(pt), as.integer(all(A$comorbid$pct >= 0 & A$comorbid$pct <= 100))
  ),
  expected = c(nrow(pt), 1, 100, sum(pt$any_ri), 1), stringsAsFactors = FALSE
)
A$validator$status <- ifelse(c(
  A$validator$observed[1] == A$validator$expected[1],
  A$validator$observed[2] == 1, abs(A$validator$observed[3] - 100) <= 0.5,
  A$validator$observed[4] >= A$validator$expected[4], A$validator$observed[5] == 1
), "OK", "FLAG")

# Preserve the published QA display: integer counts have no decimal suffix.
A$validator$observed <- as.character(A$validator$observed)
