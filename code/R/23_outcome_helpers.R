# Step 23. Helpers of the outcome chapters (Pillars K to N): number formats, the readers of list O, list P and list FU, the interval bars and the
# colour sets. The code is that of the earlier editions; only pw_ann() changed, because a chart carries no title or source line of its own
# (the caption of the exhibit carries title, unit, limit and source). Reads the lists of R/21_load.R; writes nothing.
# Helpers for Pillars K to N: every value is read from list O (R/04_outcomes.R).
o1 <- function(x) formatC(x, format = "f", digits = 1)
o2 <- function(x) formatC(x, format = "f", digits = 2)
o0 <- function(x) formatC(round(x), format = "d", big.mark = ",")
# an estimate with its 95% confidence interval, as printed on every figure
ci_lab <- function(est, lo, hi, d = 1) {
  ifelse(is.na(lo), formatC(est, format = "f", digits = d),
    paste0(formatC(est, format = "f", digits = d), " (", formatC(lo, format = "f", digits = d), " to ", formatC(hi, format = "f", digits = d), ")")
  )
}
ci_lab2 <- function(...) sub(" (", "\n(", ci_lab(...), fixed = TRUE)
oS <- function(dim, grp, m, yr = "all") O$strata[O$strata$dimension == dim & O$strata$group == grp & O$strata$year == yr, m]
oSci <- function(dim, grp, m, yr = "all") ci_lab(oS(dim, grp, m, yr), oS(dim, grp, paste0(m, "_lo"), yr), oS(dim, grp, paste0(m, "_hi"), yr))
oKM <- function(t, col = "S") 100 * O$km[[col]][O$km$time == t]
oKMci <- function(t) ci_lab(oKM(t), oKM(t, "lo"), oKM(t, "hi"))
oB <- function(k, t, col = "cum") O$back[[col]][O$back$outcome == k & O$back$time == t]
oBci <- function(k, t) ci_lab(oB(k, t), oB(k, t, "cum_lo"), oB(k, t, "cum_hi"))
oI <- function(dim, grp, col = "per100k") O$incidence_pooled[[col]][O$incidence_pooled$dimension == dim & O$incidence_pooled$group == grp]
oIci <- function(dim, grp) ci_lab(oI(dim, grp), oI(dim, grp, "lo"), oI(dim, grp, "hi"))
oT <- function(m) O$trend_test[O$trend_test$outcome == m, ]
oR <- function(r, col = "pct") O$route[[col]][O$route$route == r]
oRci <- function(r) ci_lab(oR(r), oR(r, "lo"), oR(r, "hi"))
SEG_ORDER <- c("Formal-sector employee", "Informal self-paying", "Non-worker", "Subsidised, central", "Subsidised, regional")
SEGC <- c("Formal-sector employee" = "#1E3A5F", "Informal self-paying" = "#C9A95F", "Non-worker" = "#8C3B2E",
          "Subsidised, central" = "#64748B", "Subsidised, regional" = "#94A3B8")
AGE5 <- c("18 to 39", "40 to 54", "55 to 64", "65 to 74", "75 and over")
ISL7 <- c("Sumatra", "Java", "Bali and Nusa Tenggara", "Kalimantan", "Sulawesi", "Maluku", "Papua")
COND <- c(ht = "High blood pressure", ihd = "Coronary disease", ami = "Heart attack (AMI)", hf = "Heart failure", stroke = "Stroke")
O_CAP <- paste(
  "Source: BPJS Kesehatan Sample Data, regular sample (households ~1%) | first AMI admissions (I21/I22 in FKL15A or FKL16)",
  "discharged 2016-2023, aged 18+, followed to 2024 | weighted PSTV15 (national projection of JKN members)"
)
CI_NOTE <- "95% confidence intervals from the survey design, weighted."
# patchwork figures are not wrapped by arc_wrap_labels(), so their title and note are wrapped here
pw_ann <- function(title, caption) patchwork::plot_annotation()   # the caption of the exhibit carries title, unit, limit and source
# horizontal bars with the 95% interval drawn and printed beside each bar
ci_bars <- function(d, title, xlab, fill = NAVY, xmax = NULL, size = 3) {
  d$lab <- ci_lab(d$est, d$lo, d$hi)
  if (!"fill" %in% names(d)) d$fill <- fill
  top <- max(c(xmax, d$hi, d$est), na.rm = TRUE)
  ggplot(d, aes(est, cat)) +
    geom_col(aes(fill = fill), width = .6) +
    geom_errorbar(aes(xmin = lo, xmax = hi), width = .28, colour = "grey20", linewidth = 0.45, na.rm = TRUE) +
    geom_text(aes(x = pmax(hi, est, na.rm = TRUE), label = lab), hjust = -0.06, size = size, colour = NAVY) +
    scale_fill_identity() +
    scale_x_continuous(limits = c(0, top * 1.75), expand = expansion(mult = c(0, 0)),
                       breaks = function(l) { b <- pretty(c(0, top)); b[b <= top * 1.1] }) +
    labs(title = title, x = xlab, y = NULL) +
    th(10)
}
# (value, lo, hi) of outpatient follow-up (FU$fu_strata) or readmission (FU$ra_strata), R/12_followup.R
FS <- function(dim, group, m, year = "all", src = FU$fu_strata) {
  r <- src[src$dimension == dim & src$group == group & src$year == as.character(year) & src$measure == m, ]
  if (!nrow(r)) c(NA_real_, NA_real_, NA_real_) else c(r$pct, r$lo, r$hi)
}
RS <- function(dim, group, m, year = "all") FS(dim, group, m, year, FU$ra_strata)
c3 <- function(x) ci_lab(x[1], x[2], x[3])
BLK <- c(all = "All patients", year = "Year of discharge", segment = "Membership segment", age = "Age band", island = "Island group")
glab <- function(dim, g) {
  m <- c("Subsidised, central" = "Centrally subsidised", "Subsidised, regional" = "Regionally subsidised")
  unname(ifelse(dim == "segment" & g %in% names(m), m[g], g))
}
