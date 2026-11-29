## ============================================================================
## NCD-E-03  SURVIVAL OVER A SHORT HORIZON THAT USES EVERY DISCHARGE YEAR (sensitivity; PI rule from NCD-E-06, 12 October 2026)
## The six-year curve rests on the earliest cohorts only. Survival to three years after the discharge year by groups of discharge
## years (each followed at most three years), and pooled, on the index cohort of R/04_outcomes.R (idx, km_ci). Run from analysis/.
## ============================================================================
suppressPackageStartupMessages({ library(data.table) })
source("R/01_clean.R"); source("R/02_tables.R"); source("R/04_outcomes.R")
d <- as.data.frame(idx)
d$grp <- cut(d$y0, c(2015, 2018, 2021, 2023), labels = c("Discharged 2016 to 2018", "Discharged 2019 to 2021", "Discharged 2022 to 2023"))
km3 <- function(x, label) { k <- km_ci(x$t_adj, as.integer(x$dead), x$w, 0:3); data.frame(group = label, n = nrow(x), weighted = sum(x$w), k) }
out <- rbind(km3(d, "All discharge years (pooled)"), do.call(rbind, lapply(levels(d$grp), function(g) km3(d[d$grp == g, ], g))))
write.csv(out, file.path("outputs/tables", "P11_survival_3y_by_period.csv"), row.names = FALSE)
print(out)
