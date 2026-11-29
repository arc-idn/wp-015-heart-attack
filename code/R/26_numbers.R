# Step 26. The register of every number quoted in the text. Each number is computed here once, from list A, list O, list P, list FU or the data files, and
# registered under a key (num()); the text prints N$key$text. A number that the text uses and the register lacks stops the render.
# Reads lists A, O, P and FU (R/21_load.R) and the helpers of R/23_outcome_helpers.R and R/25_text_helpers.R; the external figures are written in this
# file with the source of each. Writes nothing (outputs/_numbers.csv is written at the end of the render).

# ---- helpers -------------------------------------------------------------------------------------------------------------------
r2 <- function(x, d = 1) floor(abs(x) * 10^d + 0.5 + 1e-9) / 10^d * sign(x)           # round half away from zero
cnt0 <- function(key, x) num(key, x, fx(x, 0))                                         # a count: thousands separator, no decimals
pc  <- function(key, x, d = 1) num(key, x, pcx(r2(x, d), d))                           # a share in per cent
dec <- function(key, x, d = 1) num(key, x, fx(r2(x, d), d))                            # a number with fixed decimals
yv  <- function(d, yr, col, key = "yr") d[[col]][d[[key]] == yr]
mil <- function(key, x, d = 1) num(key, x, paste0(fx(x / 1e6, d), " million"))
tn  <- function(key, bil, d = 2) num(key, bil, fx(bil / 1000, d))                      # billions of rupiah to trillions
fold <- function(key, a, b, d = 1) num(key, a / b, fx(r2(a / b, d), d))
ci3 <- function(key, est, lo, hi, d = 1) num(key, est, paste0(fx(r2(est, d), d), "% (95% CI ", fx(r2(lo, d), d), " to ", fx(r2(hi, d), d), ")"))
rng <- function(key, lo, hi, d = 1) num(key, c(lo, hi), paste0(fx(r2(lo, d), d), "% to ", fx(r2(hi, d), d), "%"))

# ---- sources outside the data (figures printed in the cited study; each is the value of the abstract of that study) ------------------------
dec("roth_deaths", 18.6, 1)                                                      # Roth 2019: deaths from cardiovascular disease worldwide in 2019, millions
cnt0("keeley_trials", 23); cnt0("keeley_pts", 7739); pc("keeley_pci", 7, 0); pc("keeley_lysis", 9, 0)   # Keeley 2003: 23 trials, 7,739 patients; short-term death 7% (angioplasty) against 9% (thrombolysis)
dec("deluca_rr", 1.075, 3); cnt0("deluca_n", 1791)                               # De Luca 2004: relative risk of death within one year per 30 minutes of delay; 1,791 patients
pc("dh_readm", 19.9); pc("dh_same", 10.0)                                       # Dharmarajan 2013: 30-day readmission after AMI hospitalisation; readmitted for the same condition
pc("kiyota_ppv", 94.1)                                                           # Kiyota 2004: positive predictive value of a primary Medicare claims-based definition of AMI
pc("mafham_fall", 40, 0); pc("derosa_fall", 48.4)                                # Mafham 2020: fall of ACS admissions in England to end of March 2020; De Rosa 2020: fall of AMI admissions in Italy

# ---- cohort, units and checks ---------------------------------------------------------------------------------------------------
cnt0("n_claims", A$cohort$rows); cnt0("n_pts", A$cohort$raw_pt); cnt0("n_pts_wt", A$cohort$wt_pt); cnt0("n_inp", A$cfr_overall$n_inp)
cnt0("n_members_rows", A$mf_geo$tot)
cnt0("n_cand", nrow(readRDS("data/fkrtl_ami_candidates.rds")))
cnt0("n_k_cohort", O$index$n); cnt0("n_k_wt", O$index$weighted); cnt0("n_k_eps", O$cohort$people[1])
cnt0("n_pre15", A$pre_series$raw_claims[A$pre_series$yr == 2015]); cnt0("n_pre16", A$pre_series$raw_claims[A$pre_series$yr == 2016])
pc("pct_ever_inp", A$cohort$pct_ever_inpatient); pc("pct_i22", A$subtype_split$pct[grepl("I22", A$subtype_split$type)])
cnt0("n_fktp_ami", A$fktp_note$n); cnt0("n_fktp_ihd", A$fktp_ihd$n)
dec("dsn_2017_m", yv(A$prev_rate, 2017, "jkn") / 1e6, 1); dec("dsn_2024_m", yv(A$prev_rate, 2024, "jkn") / 1e6, 1)
fold("mem_fold", yv(A$prev_rate, 2024, "jkn"), yv(A$prev_rate, 2017, "jkn"), 2)

# ---- RQ1: patients served per year ---------------------------------------------------------------------------------------------------
for (y in 2017:2024) { cnt0(paste0("y", y), yv(A$year, y, "wt")); dec(paste0("rate", y), yv(A$prev_rate, y, "per100k"), 1); dec(paste0("inc", y), yv(A$incidence, y, "per100k"), 1) }
cnt0("raw17", yv(A$year, 2017, "raw")); cnt0("raw24", yv(A$year, 2024, "raw"))
fold("fold_24_17", yv(A$year, 2024, "wt"), yv(A$year, 2017, "wt"), 1)
fold("fold_24_21", yv(A$year, 2024, "wt"), yv(A$year, 2021, "wt"), 1)
pc("fall_2020", 100 * (1 - yv(A$year, 2020, "wt") / yv(A$year, 2019, "wt"))); pc("fall_2021", 100 * (1 - yv(A$year, 2021, "wt") / yv(A$year, 2019, "wt")))
pc("gain_24_19", 100 * (yv(A$year, 2024, "wt") / yv(A$year, 2019, "wt") - 1), 0)
cnt0("new24", yv(A$incidence, 2024, "wt_new")); pc("new24_share", 100 * yv(A$incidence, 2024, "wt_new") / yv(A$year, 2024, "wt"), 0)
cnt0("newmin", min(A$incidence$wt_new)); cnt0("newmax", max(A$incidence$wt_new))
dec("y24_k", yv(A$year, 2024, "wt") / 1000, 1); dec("y17_k", yv(A$year, 2017, "wt") / 1000, 1)
dec("pts_cum_m", A$cohort$wt_pt / 1e6, 2)

# ---- RQ2: the patients -------------------------------------------------------------------------------------------------------------
ad <- A$age_dist; sx <- A$sex_split
pc("age_u40", ad$pct[ad$ageband == "<40"]); pc("age_40_54", ad$pct[ad$ageband == "40-54"]); pc("age_55_64", ad$pct[ad$ageband == "55-64"])
pc("age_65_74", ad$pct[ad$ageband == "65-74"]); pc("age_75", ad$pct[ad$ageband == "75+"])
pc("age_40_74", sum(ad$pct[ad$ageband %in% c("40-54", "55-64", "65-74")]))
pc("male_pct", sx$pct[sx$sex_lab == "Laki-laki"]); pc("female_pct", sx$pct[sx$sex_lab == "Perempuan"])
dec("mf_ratio", sx$pct[sx$sex_lab == "Laki-laki"] / sx$pct[sx$sex_lab == "Perempuan"], 1)
dec("repr_male", A$repr_sex$repr[A$repr_sex$sex_lab == "Laki-laki"], 2); dec("repr_female", A$repr_sex$repr[A$repr_sex$sex_lab == "Perempuan"], 2)
pc("gp_male", A$repr_sex$genpop_pct[A$repr_sex$sex_lab == "Laki-laki"])
gi <- A$geo_island
pc("isl_java", gi$pct[gi$island == "Jawa"]); pc("isl_sumatra", gi$pct[gi$island == "Sumatera"]); pc("isl_mp", gi$pct[gi$island == "Maluku-Papua"])
pc("pop_java", A$table1$GeneralPop[A$table1$level == "Jawa"]); pc("pop_mp", A$table1$GeneralPop[A$table1$level == "Maluku-Papua"])
pc("pat_java", A$table1$Overall[A$table1$level == "Jawa"]); pc("pat_mp", A$table1$Overall[A$table1$level == "Maluku-Papua"])
t1 <- function(lv, col) A$table1[[col]][A$table1$level == lv]
pc("pat_u40", t1("<40", "Overall")); pc("pop_u40", t1("<40", "GeneralPop")); pc("pat_55_64", t1("55-64", "Overall")); pc("pop_55_64", t1("55-64", "GeneralPop"))
pc("pat_nonworker", t1("Non-worker (BP)", "Overall")); pc("pop_nonworker", t1("Non-worker (BP)", "GeneralPop"))
pc("pat_pbpu", t1("Informal self-paying (PBPU)", "Overall")); pc("pop_pbpu", t1("Informal self-paying (PBPU)", "GeneralPop"))
pc("pat_pbi", t1("PBI central-subsidised", "Overall") + t1("PBI regional-subsidised", "Overall")); pc("pop_pbi", t1("PBI central-subsidised", "GeneralPop") + t1("PBI regional-subsidised", "GeneralPop"))
pc("pat_class1", t1("Class I", "Overall")); pc("pop_class1", t1("Class I", "GeneralPop")); pc("pat_class3", t1("Class III", "Overall")); pc("pop_class3", t1("Class III", "GeneralPop"))
gp <- A$geo_prov
cnt0("prov_n", sum(gp$prov_name != "Tidak diketahui")); pc("prov_top3", sum(gp$pct[1:3]))
num("prov_top3_names", NA, paste(gp$prov_name[1:3], collapse = ", "))
pc("prov_top4", sum(gp$pct[1:4]))
mean_age <- mean(A$pt$age, na.rm = TRUE); dec("mean_age", mean_age, 1)
ap <- A$pyramid; wpy <- function(b, s) ap$wt[ap$ageband == b & ap$sex_lab == s]
pc("fem_75_share", 100 * wpy("75+", "Perempuan") / (wpy("75+", "Perempuan") + wpy("75+", "Laki-laki")), 0)
pc("fem_u40_share", 100 * wpy("<40", "Perempuan") / (wpy("<40", "Perempuan") + wpy("<40", "Laki-laki")), 0)
pc("fem_5564_share", 100 * wpy("55-64", "Perempuan") / (wpy("55-64", "Perempuan") + wpy("55-64", "Laki-laki")), 0)
pc("age75_2017", 100 * A$year_age$wt[A$year_age$yr == 2017 & A$year_age$ageband == "75+"] / sum(A$year_age$wt[A$year_age$yr == 2017]))
pc("age75_2024", 100 * A$year_age$wt[A$year_age$yr == 2024 & A$year_age$ageband == "75+"] / sum(A$year_age$wt[A$year_age$yr == 2024]))
pc("age_u40_2017", 100 * A$year_age$wt[A$year_age$yr == 2017 & A$year_age$ageband == "<40"] / sum(A$year_age$wt[A$year_age$yr == 2017]))
pc("age_u40_2024", 100 * A$year_age$wt[A$year_age$yr == 2024 & A$year_age$ageband == "<40"] / sum(A$year_age$wt[A$year_age$yr == 2024]))

# ---- RQ3: the way into hospital --------------------------------------------------------------------------------------------------------
pc("cov_inp", A$coverage$pct[A$coverage$grpc == "Pernah rawat inap"]); pc("cov_out", A$coverage$pct[A$coverage$grpc != "Pernah rawat inap"])
cnt0("fktp_2017", yv(A$fktp_year, 2017, "n")); cnt0("fktp_2024", yv(A$fktp_year, 2024, "n"))
dec("fktp_ratio", A$fktp_ihd$n / A$fktp_note$n, 0)
rt <- A$referrer_type
pc("ref_hosp", rt$pct[rt$perujuk == "Rumah Sakit"]); pc("ref_puskesmas", rt$pct[rt$perujuk == "Puskesmas"]); pc("ref_clinic", rt$pct[rt$perujuk == "Klinik Pratama"])
cnt0("ref_n", sum(rt$raw))
pc("link_2018", yv(A$referral_rate_year, 2018, "pct_via_fktp")); pc("link_2020", yv(A$referral_rate_year, 2020, "pct_via_fktp")); pc("link_2024", yv(A$referral_rate_year, 2024, "pct_via_fktp"))
pc("link_2017", yv(A$referral_rate_year, 2017, "pct_via_fktp"))
rg <- A$ref_gate
pc("gate_out_2019", rg$pct_gate[rg$yr == 2019 & rg$lvl == "out"]); pc("gate_out_2023", rg$pct_gate[rg$yr == 2023 & rg$lvl == "out"]); pc("gate_out_2018", rg$pct_gate[rg$yr == 2018 & rg$lvl == "out"])
pc("gate_inp_max", max(rg$pct_gate[rg$lvl == "inp"]))
if (N$gate_inp_max$value >= 1) stop("the text says the inpatient link share never reached 1%; edit the sentence", call. = FALSE)
pc("cross_share", 100 * (A$referral_geo$cross_kab + A$referral_geo$cross_prov) / A$referral_geo$tot)
pc("cross_prov_share", 100 * A$referral_geo$cross_prov / A$referral_geo$tot); cnt0("cross_prov_n", A$referral_geo$cross_prov); cnt0("ref_geo_n", A$referral_geo$tot)
pc("mf_same_kab", A$mf_geo$same_kab); pc("mf_same_prov", A$mf_geo$same_prov)
rr <- O$route; rrp <- function(i) rr$pct[i]
pc("route_ref", rrp(1)); pc("route_clinic", rrp(2)); pc("route_pc", rrp(3)); pc("route_none", rrp(4))
pc("route_none_lo", rr$lo[4]); pc("route_none_hi", rr$hi[4]); cnt0("route_n", rr$n_group[1])
cnt0("route_ref_n", rr$n[1]); cnt0("route_key_n", O$route_key$referred_with_key)
pc("route_via_fktp", O$route_key$via_fktp_pct, 1)
pc("route_none_mort", O$route_outcome$mort30[4]); pc("route_ref_mort", O$route_outcome$mort30[1])
ps <- P$path_summary; pd <- P$path_dist[P$path_dist$dimension == "all", ]; pdv <- function(cd) pd$pct[pd$code == cd]
pc("path_A", pdv("A")); pc("path_B", pdv("B")); pc("path_C", pdv("C")); pc("path_D", pdv("D")); pc("path_E", pdv("E")); pc("path_managed", ps$managed_pct); pc("path_routine", ps$routine_pct)
cnt0("path_n", ps$n); cnt0("path_left", ps$n_new_member)
mkv <- function(f, t, col = "pct") O$markov[[col]][O$markov$from == f & O$markov$to == t]
pc("mk_ip_op", mkv("Hospital admission", "Hospital outpatient")); pc("mk_ip_pc", mkv("Hospital admission", "Primary care")); pc("mk_ip_none", mkv("Hospital admission", "No contact within 90 days"))
pc("mk_ip_died", mkv("Hospital admission", "Died in hospital")); pc("mk_ip_ip", mkv("Hospital admission", "Hospital admission"))
pc("mk_op_op", mkv("Hospital outpatient", "Hospital outpatient")); pc("mk_pc_op", mkv("Primary care", "Hospital outpatient")); pc("mk_pc_pc", mkv("Primary care", "Primary care"))
pc("mk_op_pc", mkv("Hospital outpatient", "Primary care"))

# ---- RQ4: hospital care -------------------------------------------------------------------------------------------------------------
cl <- A$care_level; pc("rj_visit_share", 100 * cl$wt[cl$lvl == "RJ"] / sum(cl$wt)); cnt0("n_rj", cl$raw[cl$lvl == "RJ"]); cnt0("n_ri", cl$raw[cl$lvl == "RI"])
cy <- A$care_year; dec("rj_fold", cy$wt[cy$yr == 2024 & cy$lvl == "RJ"] / cy$wt[cy$yr == 2017 & cy$lvl == "RJ"], 1); dec("ri_fold", cy$wt[cy$yr == 2024 & cy$lvl == "RI"] / cy$wt[cy$yr == 2017 & cy$lvl == "RI"], 1)
sv <- A$sev_fkl23; svp <- function(k) 100 * sv$raw[grepl(k, sv$severity)] / sum(sv$raw)
pc("sev_mild", svp("Ringan")); pc("sev_mod", svp("Sedang")); pc("sev_sev", svp("Berat"))
dec("los_med", A$los_overall$median_los, 0); dec("los_mean", A$los_overall$mean_los, 1); dec("los_17", yv(A$los_year, 2017, "mean_los"), 1); dec("los_24", yv(A$los_year, 2024, "mean_los"), 1)
kr <- A$kelas_rs; krp <- function(k) 100 * kr$raw[kr$kelas_rs == k] / sum(kr$raw)
pc("cls_A", krp("RS Kelas A")); pc("cls_B", krp("RS Kelas B")); pc("cls_C", krp("RS Kelas C")); pc("cls_D", krp("RS Kelas D"))
ow <- A$ownership; pc("own_pub", 100 * ow$raw[ow$owner == "Publik"] / sum(ow$raw)); pc("own_priv", 100 * ow$raw[ow$owner == "Swasta"] / sum(ow$raw))
cm <- A$comorbid; cmv <- function(k) cm$pct[grepl(k, cm$komorbid)]
pc("co_ht", cmv("Hipertensi")); pc("co_hf", cmv("Gagal Jantung")); pc("co_dm", cmv("Diabetes")); pc("co_dys", cmv("Dislipidemia")); pc("co_resp", cmv("Pernapasan")); pc("co_ckd", cmv("Ginjal")); pc("co_stroke", cmv("Stroke"))
cc <- A$comorbid_count; pc("co_3plus", cc$pct[cc$n_komorbid == "3+"]); pc("co_none", cc$pct[cc$n_komorbid == "0"]); pc("co_2plus", sum(cc$pct[cc$n_komorbid %in% c("2", "3+")]))
rv <- A$revasc_overall
pc("rv_all", rv$revasc_pct); cnt0("rv_pci", rv$pci); cnt0("rv_cabg", rv$cabg); cnt0("rv_cath", rv$cath); cnt0("rv_icu", rv$icu); pc("rv_icu_pct", rv$icu_pct)
pc("rv_17", yv(A$revasc_year, 2017, "revasc_pct")); pc("rv_21", yv(A$revasc_year, 2021, "revasc_pct")); pc("rv_24", yv(A$revasc_year, 2024, "revasc_pct"))
ra <- A$revasc_age; rav <- function(b) ra$revasc_pct[ra$ageband == b]
pc("rv_4054", rav("40-54")); pc("rv_75", rav("75+")); pc("rv_u40", rav("<40")); pc("rv_6574", rav("65-74"))
ri <- A$revasc_island; riv <- function(k) ri$revasc_pct[ri$island == k]
pc("rv_java", riv("Jawa")); pc("rv_kal", riv("Kalimantan")); pc("rv_mp", riv("Maluku-Papua")); pc("rv_sul", riv("Sulawesi")); pc("rv_bn", riv("Bali-Nusra")); pc("rv_sum", riv("Sumatera"))
rs <- A$revasc_seg; pc("rv_pbi", rs$revasc_pct[grepl("^PBI", rs$pbi)]); pc("rv_nonpbi", rs$revasc_pct[rs$pbi == "Non-PBI"])
cr <- A$cfr_revasc; pc("cfr_with_rv", cr$cfr_pct[grepl("Dengan", cr$grp)], 1); pc("cfr_without_rv", cr$cfr_pct[grepl("Tanpa", cr$grp)], 1)

# ---- RQ5: after the admission ---------------------------------------------------------------------------------------------------------
pc("cfr_all", A$cfr_overall$cfr_pct, 1); cnt0("cfr_deaths", A$cfr_overall$deaths); pc("m30_all", A$mort30$m30_pct, 1)
cfa <- A$cfr_age; cfav <- function(b) cfa$cfr_pct[cfa$ageband == b]
pc("cfr_4054", cfav("40-54")); pc("cfr_75", cfav("75+")); pc("cfr_u40", cfav("<40")); pc("cfr_6574", cfav("65-74")); pc("cfr_5564", cfav("55-64"))
cs <- A$cfr_sev; csv_ <- function(k) cs$cfr_pct[grepl(k, cs$severity)]
pc("cfr_sev_mild", csv_("Ringan")); pc("cfr_sev_mod", csv_("Sedang")); pc("cfr_sev_sev", csv_("Berat"))
pc("cfr_prim", A$cfr_pathway$cfr_pct[grepl("utama", A$cfr_pathway$jalur)], 1); pc("cfr_sdx", A$cfr_pathway$cfr_pct[grepl("sekunder", A$cfr_pathway$jalur)], 1)
cnt0("n_prim", A$cfr_pathway$n_inp[grepl("utama", A$cfr_pathway$jalur)]); cnt0("n_sdx", A$cfr_pathway$n_inp[grepl("sekunder", A$cfr_pathway$jalur)])
pc("cfr_min_yr", min(A$cfr_year$cfr_pct)); pc("cfr_max_yr", max(A$cfr_year$cfr_pct)); num("cfr_max_yr_n", max(A$cfr_year$yr[which.max(A$cfr_year$cfr_pct)]), as.character(A$cfr_year$yr[which.max(A$cfr_year$cfr_pct)]))
pc("cfr_2024", yv(A$cfr_year, 2024, "cfr_pct")); pc("cfr_2017", yv(A$cfr_year, 2017, "cfr_pct"))
pc("readm_ep30", A$readmit$readmit30_pct); pc("readm_ep90", A$readmit$readmit90_pct)
pc("pstv18_share", A$mort_overall$crude_pct); cnt0("pstv18_n", A$mort_overall$deaths_pstv18)
ix <- O$index
ci3("k_died_index", ix$pct_died_index, ix$pct_died_index_lo, ix$pct_died_index_hi)
pc("k_died_index_p", ix$pct_died_index); pc("k_alive_end0", 100 * O$km$S[O$km$time == 0])
kmv <- function(t) 100 * O$km$S[O$km$time == t]; ci3("km1", kmv(1), 100 * O$km$lo[O$km$time == 1], 100 * O$km$hi[O$km$time == 1]); ci3("km6", kmv(6), 100 * O$km$lo[O$km$time == 6], 100 * O$km$hi[O$km$time == 6])
pc("km1_p", kmv(1)); pc("km3_p", kmv(3)); pc("km6_p", kmv(6)); ci3("km3", kmv(3), 100 * O$km$lo[O$km$time == 3], 100 * O$km$hi[O$km$time == 3])
sa <- O$strata[O$strata$year == "all", ]; sg <- function(d, g, col) sa[[col]][sa$dimension == d & sa$group == g]
ci3("k_m30_all", sg("all", "All patients", "mort30"), sg("all", "All patients", "mort30_lo"), sg("all", "All patients", "mort30_hi"))
pc("k_m30_all_p", sg("all", "All patients", "mort30"))
ci3("k_re30", sg("all", "All patients", "re30"), sg("all", "All patients", "re30_lo"), sg("all", "All patients", "re30_hi"))
pc("k_re30_p", sg("all", "All patients", "re30"))
ci3("k_m30_u40", sg("age", "18 to 39", "mort30"), sg("age", "18 to 39", "mort30_lo"), sg("age", "18 to 39", "mort30_hi"))
ci3("k_m30_75", sg("age", "75 and over", "mort30"), sg("age", "75 and over", "mort30_lo"), sg("age", "75 and over", "mort30_hi"))
pc("k_m30_f", sg("sex", "Female", "mort30")); pc("k_m30_m", sg("sex", "Male", "mort30"))
pc("k_surv1_f", sg("sex", "Female", "surv1")); pc("k_surv1_m", sg("sex", "Male", "surv1"))
pc("k_surv1_75", sg("age", "75 and over", "surv1")); pc("k_surv1_u40", sg("age", "18 to 39", "surv1"))
tr <- O$trend; trv <- function(y, col) tr[[col]][tr$year == y]
pc("k_m30_2016", trv(2016, "mort30")); pc("k_m30_2021", trv(2021, "mort30")); pc("k_m30_2023", trv(2023, "mort30"))
pc("k_surv1_2016", trv(2016, "surv1")); pc("k_surv1_2020", trv(2020, "surv1")); pc("k_surv1_2023", trv(2023, "surv1"))
pc("k_re30_2020", trv(2020, "re30")); pc("k_re30_2022", trv(2022, "re30"))
tt <- O$trend_test; dec("k_or_m30", tt$or_per_year[1], 2); dec("k_or_m30_lo", tt$lo[1], 2); dec("k_or_m30_hi", tt$hi[1], 2); dec("k_p_m30", tt$p[1], 2)
dec("k_or_re30", tt$or_per_year[2], 2); dec("k_or_re30_lo", tt$lo[2], 2); dec("k_or_re30_hi", tt$hi[2], 2); dec("k_p_re30", tt$p[2], 2)
dr <- O$death_record; pc("dr_2016", dr$pct[dr$year == 2016], 0); pc("dr_2019", dr$pct[dr$year == 2019], 0); pc("dr_2020", dr$pct[dr$year == 2020], 0)
pc("dr_max_early", max(dr$pct[dr$year <= 2019]), 0); pc("dr_min_early", min(dr$pct[dr$year <= 2019]), 0)
fu <- FU$fu_strata; fuv <- function(m) fu$pct[fu$dimension == "all" & fu$year == "all" & fu$measure == m]
ci3("fu_any", fuv("op_any"), fu$lo[fu$dimension == "all" & fu$year == "all" & fu$measure == "op_any"], fu$hi[fu$dimension == "all" & fu$year == "all" & fu$measure == "op_any"])
pc("fu_any_p", fuv("op_any")); pc("fu_hosp_only", fuv("hosp_only")); pc("fu_both", fuv("both")); pc("fu_fktp_only", fuv("fktp_only")); pc("fu_none", fuv("none")); pc("fu_fktp_any", fuv("fktp_any")); pc("fu_hosp_any", fuv("hosp_any"))
cnt0("fu_n", FU$fu_cohort$n[2]); cnt0("ra_n", FU$fu_cohort$n[3])
ra_ <- FU$ra_strata; rav_ <- function(m) ra_$pct[ra_$dimension == "all" & ra_$year == "all" & ra_$measure == m]
pc("ra_365", rav_("re365")); ci3("ra_365_ci", rav_("re365"), ra_$lo[ra_$dimension == "all" & ra_$year == "all" & ra_$measure == "re365"], ra_$hi[ra_$dimension == "all" & ra_$year == "all" & ra_$measure == "re365"])
pc("ra_lapse", FU$ra_lapse$pct)
bk <- O$back; bkv <- function(k, t) bk$cum[bk$outcome == k & bk$time == t]
pc("back_hosp30", bkv("hosp_op", 30)); pc("back_fktp30", bkv("fktp_any", 30)); pc("back_cm30", bkv("fktp_cm", 30))
aa <- O$adm_year[O$adm_year$type == "All admissions", ]
pc("adm_m30_2024", aa$died30[aa$year == 2024]); pc("adm_m30_2017", aa$died30[aa$year == 2017])
pc("rep_share_all", mean(O$adm_repeat_share$repeat_pct), 0)
pc("rep_share_2022", O$adm_repeat_share$repeat_pct[O$adm_repeat_share$year == 2022], 0)

# ---- RQ6: spending -----------------------------------------------------------------------------------------------------------------------
cost <- A$cost_year
tn("cost17", yv(cost, 2017, "total_bil_idr")); tn("cost24", yv(cost, 2024, "total_bil_idr")); tn("cost_total", A$cost_total_bil)
cnt0("cost24_bil", yv(cost, 2024, "total_bil_idr")); cnt0("cost17_bil", yv(cost, 2017, "total_bil_idr")); cnt0("cost_total_bil", A$cost_total_bil); dec("cost24_in_bil", yv(cost, 2024, "insample_bil_idr"), 1)
fold("cost_fold", yv(cost, 2024, "total_bil_idr"), yv(cost, 2017, "total_bil_idr"), 1); fold("cost_fold_18", yv(cost, 2024, "total_bil_idr"), yv(cost, 2018, "total_bil_idr"), 1)
cnt0("cost18_bil", yv(cost, 2018, "total_bil_idr"))
cs_ <- A$cost_setting; pc("cost_inp_share", 100 * cs_$total_bil[cs_$setting == "Rawat Inap"] / sum(cs_$total_bil)); pc("cost_out_share", 100 * cs_$total_bil[cs_$setting != "Rawat Inap"] / sum(cs_$total_bil))
dec("cost_inp_mean_m", cs_$mean_cost[cs_$setting == "Rawat Inap"] / 1e6, 1); dec("cost_out_mean_k", cs_$mean_cost[cs_$setting != "Rawat Inap"] / 1e3, 0)
crv <- A$cost_revasc; dec("cost_rv_mean_m", crv$mean_cost[grepl("Dengan", crv$grp)] / 1e6, 1); dec("cost_norv_mean_m", crv$mean_cost[grepl("Tanpa", crv$grp)] / 1e6, 1)
cnt0("n_rv_eps", crv$n_claims[grepl("Dengan", crv$grp)]); pc("rv_cost_share", 100 * crv$total_bil[grepl("Dengan", crv$grp)] / sum(crv$total_bil)); pc("rv_eps_share", 100 * crv$n_claims[grepl("Dengan", crv$grp)] / sum(crv$n_claims))
cmo <- A$cost_modality; dec("mod_pci_m", cmo$mean_cost[grepl("^PCI", cmo$modality)] / 1e6, 1); dec("mod_cath_m", cmo$mean_cost[grepl("only", cmo$modality)] / 1e6, 1); dec("mod_none_m", cmo$mean_cost[grepl("No ", cmo$modality)] / 1e6, 1)
dec("mod_cabg_m", cmo$mean_cost[grepl("^CABG", cmo$modality)] / 1e6, 0); cnt0("mod_cabg_n", cmo$n_inp[grepl("^CABG", cmo$modality)])
cag <- A$cost_age; dec("cost_age_75_m", cag$mean_cost[cag$ageband == "75+"] / 1e6, 2); dec("cost_age_u40_m", cag$mean_cost[cag$ageband == "<40"] / 1e6, 2); dec("cost_age_4054_m", cag$mean_cost[cag$ageband == "40-54"] / 1e6, 2)
ci_ <- A$cost_island; pc("cost_java", 100 * ci_$total_bil[ci_$island == "Jawa"] / sum(ci_$total_bil)); pc("cost_mp", 100 * ci_$total_bil[ci_$island == "Maluku-Papua"] / sum(ci_$total_bil))
pa <- A$pareto; pc("par1", pa$spend_share[pa$top_pct == 1]); pc("par5", pa$spend_share[pa$top_pct == 5]); pc("par10", pa$spend_share[pa$top_pct == 10]); pc("par20", pa$spend_share[pa$top_pct == 20])
dec("vhc_p99_m", A$vhc$p99 / 1e6, 1); dec("vhc_p95_m", A$vhc$p95 / 1e6, 1); dec("vhc_max_m", A$vhc$maxc / 1e6, 0)
cb <- A$cbg_top; pc("cbg_chronic_share", 100 * cb$n[1] / sum(cb$n))
cnt0("cbg1_n", cb$n[1]); dec("cbg1_mean_k", cb$mean_cost[1] / 1e3, 0); cnt0("cbg2_n", cb$n[2]); dec("cbg2_mean_m", cb$mean_cost[2] / 1e6, 1)
dec("cost_mean_claim24_m", yv(cost, 2024, "mean_cost") / 1e6, 2); dec("cost_mean_claim17_m", yv(cost, 2017, "mean_cost") / 1e6, 2)
dec("cost_med_claim", median(cost$median_cost) / 1e3, 0)

# ---- RQ7: equity ---------------------------------------------------------------------------------------------------------------------------
es <- A$equity_seg; esv <- function(g) es$per100k[es$segmen == g]
dec("seg_nonworker", esv("Bukan Pekerja"), 0); dec("seg_pbpu", esv("PBPU (Mandiri)"), 0); dec("seg_ppu", esv("PPU"), 0); dec("seg_apbn", esv("PBI APBN"), 0); dec("seg_apbd", esv("PBI APBD"), 0)
fold("seg_fold", esv("Bukan Pekerja"), esv("PBI APBD"), 1)
si <- A$served_island; siv <- function(k) si$per100k[si$island == k]
dec("is_java", siv("Jawa"), 0); dec("is_mp", siv("Maluku-Papua"), 0); dec("is_kal", siv("Kalimantan"), 0); dec("is_sul", siv("Sulawesi"), 0); dec("is_sum", siv("Sumatera"), 0); dec("is_bn", siv("Bali-Nusra"), 0)
fold("is_fold", siv("Jawa"), siv("Maluku-Papua"), 1)
sp <- A$served_prov[A$served_prov$prov_name != "Tidak diketahui", ]; sp <- sp[order(-sp$per100k), ]
num("sp_top1", NA, sp$prov_name[1]); dec("sp_top1_v", sp$per100k[1], 0); num("sp_top2", NA, sp$prov_name[2]); dec("sp_top2_v", sp$per100k[2], 0); num("sp_top3", NA, sp$prov_name[3])
sa_ <- A$served_age; sav <- function(b) sa_$per100k[sa_$ageband == b]
dec("sage_u40", sav("<40"), 0); dec("sage_4054", sav("40-54"), 0); dec("sage_5564", sav("55-64"), 0); dec("sage_6574", sav("65-74"), 0); dec("sage_75", sav("75+"), 0)
dec("icl_pbpu", A$icl$r_pbpu, 2); dec("icl_pbi", A$icl$r_pbi, 2); dec("icl_ratio", A$icl$icl_pbpu, 2); dec("icl_nonpbi", A$icl$r_nonpbi, 2)
sgr <- A$ses_gradient_inp; dec("ses_chi", sgr$chisq, 1); cnt0("ses_df", sgr$df); dec("ses_p", sgr$p_value, 3); dec("ses_v", sgr$cramers_v, 3)
pc("ses_apbd", sgr$table$pct_pos[sgr$table$seg == "PBI APBD"]); pc("ses_nonworker", sgr$table$pct_pos[sgr$table$seg == "Bukan Pekerja"]); pc("ses_max", max(sgr$table$pct_pos)); pc("ses_min", min(sgr$table$pct_pos))
dec("ci_visits", A$ci_visits$CI, 3); dec("ci_inp", A$ci_inp$CI, 3)
ip <- O$incidence_pooled; ipv <- function(d, g) ip$per100k[ip$dimension == d & ip$group == g]
dec("adm_all", ipv("all", "All adult members"), 1)
dec("adm_non", ipv("segment", "Non-worker"), 1); dec("adm_inf", ipv("segment", "Informal self-paying"), 1); dec("adm_for", ipv("segment", "Formal-sector employee"), 1)
dec("adm_cen", ipv("segment", "Subsidised, central"), 1); dec("adm_reg", ipv("segment", "Subsidised, regional"), 1)
dec("adm_male", ipv("sex", "Male"), 1); dec("adm_female", ipv("sex", "Female"), 1)
dec("adm_6574", ipv("age", "65 to 74"), 1); dec("adm_u40", ipv("age", "18 to 39"), 1); dec("adm_75", ipv("age", "75 and over"), 1)
dec("adm_java", ipv("island", "Java"), 1); dec("adm_papua", ipv("island", "Papua"), 1); dec("adm_maluku", ipv("island", "Maluku"), 1); dec("adm_sum", ipv("island", "Sumatra"), 1)
ia <- O$incidence_agestd; iav <- function(g, col) ia[[col]][ia$segment == g]
dec("std_inf", iav("Informal self-paying", "age_std"), 1); dec("std_for", iav("Formal-sector employee", "age_std"), 1); dec("std_non", iav("Non-worker", "age_std"), 1)
dec("std_cen", iav("Subsidised, central", "age_std"), 1); dec("std_reg", iav("Subsidised, regional", "age_std"), 1)
pc("non_65plus", iav("Non-worker", "share_65plus") , 0)
ma <- O$mort30_agestd; mav <- function(g, col) ma[[col]][ma$segment == g]
pc("m30_cen", mav("Subsidised, central", "mort30_crude")); pc("m30_for", mav("Formal-sector employee", "mort30_crude")); pc("m30_non", mav("Non-worker", "mort30_crude")); pc("m30_inf", mav("Informal self-paying", "mort30_crude")); pc("m30_reg", mav("Subsidised, regional", "mort30_crude"))
pc("m30s_cen", mav("Subsidised, central", "mort30_age_std")); pc("m30s_for", mav("Formal-sector employee", "mort30_age_std")); pc("m30s_non", mav("Non-worker", "mort30_age_std")); pc("m30s_inf", mav("Informal self-paying", "mort30_age_std")); pc("m30s_reg", mav("Subsidised, regional", "mort30_age_std"))
sa_s <- O$strata[O$strata$year == "all" & O$strata$dimension == "segment", ]
pc("surv1_for", sa_s$surv1[sa_s$group == "Formal-sector employee"]); pc("surv1_non", sa_s$surv1[sa_s$group == "Non-worker"]); pc("surv1_cen", sa_s$surv1[sa_s$group == "Subsidised, central"]); pc("surv1_reg", sa_s$surv1[sa_s$group == "Subsidised, regional"]); pc("surv1_inf", sa_s$surv1[sa_s$group == "Informal self-paying"])
pc("re30_reg", sa_s$re30[sa_s$group == "Subsidised, regional"]); pc("re30_cen", sa_s$re30[sa_s$group == "Subsidised, central"])
drg <- O$death_record_group; pc("dr_cen", drg$pct[drg$dimension == "segment" & drg$group == "Subsidised, central"], 0); pc("dr_seg_min", min(drg$pct[drg$dimension == "segment" & drg$group != "Subsidised, central"]), 0)
gg <- O$gap[O$gap$dimension == "segment" & O$gap$metric == "per100k", ]
dec("gap_2017", gg$ratio[gg$year == 2017], 1); dec("gap_2023", gg$ratio[gg$year == 2023], 1); dec("gap_2018", gg$ratio[gg$year == 2018], 1)
num("gap_2017_hi", NA, tolower(gg$high_group[gg$year == 2017])); num("gap_2017_lo", NA, tolower(gg$low_group[gg$year == 2017])); num("gap_2023_lo", NA, tolower(gg$low_group[gg$year == 2023]))
sp2 <- O$segment_periods; spv <- function(p, g) sp2$mort30[sp2$period == p & sp2$segment == g]
pc("sp_cen_early", spv("2017 to 2019", "Subsidised, central")); pc("sp_cen_late", spv("2022 to 2023", "Subsidised, central")); pc("sp_inf_early", spv("2017 to 2019", "Informal self-paying")); pc("sp_inf_late", spv("2022 to 2023", "Informal self-paying"))

# ---- RQ8: the community --------------------------------------------------------------------------------------------------------------------
dec("rk_nat", A$rkd$natl_per_mille, 2); pc("rk_pct", A$rkd$natl_pct, 2); cnt0("rk_n", A$rkd$n)
dec("served_cum", A$gap$jkn_ami_served_per_mille_cum, 2); dec("served_2024", A$gap$jkn_ami_served_per_mille_2024, 3)
fold("rk_ratio", A$gap$rkd_heart_per_mille, A$gap$jkn_ami_served_per_mille_cum, 1); fold("rk_ratio_24", A$gap$rkd_heart_per_mille, A$gap$jkn_ami_served_per_mille_2024, 0)
gpv <- A$gap_prov; dec("gap_med", median(gpv$ratio), 1); dec("gap_min", min(gpv$ratio), 1); dec("gap_max", max(gpv$ratio), 1)
num("gap_max_prov", NA, gpv$prov_name[which.max(gpv$ratio)]); num("gap_min_prov", NA, gpv$prov_name[which.min(gpv$ratio)])
cnt0("gap_n_prov", nrow(gpv))
dec("gap_ratio_java", median(gpv$ratio[gpv$island == "Jawa"]), 1); dec("gap_ratio_east", median(gpv$ratio[gpv$island %in% c("Maluku-Papua", "Sulawesi", "Bali-Nusra")]), 1)

# ---- published inputs (flows and survival of the national cardiovascular analysis, read as published) ------------------------------------------
pfc <- O$pub_flow_condition; pfv <- function(g, col) pfc[[col]][pfc$group == g]
pc("pf_ihd_pc", pfv("ihd", "pc_first")); pc("pf_ht_pc", pfv("ht", "pc_first")); pc("pf_ihd_ref", pfv("ihd", "ref0_of_pc")); pc("pf_ht_ref", pfv("ht", "ref0_of_pc"))
pfn <- O$pub_flow_nodes[O$pub_flow_nodes$panel == "ihd", ]; pc("pf_ihd_hosp", pfn$pct[pfn$node == "h"])
pk <- O$pub_km; pkv <- function(g, t) 100 * pk$S[pk$group == g & pk$time == t]
pc("pk6_ami", pkv("ami", 6)); pc("pk6_ihd", pkv("ihd", 6)); pc("pk6_hf", pkv("hf", 6)); pc("pk6_stroke", pkv("stroke", 6))
