# NCD-E-03: optional raw-row extraction for the outcome, referral and equity chapters
# (report Pillars K to N, "After the admission" to "Is the gap changing?", added 2026-10-10).
# Run once from the project root or analysis/. Knitting never runs this file.
#
# Why a second extraction: the outcome chapters need three fields the first
# extraction (00_extract.R) did not carry, and the folder must hold them so the
# analysis re-runs from analysis/data/ alone:
#   1. member_status per membership edition: a person is followed while an ACTIVE
#      member, and the admission rates use active members as the denominator.
#   2. dates, setting and discharge status of EVERY hospital claim of the candidate
#      patients, not only the cardiovascular ones: readmission for any cause and an
#      in-hospital death at any later admission need them.
#   3. primary-care (FKTP) visits WITH the person id: the return to primary care
#      after discharge and the route into the first admission need them.
# The candidate patients are the same universe as 00_extract.R: anyone with an
# I20-I25 code in FKL15A, FKL16, FKL17A, FKL18 or SDX on any hospital claim.
# Raw rows only; every case definition and every summary is applied in R
# (R/04_outcomes.R). The primary-care file is named cohort_fktp_*, not fktp_*, because
# R/02_tables.R reads every data/fktp_*_raw.rds as the yearly AMI visit extracts.
#
# Source, one of:
#   - the BPJS Kesehatan sample database (BPJS_DB_NAME), schema reguler (default; libpq reads PGPASSWORD or
#     ~/.pgpass, no credential is stored here), or
#   - a raw parquet copy of the same three tables, when ARC_JKN_PARQUET names a
#     folder holding fkrtl.parquet, fktp.parquet and member.parquet (a SELECT *
#     copy of reguler.fkrtl, the reguler.fktp_* tables and reguler.member).
needed <- c("DBI", "duckdb")
missing <- needed[!vapply(needed, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) stop("Install packages: install.packages(c(", paste(shQuote(missing), collapse = ", "), "))")
DATA <- if (dir.exists("analysis")) "analysis/data" else "data"
PARQ <- Sys.getenv("ARC_JKN_PARQUET", "")

envelope <- "regexp_matches(upper(concat_ws(' ', \"FKL15A\", \"FKL16\", \"FKL17A\", \"FKL18\", \"SDX\")), 'I2[0-5]')"
if (nzchar(PARQ)) {
  # ---- parquet copy, read with duckdb -------------------------------------------
  con <- DBI::dbConnect(duckdb::duckdb())
  src <- function(t) sprintf("read_parquet('%s')", file.path(PARQ, paste0(t, ".parquet")))
  FKRTL <- src("fkrtl")
  FKTP <- src("fktp")
  MEMBER <- src("member")
  pid <- "CAST(CAST(\"PSTV01\" AS BIGINT) AS VARCHAR)"
  source_label <- paste("raw parquet copy of reguler.*:", PARQ)
} else {
  # ---- PostgreSQL, the work's canonical source -----------------------------------
  if (!requireNamespace("RPostgres", quietly = TRUE)) stop("Install packages: install.packages('RPostgres')")
  con <- DBI::dbConnect(RPostgres::Postgres(),
    dbname = Sys.getenv("BPJS_DB_NAME"),
    host = Sys.getenv("BPJS_DB_HOST"), port = as.integer(Sys.getenv("BPJS_DB_PORT")),
    user = Sys.getenv("BPJS_DB_USER")
  )
  envelope <- "upper(concat_ws(' ', \"FKL15A\", \"FKL16\", \"FKL17A\", \"FKL18\", \"SDX\")) ~ 'I2[0-5]'"
  FKRTL <- "reguler.fkrtl"
  MEMBER <- "reguler.member"
  FKTP <- paste0("(", paste(sprintf(
    "SELECT \"PSTV01\", date_kap, \"FKP02\", \"FKP13\", \"FKP15\", \"PNK16\" FROM reguler.%s",
    c("fktp_2015_2016", "fktp_2017_2018", "fktp_2019_2020", "fktp_2021", "fktp_2022", "fktp_2023", "fktp_2024")
  ), collapse = " UNION ALL "), ") f")
  pid <- "(\"PSTV01\"::bigint)::text"
  source_label <- "the BPJS Kesehatan sample database (BPJS_DB_NAME), schema reguler"
}
save_query <- function(sql, name) {
  x <- DBI::dbGetQuery(con, sql)
  saveRDS(x, file.path(DATA, name))
  message(name, ": ", nrow(x), " raw rows")
  invisible(nrow(x))
}
cand <- sprintf("CAST(\"PSTV01\" AS BIGINT) IN (SELECT CAST(\"PSTV01\" AS BIGINT) FROM %s WHERE %s)", FKRTL, envelope)

# 1. membership status of every edition (joins member_raw.rds on PSTV01 + member_year)
n1 <- save_query(sprintf("SELECT %s AS \"PSTV01\", member_year, member_status FROM %s", pid, MEMBER),
  "member_status_raw.rds")
# 2. every hospital claim of the candidate patients, the fields an episode needs
n2 <- save_query(sprintf("SELECT %s AS \"PSTV01\", \"PSTV15\", \"FKL03\", \"FKL04\", \"FKL10\", \"FKL14\",
  \"FKL15A\", \"FKL16\", \"FKL25\", \"FKP02\" FROM %s WHERE %s", pid, FKRTL, cand),
  "fkrtl_cohort_claims_raw.rds")
# 3. every primary-care visit of the candidate patients
n3 <- save_query(sprintf("SELECT %s AS \"PSTV01\", date_kap, \"FKP02\", \"FKP13\", \"FKP15\", \"PNK16\"
  FROM %s WHERE %s", pid, FKTP, cand),
  "cohort_fktp_contacts_raw.rds")
DBI::dbDisconnect(con, shutdown = TRUE)

files <- file.path(DATA, c("member_status_raw.rds", "fkrtl_cohort_claims_raw.rds", "cohort_fktp_contacts_raw.rds"))
writeLines(
  c(
    "# Raw extraction log, outcome chapters (R/00b_extract_outcomes.R)", "",
    paste("Extracted", format(Sys.time(), "%Y-%m-%d %H:%M"), "from", source_label),
    "All statements are SELECT on raw rows. Analytic decisions run in R/04_outcomes.R.", "",
    "| File | Rows | Bytes | MD5 |", "|---|---:|---:|---|",
    sprintf("| %s | %s | %s | %s |", basename(files), c(n1, n2, n3), file.size(files), tools::md5sum(files))
  ),
  file.path(DATA, "EXTRACT_LOG_OUTCOMES.md")
)
