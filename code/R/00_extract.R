# NCD-E-03: optional raw-row extraction. Run from the project root or analysis/.
# All case definitions, exclusions, demographics, denominators and summaries
# are applied in R/01_clean.R and R/02_tables.R, never in PostgreSQL.
# libpq reads PGPASSWORD or ~/.pgpass; no credential is stored in this file.
needed <- c("DBI", "RPostgres", "haven")
missing <- needed[!vapply(needed, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) stop("Install packages: install.packages(c(", paste(shQuote(missing), collapse = ", "), "))")
DATA <- if (dir.exists("analysis")) "analysis/data" else "data"
dir.create(DATA, showWarnings = FALSE, recursive = TRUE)
con <- DBI::dbConnect(RPostgres::Postgres(),
  dbname = Sys.getenv("BPJS_DB_NAME"),
  host = Sys.getenv("BPJS_DB_HOST"), port = as.integer(Sys.getenv("BPJS_DB_PORT")),
  user = Sys.getenv("BPJS_DB_USER")
)
save_query <- function(sql, name) {
  x <- DBI::dbGetQuery(con, sql)
  saveRDS(x, file.path(DATA, name))
  message(name, ": ", nrow(x), " raw rows")
  invisible(NULL)
}
# Wide cardiovascular envelope includes I20-I25 context and secondary AMI;
# Z09 and missing admission diagnoses remain available for exclusions in R.
envelope <- "upper(concat_ws(' ', \"FKL15A\", \"FKL16\", \"FKL17A\", \"FKL18\", \"SDX\")) ~ 'I2[0-5]'"
save_query(
  paste0('SELECT ("PSTV01"::bigint)::text AS "PSTV01", "PSTV15", year,
  "FKL03", "FKL04", "FKL05", "FKL06", "FKL07", "FKL09", "FKL10", "FKL11", "FKL14",
  "FKL15A", "FKL16", "FKL17A", "FKL18", "SDX", "FKL19A", "FKL23",
  "FKL25", "FKL26", "FKL28", "FKL48", "FKP02" FROM reguler.fkrtl WHERE ', envelope),
  "fkrtl_ami_candidates.rds"
)
save_query(paste0('SELECT (f."PSTV01"::bigint)::text AS "PSTV01", f.year, f."FKL15A", f."SDX"
  FROM reguler.fkrtl f WHERE f."PSTV01" IN
  (SELECT "PSTV01" FROM reguler.fkrtl WHERE ', envelope, ")"), "fkrtl_cohort_dx.rds")
# The complete membership file preserves both the latest eligible birth record
# and the unrestricted latest population record, which are different universes.
save_query('SELECT ("PSTV01"::bigint)::text AS "PSTV01", member_year, "PSTV03", "PSTV05",
  "PSTV07", "PSTV08", "PSTV09", "PSTV10", "PSTV13", "PSTV14", "PSTV15", "PSTV18"
  FROM reguler.member', "member_raw.rds")
tables <- c(
  fktp_2015_2016 = "FKP15", fktp_2017_2018 = "FKP14A", fktp_2019_2020 = "FKP14A",
  fktp_2021 = "FKP14A", fktp_2022 = "FKP14A", fktp_2023 = "FKP14A", fktp_2024 = "FKP14A"
)
for (tb in names(tables)) {
  sql <- sprintf("SELECT date_kap, \"%s\" AS diagnosis FROM reguler.%s
    WHERE upper(\"%s\") ~ 'I2[0-5]'", tables[[tb]], tb, tables[[tb]])
  save_query(sql, paste0(tb, "_raw.rds"))
}
DBI::dbDisconnect(con)
# One Dataverse root, read-only. Keep the survey variables locally for offline knitting.
DATAVERSE <- Sys.getenv("ARC_DATAVERSE", "data/dataverse")
survey_file <- file.path(DATAVERSE, "1. Population Based", "Riskesdas", "Riskesdas 2018", "Individu_Riskesdas 2018_Final.sav")
if (!file.exists(survey_file)) stop("Survey source missing: set ARC_DATAVERSE before extraction")
survey <- haven::read_sav(survey_file, col_select = c(B10B14, weight_final, B1R1))
saveRDS(as.data.frame(survey), file.path(DATA, "riskesdas_heart_raw.rds"))
files <- list.files(DATA, "_raw\\.rds$|candidates\\.rds$|cohort_dx\\.rds$", full.names = TRUE)
writeLines(
  c(
    "# Raw extraction log", "", paste("Extracted", format(Sys.time(), "%Y-%m-%d %H:%M")),
    "All database statements are SELECT. Analytic decisions run locally in R.", "",
    "| File | Bytes | MD5 |", "|---|---:|---|",
    sprintf("| %s | %s | %s |", basename(files), file.size(files), tools::md5sum(files))
  ),
  file.path(DATA, "EXTRACT_LOG.md")
)
