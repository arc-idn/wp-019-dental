# NCD-F-01: copy the raw oral-dental claim rows (hospital and primary care) into data/, for the diagnoses-by-number-of-visits tables
# (Table B.5, B.6) and for testing how the hospital admission diagnosis is classified. Not run by the report: run it once, here, to create
# data/dental_claim_rows.rds. SELECT only, one read-only snapshot transaction; nothing is written to the database.
# No cleaning, flags, counts or aggregation in SQL: which field gives the diagnosis of a visit, and how a patient is counted, is decided in
# R/04_visits_by_diagnosis.R. The only selection is the engine's case net: a K00-K14 code in FKL15A, FKL16, FKL17A, FKL18 or SDX (hospital) or
# FKP14A/FKP15 (primary care), 2015-2024, for a member with a date of birth, exactly as R/sql_engine/engine_dental.R built its table `dv`.
# The member number is replaced by its md5 hash so that no member number leaves the database.
# Credentials: libpq reads PGPASSWORD or ~/.pgpass; nothing is stored here. Optional: BPJS_DB_HOST, BPJS_DB_PORT, BPJS_DB_NAME, BPJS_DB_USER.
# Run from the project folder: Rscript analysis/R/00_extract.R
# Expected (the engine log of 5 October 2026, also in the bundle): 321,213 hospital rows + 1,026,108 primary-care rows = 1,347,321 rows of 384,256
# patients. The script stops if any of these differs.
required <- c("DBI", "RPostgres")
missing <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) stop("Install first: install.packages(c(", paste(dQuote(missing, FALSE), collapse = ", "), "))")
ROOT <- if (dir.exists("analysis")) "analysis" else "."
DATA <- file.path(ROOT, "data")
dir.create(DATA, recursive = TRUE, showWarnings = FALSE)
B <- readRDS(file.path(ROOT, "dental_jkn_aggregates.rds"))
n_rows_expected <- as.numeric(B$meta$dv_rows)
n_pts_expected <- as.numeric(B$meta$dv_pids)
n_fkrtl_expected <- sum(as.numeric(B$util_year$raw[B$util_year$lvl != "fktp"]))   # 321,213 hospital claims (310,793 outpatient + 10,420 inpatient)
n_fktp_expected <- sum(as.numeric(B$util_year$raw[B$util_year$lvl == "fktp"]))    # 1,026,108 primary-care visits
con <- DBI::dbConnect(RPostgres::Postgres(),
  dbname = Sys.getenv("BPJS_DB_NAME"),
  host = Sys.getenv("BPJS_DB_HOST", Sys.getenv("BPJS_DB_HOST")),
  port = as.integer(Sys.getenv("BPJS_DB_PORT")),
  user = Sys.getenv("BPJS_DB_USER", Sys.getenv("BPJS_DB_USER"))
)
DBI::dbExecute(con, "BEGIN TRANSACTION ISOLATION LEVEL REPEATABLE READ READ ONLY")
q <- function(sql) DBI::dbGetQuery(con, sql)
DENT <- "^K0[0-9]|^K1[0-4]"
# members with a date of birth (the engine's table `demo`)
MEM <- "(f.\"PSTV01\"::bigint)::text IN (SELECT (m.\"PSTV01\"::bigint)::text FROM reguler.member m WHERE m.\"PSTV03\" IS NOT NULL)"

# ---- hospital claims (FKRTL) ----
w_fkrtl <- sprintf("f.year BETWEEN 2015 AND 2024 AND (upper(left(trim(f.\"FKL15A\"),3)) ~ '%s' OR upper(left(trim(f.\"FKL16\"),3)) ~ '%s'
  OR upper(left(trim(f.\"FKL17A\"),3)) ~ '%s' OR upper(left(trim(f.\"FKL18\"),3)) ~ '%s'
  OR (f.\"SDX\" IS NOT NULL AND upper(f.\"SDX\") ~ '(^|;)K0[0-9]|(^|;)K1[0-4]')) AND %s", DENT, DENT, DENT, DENT, MEM)
fkrtl <- q(paste0("SELECT md5((f.\"PSTV01\"::bigint)::text) AS pid, f.year::int AS yr, f.\"PSTV15\"::numeric AS \"PSTV15\", f.\"FKL10\"::int AS \"FKL10\",
  f.\"FKL03\"::text AS \"FKL03\", f.\"FKL15A\" AS \"FKL15A\", f.\"FKL16\" AS \"FKL16\", f.\"FKL17A\" AS \"FKL17A\", f.\"FKL18\" AS \"FKL18\", f.\"SDX\" AS \"SDX\"
  FROM reguler.fkrtl f WHERE ", w_fkrtl))
n_fkrtl_sql <- q(paste0("SELECT count(*)::int AS n FROM reguler.fkrtl f WHERE ", w_fkrtl))$n
if (nrow(fkrtl) != n_fkrtl_sql) stop("Hospital row count mismatch: ", nrow(fkrtl), " read, ", n_fkrtl_sql, " in the source.")

# ---- primary-care visits (FKTP): one table per year range; the diagnosis column is FKP14A where the table has it, else FKP15 ----
tabs <- q("SELECT table_name FROM information_schema.tables WHERE table_schema='reguler' AND table_name LIKE 'fktp%' ORDER BY table_name")$table_name
has_col <- function(t, c) nrow(q(sprintf("SELECT 1 FROM information_schema.columns WHERE table_schema='reguler' AND table_name='%s' AND column_name='%s'", t, c))) > 0
fktp <- list(); n_fktp_sql <- 0L
for (tb in tabs) {
  dx <- if (has_col(tb, "FKP14A")) "FKP14A" else "FKP15"
  w <- sprintf("EXTRACT(YEAR FROM f.date_kap) BETWEEN 2015 AND 2024 AND upper(left(trim(f.\"%s\"),3)) ~ '%s' AND %s", dx, DENT, MEM)
  fktp[[tb]] <- q(sprintf("SELECT md5((f.\"PSTV01\"::bigint)::text) AS pid, EXTRACT(YEAR FROM f.date_kap)::int AS yr, f.\"PSTV15\"::numeric AS \"PSTV15\",
    f.date_kap::text AS date_kap, f.\"%s\" AS dx, '%s'::text AS dx_field FROM reguler.%s f WHERE %s", dx, dx, tb, w))
  n_fktp_sql <- n_fktp_sql + q(sprintf("SELECT count(*)::int AS n FROM reguler.%s f WHERE %s", tb, w))$n
}
fktp <- do.call(rbind, fktp)
if (nrow(fktp) != n_fktp_sql) stop("Primary-care row count mismatch: ", nrow(fktp), " read, ", n_fktp_sql, " in the source.")

if (nrow(fkrtl) != n_fkrtl_expected) stop("Hospital rows: ", nrow(fkrtl), " read, ", n_fkrtl_expected, " expected from the bundle (util_year).")
if (nrow(fktp) != n_fktp_expected) stop("Primary-care rows: ", nrow(fktp), " read, ", n_fktp_expected, " expected from the bundle (util_year).")
n_rows <- nrow(fkrtl) + nrow(fktp)
n_pts <- length(unique(c(fkrtl$pid, fktp$pid)))
if (n_rows != n_rows_expected) stop("Rows: ", n_rows, " read, ", n_rows_expected, " expected from the bundle (meta$dv_rows).")
if (n_pts != n_pts_expected) stop("Patients: ", n_pts, " read, ", n_pts_expected, " expected from the bundle (meta$dv_pids).")
f <- file.path(DATA, "dental_claim_rows.rds")
saveRDS(list(fkrtl = fkrtl, fktp = fktp), f, compress = "xz")
DBI::dbExecute(con, "COMMIT")
DBI::dbDisconnect(con)
message("dental_claim_rows.rds: ", nrow(fkrtl), " hospital rows + ", nrow(fktp), " primary-care rows = ", n_rows, " rows, ", n_pts, " patients (expected ", n_rows_expected, " and ", n_pts_expected, ")")
write.csv(data.frame(file = "dental_claim_rows.rds", rows_fkrtl = nrow(fkrtl), rows_fktp = nrow(fktp), rows = n_rows, patients = n_pts,
  md5 = unname(tools::md5sum(f)), bytes = file.size(f), extracted = format(Sys.time())), file.path(DATA, "EXTRACT_LOG.csv"), row.names = FALSE)
