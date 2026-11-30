# 00_extract.R  Read the raw BPJS Kesehatan regular-sample files (ARC Dataverse, read-only)
# Reads:  <DATAVERSE>/3. Facility Based/Data Sampel BPJS/Nesting/Reguler/
#           MAIN BPJS MEMBER DATASET 2015-2024.rds      one row per member and member-year
#           MAIN BPJS FKRTL DATASET 2015-2024.rds       hospital (FKRTL) claims, 9.5 million rows
#           fktp_2015_2016.rds ... fktp_2024.rds        primary care (FKTP) claims, 7 partitions, 24.6 million rows
# Makes:  the list returned by extract_raw(): member, fkrtl, fktp with only the columns the analysis uses.
# No analytic decision is taken here (no cohort, no age, no case definition): that is R/01_clean.R.
# The files are the same rows the old engine loaded into the PostgreSQL schema "reguler", so no database
# is needed. Dataverse is read in place through ONE variable, ARC_DATAVERSE; nothing is written there.

DATAVERSE <- Sys.getenv("ARC_DATAVERSE", "data/dataverse")
BPJS_DIR  <- file.path(DATAVERSE, "3. Facility Based", "Data Sampel BPJS", "Nesting", "Reguler")

# Columns kept from each file (the others are never read by the analysis).
COLS_MEMBER <- c("PSTV01", "PSTV03", "PSTV05", "PSTV07", "PSTV08", "PSTV09", "PSTV10", "PSTV13", "PSTV14",
                 "PSTV15", "PSTV18", "member_year")
COLS_FKRTL  <- c("PSTV01", "PSTV15", "year", "FKL02", "FKL03", "FKL04", "FKL05", "FKL06", "FKL07", "FKL09", "FKL10",
                 "FKL11", "FKL14", "FKL15A", "FKL16", "FKL17A", "FKL18", "FKL19A", "FKL23", "FKL25", "FKL26", "FKL28", "FKP02", "PSTV03",
                 "SDX", "FKL47", "FKL48")
COLS_FKTP   <- c("PSTV01", "PSTV15", "date_kap", "FKP02", "FKP05", "FKP06", "FKP14A", "FKP15")
FKTP_PARTS  <- c("fktp_2015_2016", "fktp_2017_2018", "fktp_2019_2020", "fktp_2021", "fktp_2022", "fktp_2023", "fktp_2024")
MEMBER_YEAR_ORDER <- c("2015-2016", "2017-2018", "2019-2020", "2021", "2022", "2023", "2024")

# Read one rds, keep the listed columns that exist, drop the haven labels (plain integers and numbers).
read_cols <- function(file, cols) {
  x <- data.table::as.data.table(readRDS(file))
  x <- x[, intersect(cols, names(x)), with = FALSE]
  for (cc in names(x)) if (inherits(x[[cc]], "haven_labelled")) data.table::set(x, j = cc, value = as.numeric(unclass(x[[cc]])))
  x
}

extract_raw <- function(dir = BPJS_DIR) {
  if (!dir.exists(dir)) stop("BPJS sample not found at ", dir, ": set ARC_DATAVERSE (see README.md).")
  message("extract: member")
  member <- read_cols(file.path(dir, "MAIN BPJS MEMBER DATASET 2015-2024.rds"), COLS_MEMBER)
  message("extract: FKRTL")
  fkrtl <- read_cols(file.path(dir, "MAIN BPJS FKRTL DATASET 2015-2024.rds"), COLS_FKRTL)
  message("extract: FKTP partitions")
  fktp <- data.table::rbindlist(lapply(FKTP_PARTS, function(p) {
    x <- read_cols(file.path(dir, paste0(p, ".rds")), COLS_FKTP)
    x[, part := p]
    x
  }), fill = TRUE)
  list(member = member, fkrtl = fkrtl, fktp = fktp)
}
