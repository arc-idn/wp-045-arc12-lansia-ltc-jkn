# Step 5. The objects of the paper: list A (every table of the analysis) and the patient table pt, built from the raw sample files.
# Reads the Dataverse files through R/00_extract.R, cleans them (R/01_clean.R) and builds the tables (R/02_tables.R; the cost is the verified
# amount FKL48); reads data/lookup_province.csv and data/frozen/mf_geo.csv; writes nothing.
# The en dashes that the code writes inside labels become hyphens here, once, in `relab()`; no number changes.

for (.f in c("R/00_extract.R", "R/01_clean.R", "R/02_tables.R")) source(.f)

# Developer switch: AGE_DEV names a folder holding A.rds and pt.rds of an earlier run, so that the text can be edited without the 10 minute
# rebuild. The released paper never sets it: the render of the folder always builds A and pt from the raw files.
.dev <- Sys.getenv("AGE_DEV", "")
if (nzchar(.dev) && file.exists(file.path(.dev, "A.rds"))) {
  A <- readRDS(file.path(.dev, "A.rds")); pt <- readRDS(file.path(.dev, "pt.rds"))
} else {
  raw <- extract_raw()                          # raw sample files, only the columns used
  cl  <- clean_all(raw)                         # cohort, case definitions and the patient table (cost = the verified amount FKL48)
  rm(raw); invisible(gc())
  A   <- make_tables(cl)                        # list A: every table of the analysis
  pt  <- as.data.frame(cl$pt)                   # the patient table, used by the equity block and the stable subcohort
  rm(cl); invisible(gc())
}

# ---- labels: en dash and em dash of the code's labels become a hyphen, in text, factor levels and nested lists -------------
relab <- function(x) {
  fix <- function(s) gsub("[–—]", "-", s)
  if (is.data.frame(x)) { x[] <- lapply(x, relab); x }
  else if (is.factor(x)) { levels(x) <- fix(levels(x)); x }
  else if (is.character(x)) fix(x)
  else if (inherits(x, "integer64")) as.numeric(x)
  else if (is.list(x)) lapply(x, relab)
  else x
}
A <- relab(A); pt <- relab(pt)
BAND_LAB <- relab(BAND_LAB); CONDITIONS <- relab(CONDITIONS); SYNDROMES <- relab(SYNDROMES)
