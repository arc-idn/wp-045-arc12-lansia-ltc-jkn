# 01_clean.R  Cleaning: from the raw extract to the analysis cohort and the patient table `pt`
# Reads:  the list from extract_raw() (R/00_extract.R); data/lookup_province.csv
# Makes:  clean$lv_fkrtl, clean$lv_fktp (claims of the cohort), clean$demo (one row per member),
#         clean$pt (one row per patient, the backbone of every table), clean$conditions (case definitions)
#
# DECISIONS THAT SHAPE THE NUMBERS (change them here and every table follows)
#   D1  Member characteristics (birth date, sex, segment, class, province, weight, year of death) come from the
#       member's LATEST row (2024 snapshot), never from the claim row (the 2022 primary-care partition has 91% of
#       birth dates missing on the claim, which once removed a whole year of primary care).
#   D2  Cohort: a claim counts when the member is 45 to 110 years old in the year of service
#       (age = service year minus birth year). Service year = column `year` (hospital) or the year of the
#       registration date `date_kap` (primary care). Elderly = 60 or older at the time of the claim.
#   D3  Case definition (edition 4, orchestrator decision 2 of 8 Nov 2026): a condition is present when its ICD-10 code
#       starts a diagnosis token in the hospital fields FKL15A, FKL16, FKL17A, FKL18 or SDX, or the primary care fields
#       FKP14A or FKP15. Tokens are separated by ; , or space. A missing field is "no diagnosis" (never a diagnosis).
#       FKL15A is empty in 2015-2016 and for part of 2017-2018, so the canonical JKN standard reads FKL16 as well
#       (principal diagnosis = first non-empty of FKL15A, FKL16, FKL17A, FKL18: function princ_dx()). Editions 1 to 3
#       read FKL15A and SDX only; the old and new values are listed in the revision history of the report.
#   D5  Patient weight = the largest PSTV15 found on the patient's claims; the weight of a patient-year = the largest
#       PSTV15 on the claims of that year.
#   D4  Cost = FKL48, the verified amount (FKL47 is the claimed amount and is not used), summed over the hospital
#       claims with a verified amount above zero; weights = PSTV15 of the member.

AGE_MIN <- 45L; AGE_MAX <- 110L; ELDERLY_AGE <- 60L

# ---- Lookups -------------------------------------------------------------------------------
# Province code (BPS), name and island group.
PROV <- read.csv("data/lookup_province.csv", stringsAsFactors = FALSE)

# Chronic conditions (14) and geriatric syndromes (18): key, label, ICD-10 pattern.
# A pattern is matched at the start of a diagnosis token, so "I1[0-5]" finds I10, I110, I13.9 and not "XI10".
CONDITIONS <- data.frame(
  key = c("ht", "dm", "ihd", "hf", "stroke", "copd", "ckd", "cancer", "oa", "dementia", "depress", "liver", "thyroid", "anemia"),
  label = c("Hypertension (I10–15)", "Diabetes (E10–14)", "Ischaemic heart disease (I20–25)", "Heart failure (I50)",
            "Stroke (I60–69)", "Chronic respiratory disease (J40–47)", "Chronic kidney disease (N17–19)", "Cancer (C00–C97)",
            "Osteoarthritis (M15–19)", "Dementia (F00–03, G30)", "Depression (F32–33)", "Chronic liver disease (K70–76)",
            "Thyroid disorders (E00–07)", "Anaemia (D50–64)"),
  pattern = c("I1[0-5]", "E1[0-4]", "I2[0-5]", "I50", "I6[0-9]", "J4[0-7]", "N1[7-9]", "C([0-8][0-9]|9[0-7])",
              "M1[5-9]", "(F0[0-3]|G30)", "F3[23]", "K7[0-6]", "E0[0-7]", "D(5[0-9]|6[0-4])"),
  stringsAsFactors = FALSE)
SYNDROMES <- data.frame(
  key = c("fall_hipfx", "frac_fragility", "osteoporosis", "stroke_acute", "stroke_seq", "dementia", "parkinson", "delirium",
          "pressure_ulcer", "incontinence", "frailty", "syncope_falls", "cataract", "glaucoma", "hearing", "malnutrition",
          "pneumonia", "uti"),
  label = c("Hip and femur fracture (S72)", "Fragility fracture (vertebra, hip, limb)", "Osteoporosis (M80–81)",
            "Acute stroke (I60–64)", "Stroke sequelae (I69)", "Dementia (F00–03, G30–31)", "Parkinsonism (G20–21)",
            "Delirium (F05)", "Pressure ulcer (L89)", "Urinary incontinence (R32)", "Frailty and senility (R54)",
            "Syncope and falls (R55, W00–19)", "Cataract (H25–26)", "Glaucoma (H40)", "Hearing loss (H90–91)",
            "Malnutrition (E40–46)", "Pneumonia (J12–18)", "Urinary tract disease (N39)"),
  pattern = c("S72", "(S22|S32|S42|S52|S62|S72|S82)", "M8[01]", "I6[0-4]", "I69", "(F0[0-3]|G3[01])", "G2[01]", "F05", "L89", "R32", "R54",
              "(R55|W[01][0-9])", "H2[56]", "H40", "H9[01]", "E4[0-6]", "J1[2-8]", "N39"),
  stringsAsFactors = FALSE)

# ---- helpers -------------------------------------------------------------------------------
# Hospital diagnosis fields scanned for the case definition (D3), and the principal diagnosis of a claim: the first non-empty of
# FKL15A, FKL16, FKL17A and FKL18 (canonical JKN standard), cut to the three-character ICD-10 code.
HOSP_DX_FIELDS <- c("FKL15A", "FKL16", "FKL17A", "FKL18", "SDX")
princ_dx <- function(a, b, c, d) {
  nz <- function(x) { x <- as.character(x); x[!is.na(x) & !nzchar(trimws(x))] <- NA_character_; x }
  substr(data.table::fcoalesce(nz(a), nz(b), nz(c), nz(d)), 1, 3)
}
# Diagnosis tokens: one row per (patient, token) from the listed text fields; tokens are split at ; , or space.
dx_tokens <- function(dt, id, fields) {
  out <- lapply(fields, function(f) {
    x <- dt[[f]]; keep <- which(!is.na(x) & nzchar(x))
    rows <- unique(data.table::data.table(pid = dt[[id]][keep], x = x[keep]))
    us <- unique(rows$x)                                    # split each distinct text once, not every claim row
    sl <- strsplit(us, "[;, ]+")
    tk <- data.table::data.table(x = rep(us, lengths(sl)), tok = unlist(sl))
    tk[rows, on = "x", allow.cartesian = TRUE, nomatch = 0][, .(pid, tok)]
  })
  unique(data.table::rbindlist(out))
}
# Patients that have a token starting with the pattern (NA and "" are no diagnosis).
dx_patients <- function(tokens, pattern) {
  ut <- unique(tokens$tok)
  tokens[tok %in% ut[grepl(paste0("^(", pattern, ")"), ut, perl = TRUE)], unique(pid)]
}
# Round half away from zero (PostgreSQL round(numeric)); R's round() rounds halves to even.
round_half_up <- function(x, d = 0) sign(x) * floor(abs(x) * 10^d + 0.5) / 10^d
# SQL sum(): NA only when every value is NA.
sum_sql <- function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)

# ---- D1: one row per member (latest snapshot) -------------------------------------------------
make_demo <- function(member) {
  m <- data.table::copy(member)
  m[, yo := match(member_year, MEMBER_YEAR_ORDER)]
  data.table::setorder(m, PSTV01, yo)
  last <- unique(m, by = "PSTV01", fromLast = TRUE)          # the latest member-year row of each member
  # the oldest birth date over all rows of a member, used only for the member count of the cohort flow
  oldest <- m[, .(birth_oldest = min(PSTV03)), by = PSTV01]
  last <- merge(last, oldest, by = "PSTV01", sort = FALSE)
  last[, .(PSTV01, birth = PSTV03, birth_oldest, sex = as.integer(PSTV05), seg = as.integer(PSTV08), kelas = as.integer(PSTV07),
           prov = as.integer(PSTV09), kab = as.integer(PSTV10), reg_prov = as.integer(PSTV13), reg_kab = as.integer(PSTV14),
           dyear = as.integer(PSTV18), w = PSTV15)]
}

# ---- D2: cohort claims -----------------------------------------------------------------------
scope_cohort <- function(raw, demo) {
  by <- as.integer(format(demo$birth, "%Y"))
  fk <- data.table::copy(raw$fkrtl)
  fk[, age := year - by[match(PSTV01, demo$PSTV01)]]
  fk <- fk[age >= AGE_MIN & age <= AGE_MAX]
  fp <- data.table::copy(raw$fktp)
  fp[, yr := as.integer(format(date_kap, "%Y"))]
  fp[, age := yr - by[match(PSTV01, demo$PSTV01)]]
  fp <- fp[age >= AGE_MIN & age <= AGE_MAX]
  # D6  Referral tables (referrer type and geography) use the hospital inpatient claims of people aged 60 or older
  #     by the birth date written on the claim itself, with the referrer type known (98 = not recorded is left out).
  rf <- raw$fkrtl[FKL10 == 2 & !is.na(FKL28) & FKL28 != 98 & year - as.integer(format(PSTV03, "%Y")) >= ELDERLY_AGE,
                  .(FKL28, FKL05, FKL06, FKL25, FKL26)]
  list(fkrtl = fk, fktp = fp, ref = rf)
}

# ---- patient table ---------------------------------------------------------------------------
band_of <- function(age) as.integer(cut(age, c(-Inf, 59, 69, 79, Inf), labels = FALSE))
BAND_LAB <- c("Pre-elderly (45–59)", "Young-old (60–69)", "Middle-old (70–79)", "Oldest-old (80+)")
SEG_LAB  <- c("Bukan Pekerja", "PBI APBN", "PBI APBD", "PBPU (Mandiri)", "PPU")   # official segment names, PSTV08 = 1..5
SEG_EN   <- c("Non-worker", "PBI APBN", "PBI APBD", "PBPU (self-paying)", "PPU (salaried)")

make_pt <- function(cohort, demo) {
  fk <- cohort$fkrtl; fp <- cohort$fktp
  ev <- rbind(fk[, .(PSTV01, yr = year, age, wc = PSTV15, is_fktp = 0L, is_rj = as.integer(FKL10 %in% 1), is_ri = as.integer(FKL10 %in% 2),
                     cst = ifelse(FKL48 > 0, FKL48, NA_real_))],
              fp[, .(PSTV01, yr, age, wc = PSTV15, is_fktp = 1L, is_rj = 0L, is_ri = 0L, cst = NA_real_)])
  ev[, `:=`(is_fkrtl = 1L - is_fktp, has_c = as.integer(!is.na(cst)))]
  b <- ev[, .(w = max(wc), age_max = max(age), first_yr = min(yr), last_yr = max(yr), n_fktp = sum(is_fktp), n_rjtl = sum(is_rj),
              n_ritl = sum(is_ri), cs = sum(cst, na.rm = TRUE), cn = sum(has_c)), by = PSTV01]
  # D4: verified cost of the hospital claims with a positive verified amount (NA when there is none)
  b[, `:=`(total_cost = ifelse(cn > 0, cs, NA_real_), cs = NULL, cn = NULL)]
  # D3: conditions, scanned in the claim diagnosis fields
  tok <- unique(data.table::rbindlist(list(dx_tokens(fk, "PSTV01", HOSP_DX_FIELDS), dx_tokens(fp, "PSTV01", c("FKP14A", "FKP15")))))
  defs <- rbind(CONDITIONS[, c("key", "pattern")], data.frame(key = paste0("g_", SYNDROMES$key), pattern = SYNDROMES$pattern))
  # A flag is 1 when a diagnosis hit exists, 0 when the patient has at least one claim that could have shown it, and NA
  # when every claim of the patient lacks a diagnosis field (hospital claims with every diagnosis field missing, no primary care claim):
  # "no information" is not "no disease". Percentages by group use the patients with information (as the old engine did).
  present <- function(x) !is.na(x) & nzchar(trimws(as.character(x)))
  has_info <- b$n_fktp > 0 | b$PSTV01 %in% unique(fk$PSTV01[present(fk$FKL15A) | present(fk$FKL16) | present(fk$FKL17A) | present(fk$FKL18) | present(fk$SDX)])
  for (i in seq_len(nrow(defs))) {
    f <- as.integer(b$PSTV01 %in% dx_patients(tok, defs$pattern[i]))
    f[f == 0L & !has_info] <- NA_integer_
    b[, (defs$key[i]) := f]
  }
  # the patient weight is the largest PSTV15 on any of the patient's claims (the member row weight is kept as w_member)
  pt <- merge(b, data.table::setnames(data.table::copy(demo), "w", "w_member"), by = "PSTV01", sort = FALSE)
  chronic <- CONDITIONS$key
  pt[, ncc := rowSums(.SD, na.rm = TRUE), .SDcols = chronic]   # a condition without information counts as absent
  pt[, `:=`(aband = band_of(age_max), lansia = age_max >= ELDERLY_AGE,
            visits_total = n_fktp + n_rjtl + n_ritl, any_inp = n_ritl > 0, any_fktp = n_fktp > 0,
            any_fkrtl = (n_rjtl + n_ritl) > 0, mm2 = ncc >= 2, mm3 = ncc >= 3)]
  pt[, `:=`(grp = factor(BAND_LAB[aband], levels = BAND_LAB),
            mm_cat = factor(ifelse(ncc >= 4, "4+", as.character(ncc)), levels = c("0", "1", "2", "3", "4+")),
            sex_lab = ifelse(sex == 2, "Female", "Male"), seg_lab = SEG_LAB[seg], seg_en = SEG_EN[seg],
            pbi = ifelse(seg %in% 2:3, "PBI (subsidised)", "Non-PBI"),
            kelas_lab = paste("Class", c("I", "II", "III")[kelas]),
            island = PROV$island[match(prov, PROV$prov)])]
  pt[is.na(island), island := "Unknown"]
  pt
}

# ---- all cleaning in one call -----------------------------------------------------------------
clean_all <- function(raw) {
  demo <- make_demo(raw$member)
  cohort <- scope_cohort(raw, demo)
  pt <- make_pt(cohort, demo)
  list(demo = demo, lv_fkrtl = cohort$fkrtl, lv_fktp = cohort$fktp, ref_inp = cohort$ref, pt = pt)
}
