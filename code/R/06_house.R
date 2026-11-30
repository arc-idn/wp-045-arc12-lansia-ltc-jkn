# Step 6. House look of the exhibits: centre palette (AGE: Global Long-Term Care palette) by name, chart theme, number format, and the helpers that write the
# numbers behind every exhibit to outputs/tables/ (the ggplot wrapper, addXL and ex_tab). Reads R/arc_style.R (through R/04_setup.R) and
# the objects of R/05_objects.R; writes nothing by itself.

## ---- House chart theme and table style from R/arc_style.R, centre palette (AGE: Global Long-Term Care palette) by name ---------
th   <- function(b = 12) theme_arc(b)
LEAD <- arc_palette("AGE", "lead"); TINT <- arc_palette("AGE", "tint"); ACC <- arc_palette("AGE", "accent")
SEQ  <- arc_palette("AGE", "seq")
# fixed hues of the AGE theme (arc_style.R, .arc_fix_theme): teal -> cerulean, gold -> slate, rust -> red, purple -> charcoal, green -> olive, orange -> warm grey
FX <- ARC_FIX; FX[names(.arc_fix_theme[["global-ltc"]])] <- .arc_fix_theme[["global-ltc"]]
TEAL <- FX[["teal"]]; GOLD <- FX[["gold"]]; RUST <- FX[["rust"]]; GREEN <- FX[["green"]]
PURPLE <- FX[["purple"]]; ORANGE <- FX[["orange"]]; GREY <- FX[["grey"]]
ABAND_LAB  <- A$meta$aband_lab
ABAND_COLS <- setNames(SEQ[c(2, 4, 5, 6)], ABAND_LAB)                              # ordered age bands, light to dark
LVL_LAB    <- c("FKTP (Primary)", "FKRTL outpatient", "FKRTL inpatient")
LVL_COLS   <- setNames(c(TEAL, LEAD, GOLD), LVL_LAB)
ISLANDS    <- c("Jawa", "Sumatera", "Sulawesi", "Kalimantan", "Bali-Nusra", "Maluku-Papua", "Unknown")
ISLAND_COLS <- setNames(c(LEAD, TEAL, GOLD, PURPLE, GREEN, RUST, GREY), ISLANDS)
ENTRY_LAB  <- c("1 FKTP (Primary)", "2 FKRTL outpatient (direct to hospital)", "3 FKRTL inpatient (direct admission)")
ENTRY_COLS <- setNames(c(TEAL, LEAD, GOLD), ENTRY_LAB)
SEX_COLS   <- c(Male = ACC, Female = LEAD)
# many unordered series (the syndrome lines): distinct colours of the Global Long-Term Care palette, used in this order, recycled if more are needed
CAT_MANY   <- c("#14213D", "#1878A5", "#A23B4E", "#6E7F35", "#8CC0DB", "#5C6066", "#8D9197", "#0F5577", "#3A3D42", "#DCA0AD",
                "#5B6E85", "#E5C2CA", "#C5CED8", "#7F93AB")

fmt <- function(x) formatC(round(as.numeric(x)), format = "d", big.mark = ",")
pc1 <- function(x) paste0(formatC(x, format = "f", digits = 1), "%")
yrx <- function() scale_x_continuous(breaks = 2015:2024, labels = function(x) paste0("'", substr(x, 3, 4)))
short <- function(x) scales::label_number(scale_cut = scales::cut_short_scale())(x)   # 1.2M, 340K

## ---- Companion tables: every exhibit writes the numbers it shows to outputs/tables/<name>.csv --------------------------
## `wcsv(df, name)` writes the data frame as it stands (the name of the companion file of the earlier edition is kept) and records it in XL.
`%||%` <- function(a, b) if (is.null(a) || !length(a) || (length(a) == 1 && is.na(a))) b else a
XL <- list()
wcsv <- function(df, name) {
  d <- as.data.frame(df); d[] <- lapply(d, function(c) if (is.factor(c)) as.character(c) else c)
  XL[[name]] <<- d
  utils::write.csv(d, file.path(OUT_DIR, "tables", paste0(name, ".csv")), row.names = FALSE)
  invisible(df) }

## ---- A table of the paper: the data it shows go to outputs/tables/<name>.csv and the workbook; the table is a pipe table -----------
## `data` is written as it stands (before any formatting); `digits` names the columns shown with a fixed number of decimals and a
## thousands separator; `labels` renames columns for the reader; numeric columns are right-aligned, text columns left-aligned.
ex_tab <- function(data, name, labels = NULL, digits = NULL, show = NULL, right = NULL, csv = data) {
  wcsv(csv, name)
  d <- as.data.frame(data, check.names = FALSE); d[] <- lapply(d, function(c) if (is.factor(c)) as.character(c) else c)
  if (!is.null(show)) d <- d[, show, drop = FALSE]
  align <- ifelse(vapply(d, is.numeric, logical(1)) | names(d) %in% right, "r", "l")
  for (cn in names(d)) if (is.numeric(d[[cn]]))                   # fixed decimals where named, otherwise as stored (years, counts)
    d[[cn]] <- if (cn %in% names(digits)) ifelse(is.na(d[[cn]]), "-", formatC(d[[cn]], format = "f", digits = digits[[cn]], big.mark = ","))
               else ifelse(is.na(d[[cn]]), "-", as.character(d[[cn]]))
  if (!is.null(labels)) names(d)[match(names(labels), names(d))] <- unlist(labels)
  knitr::kable(d, format = "pipe", align = align, row.names = FALSE)
}

## ---- ICD-10 three-character code -> disease name (the name of the three-character code, from the dictionary labels of the claims files; data/icd10_3char.csv) ----
ICDLAB <- read.csv("data/icd10_3char.csv", stringsAsFactors = FALSE, col.names = c("icd3", "disease"))
addlab <- function(df) df |> dplyr::left_join(ICDLAB, by = "icd3") |>
  dplyr::mutate(disease = ifelse(is.na(disease) | disease == "", "(name not available)", disease),
                lbl = paste0(icd3, " ", ifelse(nchar(disease) > 44, paste0(substr(disease, 1, 44), "…"), disease)))

## ---- The companion tables of the earlier edition (8 November 2026), saved in data/frozen/edition_2026-11-08/, read back for the old-to-new comparisons ----
old_tab <- function(name) { d <- utils::read.csv(file.path("data", "frozen", "edition_2026-11-08", paste0(name, ".csv")), stringsAsFactors = FALSE, check.names = FALSE); relab(d) }
