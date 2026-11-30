# Step 11. Companion workbooks: the aggregate tables of the analysis as one sheet each (tables_aging_ltc_jkn.xlsx) and every exhibit of the
# paper as one sheet (aging_ltc_jkn_report_tables.xlsx). Reads list A (R/05_objects.R) and the record of exhibits XL (R/06_house.R);
# writes both files to outputs/.
write_workbook <- function() {
  invisible({
    ac <- function(d) { if (is.data.frame(d)) d[] <- lapply(d, function(c) if (is.factor(c)) as.character(c) else c); d }
    tabs <- lapply(A, ac); tabs <- tabs[vapply(tabs, is.data.frame, logical(1))]
    names(tabs) <- substr(names(tabs), 1, 31)
    writexl::write_xlsx(tabs, file.path(OUT_DIR, "tables_aging_ltc_jkn.xlsx"))
    ## every exhibit of the paper in one workbook (sheet = exhibit name, 31 characters at most)
    sheets <- setNames(XL, substr(make.unique(substr(names(XL), 1, 28), sep = "_"), 1, 31))
    writexl::write_xlsx(sheets, file.path(OUT_DIR, "aging_ltc_jkn_report_tables.xlsx"))
  })
}
