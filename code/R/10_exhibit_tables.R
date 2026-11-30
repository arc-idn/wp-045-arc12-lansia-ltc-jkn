# Step 10. Tables of the paper, one function per table. Each writes the data it shows to outputs/tables/<name>.csv (and the workbook)
# through ex_tab() of R/06_house.R and returns the pipe table that its chunk in the text prints. The title of each table is its caption
# in the text. Reads the objects of R/05_objects.R and R/08_numbers.R. The name of each companion file is the one of the earlier edition.

# ---- Data: cohort and characteristics ---------------------------------------------------------------------------------------------
# how the analysis cohort is formed (raw sample numbers); reads A$cohort_flow; writes L0_1_cohort_flow.csv.
t_cohort <- function() { cf <- A$cohort_flow
  d <- data.frame(Step = c("Regular sample members aged 45 or more (latest snapshot)", "Analysis cohort: aged 45 or more with at least one claim (FKTP or FKRTL)",
                           "Of whom patients with a primary care (FKTP) claim", "Of whom patients with a hospital (FKRTL) claim", "Of whom patients with at least one inpatient stay",
                           "Elderly cohort: aged 60 or more with at least one claim"),
                  `Patients (sample)` = c(cf$member_45plus_latest_def, cf$analytic_cohort_45plus, cf$fktp_pts, cf$fkrtl_pts, cf$inpatient_pts, cf$analytic_cohort_lansia), check.names = FALSE)
  ex_tab(d, "L0_1_cohort_flow", digits = list(`Patients (sample)` = 0)) }
# patients aged 45 or more by age group; reads A$strata_patient; writes L0_2_strata_usia.csv.
t_strata <- function() { sp <- A$strata_patient |> dplyr::mutate(grp = as.character(grp)) |> dplyr::filter(!is.na(grp))
  ex_tab(sp, "L0_2_strata_usia", labels = list(grp = "Age group", weighted = "Patients (weighted)", raw = "Patients (sample)", pct_w = "Share (%)"), digits = list(weighted = 0, raw = 0, pct_w = 1)) }
# characteristics of the elderly patients (primary care, hospital, all) against all elderly members, column per cent; reads A$table1; writes T1_karakteristik.csv.
t_characteristics <- function() {
  ex_tab(A$table1, "T1_karakteristik", labels = list(char = "Characteristic", level = "Category", FKTP = "Primary care (%)", FKRTL = "Hospital (%)", Overall = "All elderly patients (%)", GeneralPop = "All elderly members (%)"),
         digits = list(FKTP = 1, FKRTL = 1, Overall = 1, GeneralPop = 1)) }

# ---- RQ1 ---------------------------------------------------------------------------------------------------------------------------------------
# patients aged 45 or more and aged 60 or more served per year; reads A$prev_year_total and A$prev_year_lansia; writes A1_prev_year_total.csv.
t_prev_year <- function() {
  d <- A$prev_year_total |> dplyr::left_join(A$prev_year_lansia |> dplyr::rename(lansia_raw = raw_pts, lansia_wt = wt_pts), by = "yr") |>
    dplyr::transmute(Year = yr, `Aged 45 or more (sample)` = raw_pts, `Aged 45 or more (weighted)` = wt_pts, `Aged 60 or more (sample)` = lansia_raw, `Aged 60 or more (weighted)` = lansia_wt)
  ex_tab(d, "A1_prev_year_total", digits = setNames(rep(list(0), 4), names(d)[-1])) }
# the 15 provinces with the most elderly patients; reads A$geo_prov; writes A3_geo_prov.csv.
t_geo_prov <- function() {
  gp <- A$geo_prov |> dplyr::select(Province = prov_name, Island = island, Sample = raw_pts, Weighted = wt_pts, `%` = pct) |> head(15)
  ex_tab(gp, "A3_geo_prov", labels = list(Sample = "Patients (sample)", Weighted = "Patients (weighted)", `%` = "Share (%)"), digits = list(Sample = 0, Weighted = 0, `%` = 1)) }
# all elderly patients against the stable subcohort; reads A5 (R/08_numbers.R); writes J1_stable_subcohort.csv.
t_stable <- function() ex_tab(A5, "J1_stable_subcohort", labels = list(cohort = "Group", n = "Patients (sample)", any_inp = "Ever admitted (%)", ht = "Hypertension (%)", dm = "Diabetes (%)",
  ihd = "Ischaemic heart disease (%)", stroke = "Stroke (%)", g_dementia = "Dementia (%)", g_frailty = "Frailty (%)"),
  digits = list(n = 0, any_inp = 1, ht = 1, dm = 1, ihd = 1, stroke = 1, g_dementia = 1, g_frailty = 1))

# ---- RQ2 ---------------------------------------------------------------------------------------------------------------------------------------
# entry point at the first observed contact; reads A$entry_overall.
t_entry <- function() ex_tab(A$entry_overall |> dplyr::mutate(entry = stringr::str_remove(entry, "^[0-9] ")), "E1_entry_overall_table",
  labels = list(entry = "Entry point (first contact)", raw = "Patients (sample)", wt = "Patients (weighted)", pct = "Share (%)"), digits = list(raw = 0, wt = 0, pct = 1)) 
# hospital class at a direct hospital entry; reads A$entry_fkrtl_class; writes E5_entry_fkrtl_class.csv.
t_entry_class <- function() ex_tab(A$entry_fkrtl_class, "E5_entry_fkrtl_class", labels = list(kelas_rs = "Hospital class", raw = "Patients (sample)", pct = "Share (%)"), digits = list(raw = 0, pct = 1))
# the 12 most frequent first-contact diagnoses; reads A$entry_dx_top; writes E6_entry_dx_top.csv.
t_entry_dx <- function() { ed <- A$entry_dx_top |> dplyr::filter(icd3 != "" & !is.na(icd3) & nchar(icd3) == 3) |> head(12) |> addlab()
  ex_tab(ed |> dplyr::select(icd3, disease, raw), "E6_entry_dx_top", labels = list(icd3 = "ICD-10", disease = "Disease (diagnosis at first contact)", raw = "Patients (sample)"), digits = list(raw = 0), csv = ed) }
# the 15 most frequent primary care diagnoses; reads A$fktp_dx_top (the figure writes B1_fktp_dx_top.csv).
t_fktp_dx <- function() { fd <- A$fktp_dx_top |> dplyr::filter(icd3 != "" & !is.na(icd3) & nchar(icd3) == 3) |> head(15) |> addlab()
  ex_tab(fd |> dplyr::select(icd3, disease, raw, wt), "B1_fktp_dx_top_table", labels = list(icd3 = "ICD-10", disease = "Disease", raw = "Visits (sample)", wt = "Visits (weighted)"), digits = list(raw = 0, wt = 0)) }
# elderly using primary care, hospital care or both; reads A$coverage; writes B2_coverage.csv.
t_coverage <- function() ex_tab(A$coverage, "B2_coverage", labels = list(grpc = "Level of care", wt = "Patients (weighted)", raw = "Patients (sample)", pct = "Share (%)"), digits = list(wt = 0, raw = 0, pct = 1))
# share of the hospital claims of the elderly that carry a referral number from primary care; reads A$referral_rate_year; writes D1_referral_rate_year.csv.
t_referral_year <- function() ex_tab(A$referral_rate_year, "D1_referral_rate_year", labels = list(yr = "Year", pct_via_fktp = "Hospital claims with a primary care referral number (%)"), digits = list(pct_via_fktp = 1))
# type of referrer of inpatient care; reads A$referrer_type; writes D2_referrer_type.csv.
t_referrer <- function() { rt <- A$referrer_type |> head(8)
  ex_tab(rt |> dplyr::select(perujuk, raw, pct), "D2_referrer_type", labels = list(perujuk = "Type of referrer", raw = "Inpatient claims (sample)", pct = "Share (%)"), digits = list(raw = 0, pct = 1), csv = rt) }
# referral geography of inpatient care; reads A$referral_geo; writes D3_referral_geo.csv.
t_referral_geo <- function() { rg <- A$referral_geo
  d <- data.frame(Category = c("Within the same district or city", "Between districts of one province", "Between provinces"), `Inpatient claims (sample)` = c(rg$same_kab, rg$cross_kab, rg$cross_prov),
                  `Share (%)` = round(100 * c(rg$same_kab, rg$cross_kab, rg$cross_prov) / rg$tot, 1), check.names = FALSE)
  ex_tab(d, "D3_referral_geo", digits = list(`Inpatient claims (sample)` = 0, `Share (%)` = 1)) }
# residence against the registered primary care facility (published values); reads A$mf_geo; writes E1_member_faskes.csv.
t_member_faskes <- function() { mg <- A$mf_geo
  d <- data.frame(Indicator = c("Facility registered in the same province", "Facility registered in the same district or city"), `Share of members (%)` = c(mg$same_prov, mg$same_kab), check.names = FALSE)
  ex_tab(d, "E1_member_faskes", digits = list(`Share of members (%)` = 1)) }

# ---- RQ3 ---------------------------------------------------------------------------------------------------------------------------------------
# severity of inpatient episodes of the elderly; reads A$severity; writes C3_severity.csv.
t_severity <- function() { sev <- A$severity |> dplyr::mutate(pct = round(100 * wt / sum(wt), 1))
  ex_tab(sev, "C3_severity", labels = list(severity = "Severity level (FKL23)", raw = "Episodes (sample)", wt = "Episodes (weighted)", pct = "Share (%)"), digits = list(raw = 0, wt = 0, pct = 1)) }
# the 15 most frequent inpatient diagnoses; reads A$fkrtl_inp_dx_top; writes C4_inp_dx_top.csv.
t_inp_dx <- function() { idx <- A$fkrtl_inp_dx_top |> dplyr::filter(icd3 != "" & !is.na(icd3) & nchar(icd3) == 3) |> head(15) |> addlab()
  ex_tab(idx |> dplyr::select(icd3, disease, raw, wt), "C4_inp_dx_top", labels = list(icd3 = "ICD-10", disease = "Disease (inpatient diagnosis)", raw = "Episodes (sample)", wt = "Episodes (weighted)"), digits = list(raw = 0, wt = 0), csv = idx) }
# the 15 most frequent hospital outpatient diagnoses; reads A$fkrtl_out_dx_top; writes C5_out_dx_top.csv.
t_out_dx <- function() { odx <- A$fkrtl_out_dx_top |> dplyr::filter(icd3 != "" & !is.na(icd3) & nchar(icd3) == 3) |> head(15) |> addlab()
  ex_tab(odx |> dplyr::select(icd3, disease, raw, wt), "C5_out_dx_top", labels = list(icd3 = "ICD-10", disease = "Disease (outpatient diagnosis)", raw = "Visits (sample)", wt = "Visits (weighted)"), digits = list(raw = 0, wt = 0), csv = odx) }

# ---- RQ4 ---------------------------------------------------------------------------------------------------------------------------------------
# readmission, mortality and end of life of the elderly; reads A$readmit, A$polypharmacy_proxy, A$mort_overall and A$eol; writes F4_outcomes.csv.
t_outcomes <- function() { rd <- A$readmit; po <- A$polypharmacy_proxy; mo <- A$mort_overall; eol <- A$eol
  d <- data.frame(Indicator = c("Readmission within 30 days (all causes)", "Readmission within 90 days (all causes)", "Patients with 2 or more chronic conditions (proxy for medication burden)",
                                "Patients with 3 or more chronic conditions", "Crude mortality: patients with a recorded year of death (PSTV18)", "Mean inpatient stays in the year of death",
                                "Mean verified hospital cost in the year of death (IDR)"),
                  Value = c(pc1(rd$readmit30_pct), pc1(rd$readmit90_pct), pc1(po$pct_mm2), pc1(po$pct_mm3), pc1(mo$crude_pct), formatC(eol$mean_adm_death_yr, format = "f", digits = 2), fmt(eol$mean_cost_death_yr)))
  ex_tab(d, "F4_outcomes") }

# ---- RQ5 ---------------------------------------------------------------------------------------------------------------------------------------
# multimorbidity by age group; reads A$mm_by_band; writes G2_mm_by_band.csv.
t_mm_band <- function() { mb <- A$mm_by_band |> dplyr::filter(!is.na(grp)) |> dplyr::mutate(grp = factor(grp, levels = ABAND_LAB)) |> dplyr::arrange(grp)
  ex_tab(mb, "G2_mm_by_band", labels = list(grp = "Age group", n = "Patients (sample)", mean_ncc = "Mean number of conditions", pct_mm2 = "2 or more conditions (%)", pct_mm3 = "3 or more conditions (%)"),
         digits = list(n = 0, mean_ncc = 2, pct_mm2 = 1, pct_mm3 = 1)) }
# the 12 most frequent pairs of chronic conditions; reads A$mm_dyads; writes G4_mm_dyads.csv.
t_dyads <- function() { dy <- A$mm_dyads |> head(12)
  ex_tab(dy, "G4_mm_dyads", labels = list(pair = "Pair of chronic conditions", n_pts = "Patients (sample)", wt_pts = "Patients (weighted)"), digits = list(n_pts = 0, wt_pts = 0)) }

# ---- RQ6 ---------------------------------------------------------------------------------------------------------------------------------------
# verified hospital cost per patient by age group; reads A$cost_percapita_band; writes H2_cost_percapita_band.csv.
t_cost_band <- function() { cpb <- A$cost_percapita_band |> dplyr::filter(!is.na(grp)) |> dplyr::mutate(grp = factor(grp, levels = ABAND_LAB)) |> dplyr::arrange(grp)
  ex_tab(cpb, "H2_cost_percapita_band", labels = list(grp = "Age group", n = "Patients (sample)", wt_pts = "Patients (weighted)", tot_cost_bil = "Total verified cost (billion IDR)", mean_cost_pp = "Mean verified cost per patient (IDR)"),
         digits = list(n = 0, wt_pts = 0, tot_cost_bil = 0, mean_cost_pp = 0)) }
# the 12 INA-CBG groups with the most claims of the elderly; reads A$cbg_top; writes H3_cbg_top.csv.
t_cbg <- function() { cb <- A$cbg_top |> head(12)
  ex_tab(cb, "H3_cbg_top", labels = list(cbg = "INA-CBG group", n_claims = "Claims (sample)", total_bil_idr = "Total verified (billion IDR)", mean_cost = "Mean verified per claim (IDR)"),
         digits = list(n_claims = 0, total_bil_idr = 0, mean_cost = 0)) }
# concentration of verified spending among the elderly patients; reads A$pareto; writes H4_pareto.csv.
t_pareto <- function() ex_tab(A$pareto, "H4_pareto", labels = list(top_pct = "Top share of patients by cost (%)", spend_share = "Share of verified spending (%)"), digits = list(spend_share = 1))
# mean verified cost per patient by number of chronic conditions; reads A$cost_by_mm.
t_cost_mm <- function() { d <- A$cost_by_mm |> dplyr::transmute(`Number of chronic conditions` = mm_cat, `Patients (sample)` = n, `Mean cost per patient (IDR)` = mean_cost_pp, `Ever admitted (%)` = pct_inp)
  ex_tab(d, "J3_cost_by_mm", digits = list(`Patients (sample)` = 0, `Mean cost per patient (IDR)` = 0, `Ever admitted (%)` = 1)) }

# ---- RQ7 ---------------------------------------------------------------------------------------------------------------------------------------
# use and cost by membership segment; reads A$equity_segment; writes I2_equity_segment.csv.
t_equity_seg <- function() { eq <- A$equity_segment |> dplyr::select(segmen, pbi, n_pts, served_rate_per1000, mean_visits, pct_inp, mean_cost_pp, mean_ncc)
  ex_tab(eq, "I2_equity_segment", labels = list(segmen = "Membership segment", pbi = "Group", n_pts = "Patients (sample)", served_rate_per1000 = "Patients per 1,000 members", mean_visits = "Mean visits",
         pct_inp = "Ever admitted (%)", mean_cost_pp = "Mean verified cost per patient (IDR)", mean_ncc = "Mean chronic conditions"), digits = list(n_pts = 0, served_rate_per1000 = 0, mean_visits = 1, pct_inp = 1, mean_cost_pp = 0, mean_ncc = 2)) }
# representation index of the elderly patients against all elderly members; reads A$repr_index; writes I3_repr_index.csv.
t_repr <- function() { ri <- A$repr_index |> dplyr::filter(!is.na(repr)) |> dplyr::arrange(dplyr::desc(abs(repr - 1))) |> head(14)
  ex_tab(ri, "I3_repr_index", labels = list(char = "Characteristic", level = "Category", Overall = "Patients (%)", GeneralPop = "All elderly members (%)", repr = "Representation index"), digits = list(Overall = 1, GeneralPop = 1, repr = 2)) }
# the 12 provinces with the lowest served rate; reads DESERTS (R/08_numbers.R); writes J2_deserts.csv.
t_deserts <- function() { d <- DESERTS |> dplyr::transmute(Province = prov_name, Island = island, `Patients (weighted)` = served_wt, `Elderly members (weighted)` = genpop_wt, `Patients per 1,000 members` = rate_per1000, `Ratio to the highest province` = ratio)
  ex_tab(d, "J2_deserts", digits = list(`Patients (weighted)` = 0, `Elderly members (weighted)` = 0, `Patients per 1,000 members` = 0, `Ratio to the highest province` = 1)) }
# Concentration Index of use by membership segment (locked Kakwani method); reads the objects of R/08_numbers.R; writes J4_concentration_index.csv.
t_ci <- function() {
  row <- function(lab, ci) data.frame(Measure = lab, `Concentration Index` = if (is.na(ci$flag)) sprintf("%.3f", ci$CI) else "not valid",
    Note = if (is.na(ci$flag)) sprintf("segment mean = %.3f", ci$mu) else "the outcome is not a proportion (segment mean above 1); see the inverse care law ratio", check.names = FALSE)
  ex_tab(dplyr::bind_rows(row("Visits", ci_visits_j), row("Ever admitted", ci_inp_j), row("Verified hospital cost", ci_cost_j)), "J4_concentration_index") }
# inverse care law ratio by outcome; reads the objects of R/08_numbers.R; writes J4b_icl_ratio.csv.
t_icl <- function() { d <- data.frame(Measure = c("Visits (mean)", "Ever admitted (proportion)", "Verified hospital cost (mean, IDR)"),
  `Ratio, all non-PBI against all PBI` = sprintf("%.2f", c(icl_visits_j$icl_aggregate, icl_inp_j$icl_aggregate, icl_cost_j$icl_aggregate)),
  `Ratio, PBPU against the PBI mean` = sprintf("%.2f", c(icl_visits_j$icl_pbpu, icl_inp_j$icl_pbpu, icl_cost_j$icl_pbpu)), check.names = FALSE)
  ex_tab(d, "J4b_icl_ratio") }
# share ever admitted by membership segment; reads seg_j (R/08_numbers.R); writes J5_ses_gradient.csv.
t_ses <- function() { d <- seg_j |> dplyr::group_by(seg_lab) |> dplyr::summarise(Sample = dplyr::n(), pct_inp_ses = round(100 * sum(w[any_inp]) / sum(w), 1), .groups = "drop") |>
    dplyr::mutate(seg_lab = SEG_TO_EN(seg_lab)) |> dplyr::rename(Segment = seg_lab) |> dplyr::arrange(dplyr::desc(pct_inp_ses))
  ex_tab(d, "J5_ses_gradient", labels = list(pct_inp_ses = "Ever admitted (%, weighted)", Sample = "Patients (sample)"), digits = list(Sample = 0, pct_inp_ses = 1)) }
# arithmetic checks on the tables; reads QA (R/08_numbers.R); writes Q1_validator.csv.
t_qa <- function() ex_tab(QA, "Q1_validator")

# ---- Appendix: old and new values ---------------------------------------------------------------------------------------------------------
# values that changed because the primary diagnosis fields are read (orchestrator decision 2): old and new, one row per value; writes appendix_changes.csv.
t_changes <- function() {
  row <- function(what, o, n, d = 1) data.frame(Indicator = what, `Admission and further diagnoses only` = f(o, d), `All diagnosis fields` = f(n, d), check.names = FALSE, stringsAsFactors = FALSE)
  oc <- old_tab("G3_chronic_prev"); nc <- A$chronic_prev
  r1 <- do.call(rbind, lapply(seq_len(nrow(nc)), function(i) row(paste0("Elderly patients with ", nc$condition[i], " (%)"), oc$pct[match(nc$key[i], oc$key)], nc$pct[i], 1)))
  og <- old_tab("F1_geriatric_prev"); ng <- A$geriatric_prev
  r2 <- do.call(rbind, lapply(seq_len(nrow(ng)), function(i) row(paste0("Elderly patients with ", ng$syndrome[i], " (%)"), og$pct[match(ng$key[i], og$key)], ng$pct[i], 2)))
  om <- old_tab("G1_mm_dist"); nm <- A$mm_dist
  r3 <- do.call(rbind, lapply(seq_len(nrow(nm)), function(i) row(paste0("Elderly patients with ", nm$mm_cat[i], " chronic conditions, weighted (%)"), om$pct[match(nm$mm_cat[i], om$mm_cat)], nm$pct[i], 1)))
  oa <- old_tab("F3_acsc_breakdown"); na <- A$acsc_breakdown
  r4 <- do.call(rbind, lapply(seq_len(nrow(na)), function(i) row(paste0("Inpatient episodes for ", na$condition[i], " (sample)"), oa$n_adm[match(na$key[i], oa$key)], na$n_adm[i], 0)))
  r5 <- rbind(row("Inpatient episodes with principal diagnosis I50 (sample)", old_tab("C4_inp_dx_top")$raw[old_tab("C4_inp_dx_top")$icd3 == "I50"], A$fkrtl_inp_dx_top$raw[A$fkrtl_inp_dx_top$icd3 == "I50"], 0),
              row("Inpatient episodes with principal diagnosis R06 (sample)", old_tab("C4_inp_dx_top")$raw[old_tab("C4_inp_dx_top")$icd3 == "R06"], A$fkrtl_inp_dx_top$raw[A$fkrtl_inp_dx_top$icd3 == "R06"], 0))
  of4 <- old_tab("F4_outcomes"); pv <- function(k) as.numeric(sub("%", "", of4$Value[grepl(k, of4$Indicator, fixed = TRUE)][1]))
  r6 <- rbind(row("Elderly patients with 2 or more chronic conditions, sample (%)", pv("\u22652"), A$polypharmacy_proxy$pct_mm2, 1),
              row("Elderly patients with 3 or more chronic conditions, sample (%)", pv("\u22653"), A$polypharmacy_proxy$pct_mm3, 1))
  omb <- old_tab("G2_mm_by_band"); nmb <- A$mm_by_band
  r7 <- do.call(rbind, lapply(seq_len(nrow(nmb)), function(i) row(paste0("Patients aged ", as.character(nmb$grp[i]), " with 2 or more chronic conditions, sample (%)"), omb$pct_mm2[match(as.character(nmb$grp[i]), omb$grp)], nmb$pct_mm2[i], 1)))
  oe <- old_tab("I2_equity_segment"); ne <- A$equity_segment
  r8 <- do.call(rbind, lapply(seq_len(nrow(ne)), function(i) row(paste0("Mean number of chronic conditions, ", ne$segmen[i]), oe$mean_ncc[match(ne$segmen[i], oe$segmen)], ne$mean_ncc[i], 2)))
  d <- rbind(r1, r2, r3, r4, r5, r6, r7, r8)
  wcsv(d, "appendix_changes")
  knitr::kable(d, format = "pipe", align = c("l", "r", "r"), row.names = FALSE) }
