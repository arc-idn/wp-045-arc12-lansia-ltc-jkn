# Step 8. Derived objects (the equity block, the stable subcohort, the cost slope) and every number quoted in the text, registered once.
# Reads the objects of R/05_objects.R (list A and the patient table pt) and R/arc_equity.R; writes nothing by itself (the register is
# written to outputs/_numbers.csv at the end of the render). A number of the text that comes from outside the data (a cited study) is
# registered here with its source on the same line.

source("R/arc_equity.R")                       # the locked equity method (Concentration Index and inverse care law ratio)
n0 <- function(k, v) num(k, v, f(v, 0))                 # integer with thousands separators
n1 <- function(k, v, d = 1) num(k, v, f(v, d))          # fixed decimals
np <- function(k, v, d = 1) num(k, v, pct(v, d))        # per cent (v already in per cent)
nM <- function(k, v, d = 1) num(k, v, f(v / 1e6, d))    # millions
nT <- function(k, v, d = 1) num(k, v, f(v / 1e12, d))   # trillions of rupiah from rupiah
nB <- function(k, v, d = 1) num(k, v, f(v, d))          # billions (already in billions)
SEG_TO_EN <- function(x) SEG_EN[match(x, SEG_LAB)]      # Indonesian official segment names of the equity code to English

# ---- the equity block and the stable subcohort (earlier Pillar J), on the elderly patients ---------------------------------------------------------
Lj <- pt |> dplyr::filter(lansia == TRUE)
d_ci_j <- function(v) Lj |> dplyr::mutate(y = as.numeric(v)) |> dplyr::filter(!is.na(y)) |>
  dplyr::group_by(seg = seg_lab) |> dplyr::summarise(f = sum(w), mu = sum(w * y) / sum(w), .groups = "drop")
d_visits_j <- d_ci_j(Lj$visits_total); d_inp_j <- d_ci_j(as.numeric(Lj$any_inp)); d_cost_j <- d_ci_j(Lj$total_cost)
ci_visits_j <- arc_ci(d_visits_j$seg, d_visits_j$f, d_visits_j$mu, index = "kakwani")
ci_inp_j    <- arc_ci(d_inp_j$seg, d_inp_j$f, d_inp_j$mu, index = "kakwani")
ci_cost_j   <- arc_ci(d_cost_j$seg, d_cost_j$f, d_cost_j$mu, index = "kakwani")
icl_visits_j <- arc_icl(d_visits_j$seg, d_visits_j$f, d_visits_j$mu)
icl_inp_j    <- arc_icl(d_inp_j$seg, d_inp_j$f, d_inp_j$mu)
icl_cost_j   <- arc_icl(d_cost_j$seg, d_cost_j$f, d_cost_j$mu)
g3slope <- unname(coef(lm(mean_cost_pp ~ as.numeric(as.character(gsub("\\+", "", mm_cat))), A$cost_by_mm))[2])   # extra cost per condition
a5row <- function(d) { pc <- function(fl) round(100 * sum(d$w[d[[fl]] == TRUE | d[[fl]] == 1], na.rm = TRUE) / sum(d$w), 1)
  data.frame(n = nrow(d), any_inp = pc("any_inp"), ht = pc("ht"), dm = pc("dm"), ihd = pc("ihd"), stroke = pc("stroke"), g_dementia = pc("g_dementia"), g_frailty = pc("g_frailty")) }
A5 <- dplyr::bind_rows(cbind(cohort = "All patients", a5row(Lj)),
        cbind(cohort = "Stable subcohort (2019-2022)", a5row(Lj |> dplyr::filter(first_yr <= 2019 & last_yr >= 2022))))
seg_j <- Lj |> dplyr::filter(seg_lab %in% ARC_SEG_RANK)
SES_J <- seg_j |> dplyr::group_by(seg_lab) |> dplyr::summarise(pct_inp = 100 * sum(w[any_inp]) / sum(w), .groups = "drop") |>
  dplyr::mutate(seg_lab = forcats::fct_reorder(SEG_TO_EN(seg_lab), pct_inp))
tbj <- table(seg_j$seg_lab, seg_j$any_inp); chj <- suppressWarnings(chisq.test(tbj, correct = FALSE))
cvj <- sqrt(as.numeric(chj$statistic) / (sum(tbj) * (min(dim(tbj)) - 1)))
DESERTS <- A$served_rate_prov |> dplyr::filter(!is.na(prov_name), !is.na(rate_per1000)) |>
  dplyr::mutate(ratio = max(rate_per1000) / rate_per1000) |> dplyr::arrange(rate_per1000) |> head(12)
# the arithmetic checks on the tables (earlier validator Q2)
sraw_j <- sum(A$strata_patient$raw); cohN_j <- A$cohort_flow$analytic_cohort_45plus
wge_j <- as.integer(all(A$strata_patient$weighted >= A$strata_patient$raw))
t1o_j <- A$table1; t1o_j$Overall <- suppressWarnings(as.numeric(t1o_j$Overall))
t1sum_j <- round(min((t1o_j |> dplyr::group_by(char) |> dplyr::summarise(s = sum(Overall, na.rm = TRUE), .groups = "drop"))$s), 1)
coh_l <- A$cohort_flow$analytic_cohort_lansia; inp_j <- A$cohort_flow$inpatient_pts
comp_ok <- as.integer(all(A$acsc_overall$pct_acsc >= 0 & A$acsc_overall$pct_acsc <= 100))
QA <- data.frame(
  Check = c("Patients of the age groups add up to the cohort", "Weighted patients are at least the sample patients", "Characteristics of the elderly patients add up to 100% in each block",
            "Cohort patients are at least the patients with an admission", "Share of admissions for avoidable conditions lies between 0 and 100"),
  Observed = c(as.character(sraw_j), as.character(wge_j), sprintf("%.1f", t1sum_j), as.character(coh_l), as.character(comp_ok)),
  Expected = c(as.character(cohN_j), "1", "100", as.character(inp_j), "1"),
  Status = c(ifelse(sraw_j == cohN_j, "OK", "FLAG"), ifelse(wge_j == 1, "OK", "FLAG"), ifelse(abs(t1sum_j - 100) < 1.5, "OK", "FLAG"),
             ifelse(coh_l >= inp_j, "OK", "FLAG"), ifelse(comp_ok == 1, "OK", "FLAG")), check.names = FALSE)

# ---- helpers to read the tables ------------------------------------------------------------------------------------------------------------------
yrv  <- function(d, yr, col) d[[col]][d$yr == yr]
bnd  <- function(d, g, col, key = "grp") d[[col]][as.character(d[[key]]) == g]
cf <- A$cohort_flow; sp <- A$strata_patient; yl <- A$prev_year_lansia; yt <- A$prev_year_total; pyb <- A$prev_year
ccp <- function(k) A$chronic_prev$pct[A$chronic_prev$key == k]
gsp <- function(k) A$geriatric_prev$pct[A$geriatric_prev$key == k]
gsb <- function(k, g) A$geriatric_by_band$pct[A$geriatric_by_band$key == k & as.character(A$geriatric_by_band$grp) == g]
B1 <- ABAND_LAB[1]; B2 <- ABAND_LAB[2]; B3 <- ABAND_LAB[3]; B4 <- ABAND_LAB[4]
t1v <- function(ch, lv, col) A$table1[[col]][A$table1$char == ch & A$table1$level == lv]
riv <- function(ch, lv) A$repr_index$repr[A$repr_index$char == ch & A$repr_index$level == lv]
ent <- function(d, key, col = "pct") d[[col]][startsWith(as.character(d$entry), key)]

# ---- the cohort and the sample --------------------------------------------------------------------------------------------------------------------
n0("n_member45", cf$member_45plus_latest_def); n0("n_cohort", cf$analytic_cohort_45plus); n0("n_el", cf$analytic_cohort_lansia)
n0("n_fktp_pts", cf$fktp_pts); n0("n_fkrtl_pts", cf$fkrtl_pts); n0("n_inp_pts", cf$inpatient_pts)
n0("n_gp_raw", A$genpop_lansia_n$raw); nM("n_gp_wt", A$genpop_lansia_n$wt)
nM("w_el", A$table1_n$wt[A$table1_n$kolom == "Overall (Lansia)"]); np("share_el_of_gp", 100 * A$table1_n$wt[A$table1_n$kolom == "Overall (Lansia)"] / A$genpop_lansia_n$wt)
np("pct_pre", bnd(sp, B1, "pct_w")); np("pct_young", bnd(sp, B2, "pct_w")); np("pct_mid", bnd(sp, B3, "pct_w")); np("pct_old", bnd(sp, B4, "pct_w"))
nM("w_pre", bnd(sp, B1, "weighted")); nM("w_all45", sum(sp$weighted))
n0("n_fktp_only", A$coverage$raw[A$coverage$grpc == "FKTP only"])

# ---- RQ1: size, trend and profile ----------------------------------------------------------------------------------------------------------------------
nM("el15", yrv(yl, 2015, "wt_pts")); nM("el19", yrv(yl, 2019, "wt_pts")); nM("el20", yrv(yl, 2020, "wt_pts")); nM("el21", yrv(yl, 2021, "wt_pts"))
nM("el22", yrv(yl, 2022, "wt_pts")); nM("el24", yrv(yl, 2024, "wt_pts")); n0("el15_raw", yrv(yl, 2015, "raw_pts")); n0("el24_raw", yrv(yl, 2024, "raw_pts"))
n1("el_fold", yrv(yl, 2024, "wt_pts") / yrv(yl, 2015, "wt_pts")); n1("el_fold_raw", yrv(yl, 2024, "raw_pts") / yrv(yl, 2015, "raw_pts"))
np("dip20", 100 * (1 - yrv(yl, 2020, "wt_pts") / yrv(yl, 2019, "wt_pts"))); np("dip21", 100 * (1 - yrv(yl, 2021, "wt_pts") / yrv(yl, 2019, "wt_pts")))
n1("rec22", yrv(yl, 2022, "wt_pts") / yrv(yl, 2019, "wt_pts"), 2)
nM("el16", yrv(yl, 2016, "wt_pts")); nM("el17", yrv(yl, 2017, "wt_pts")); n1("jump17", yrv(yl, 2017, "wt_pts") / yrv(yl, 2016, "wt_pts"), 2)
nM("all15", yrv(yt, 2015, "wt_pts")); nM("all24", yrv(yt, 2024, "wt_pts")); n1("all_fold", yrv(yt, 2024, "wt_pts") / yrv(yt, 2015, "wt_pts"))
np("el_share24", 100 * yrv(yl, 2024, "wt_pts") / yrv(yt, 2024, "wt_pts")); np("el_share15", 100 * yrv(yl, 2015, "wt_pts") / yrv(yt, 2015, "wt_pts"))
np("fem_el", t1v("Sex", "Female", "Overall")); np("fem_gp", t1v("Sex", "Female", "GeneralPop"))
fem80 <- with(A$pyramid[A$pyramid$ageband %in% c("80-84", "85-89", "90+"), ], sum(wt[sex == 2]) / sum(wt)) * 100; np("fem_80", fem80)
fem60 <- with(A$pyramid[A$pyramid$ageband %in% c("60-64", "65-69"), ], sum(wt[sex == 2]) / sum(wt)) * 100; np("fem_6069", fem60)
np("y_el", t1v("Age group", B2, "Overall")); np("m_el", t1v("Age group", B3, "Overall")); np("o_el", t1v("Age group", B4, "Overall"))
np("y_gp", t1v("Age group", B2, "GeneralPop")); np("m_gp", t1v("Age group", B3, "GeneralPop")); np("o_gp", t1v("Age group", B4, "GeneralPop"))
n1("ri_old", riv("Age group", B4), 2)
gi <- A$geo_island; gipct <- function(i) gi$pct[gi$island == i]
np("java_el", gipct("Jawa")); np("sum_el", gipct("Sumatera")); np("sul_el", gipct("Sulawesi")); np("mp_el", gipct("Maluku-Papua"))
np("java_gp", t1v("Island", "Jawa", "GeneralPop")); np("mp_gp", t1v("Island", "Maluku-Papua", "GeneralPop")); n1("ri_mp", riv("Island", "Maluku-Papua"), 2)
gpv <- A$geo_prov; np("jatim", gpv$pct[gpv$prov_name == "Jawa Timur"]); np("jateng", gpv$pct[gpv$prov_name == "Jawa Tengah"]); np("jabar", gpv$pct[gpv$prov_name == "Jawa Barat"])
np("top3_prov", sum(gpv$pct[gpv$prov_name %in% c("Jawa Timur", "Jawa Tengah", "Jawa Barat")]))
np("pbi_apbn_el", t1v("Membership segment", "PBI APBN", "Overall")); np("pbi_apbd_el", t1v("Membership segment", "PBI APBD", "Overall"))
np("pbpu_el", t1v("Membership segment", "PBPU (self-paying)", "Overall")); np("nw_el", t1v("Membership segment", "Non-worker", "Overall")); np("ppu_el", t1v("Membership segment", "PPU (salaried)", "Overall"))
np("pbi_apbn_gp", t1v("Membership segment", "PBI APBN", "GeneralPop")); np("pbi_apbd_gp", t1v("Membership segment", "PBI APBD", "GeneralPop"))
np("pbpu_gp", t1v("Membership segment", "PBPU (self-paying)", "GeneralPop")); np("ppu_gp", t1v("Membership segment", "PPU (salaried)", "GeneralPop"))
np("pbi_el", t1v("Membership segment", "PBI APBN", "Overall") + t1v("Membership segment", "PBI APBD", "Overall"))
np("pbi_gp", t1v("Membership segment", "PBI APBN", "GeneralPop") + t1v("Membership segment", "PBI APBD", "GeneralPop"))
np("c3_el", t1v("Ward class", "Class III", "Overall")); np("c3_fktp", t1v("Ward class", "Class III", "FKTP")); np("c3_fkrtl", t1v("Ward class", "Class III", "FKRTL"))
np("pbi_fktp", t1v("Membership segment", "PBI APBN", "FKTP") + t1v("Membership segment", "PBI APBD", "FKTP"))
np("pbi_fkrtl", t1v("Membership segment", "PBI APBN", "FKRTL") + t1v("Membership segment", "PBI APBD", "FKRTL"))
n0("n_stable", A5$n[2]); np("st_inp", A5$any_inp[2]); np("al_inp", A5$any_inp[1]); np("st_ht", A5$ht[2]); np("al_ht", A5$ht[1]); np("st_dm", A5$dm[2]); np("al_dm", A5$dm[1])
np("st_ihd", A5$ihd[2]); np("al_ihd", A5$ihd[1]); np("st_stroke", A5$stroke[2]); np("al_stroke", A5$stroke[1]); np("st_dem", A5$g_dementia[2]); np("al_dem", A5$g_dementia[1])
np("st_frail", A5$g_frailty[2]); np("al_frail", A5$g_frailty[1], 1)

# ---- RQ2: pathway ----------------------------------------------------------------------------------------------------------------------------------------
eo <- A$entry_overall
np("e_fktp", ent(eo, "1")); np("e_out", ent(eo, "2")); np("e_inp", ent(eo, "3")); n0("e_n", sum(eo$raw))
eb <- A$entry_band; ebv <- function(g, k) eb$pct[as.character(eb$grp) == g & startsWith(as.character(eb$entry), k)]
np("eb2_inp", ebv(B2, "3")); np("eb3_inp", ebv(B3, "3")); np("eb4_inp", ebv(B4, "3")); np("eb4_fktp", ebv(B4, "1")); np("eb2_fktp", ebv(B2, "1"))
es <- A$entry_segment; esv <- function(p, k) es$pct[es$pbi == p & startsWith(as.character(es$entry), k)]
np("es_pbi_fktp", esv("PBI (subsidised)", "1")); np("es_non_fktp", esv("Non-PBI", "1")); np("es_pbi_inp", esv("PBI (subsidised)", "3")); np("es_non_inp", esv("Non-PBI", "3"))
np("es_pbi_out", esv("PBI (subsidised)", "2")); np("es_non_out", esv("Non-PBI", "2"))
ey <- A$entry_year; eyv <- function(y, k) ey$pct[ey$yr == y & startsWith(as.character(ey$entry), k)]
np("ey15_fktp", eyv(2015, "1")); np("ey16_fktp", eyv(2016, "1")); np("ey17_fktp", eyv(2017, "1")); np("ey24_fktp", eyv(2024, "1")); np("ey15_inp", eyv(2015, "3")); np("ey17_inp", eyv(2017, "3")); np("ey24_inp", eyv(2024, "3"))
ec <- A$entry_fkrtl_class; ecv <- function(k) ec$pct[startsWith(ec$kelas_rs, k)]
np("ec_c", ecv("Class C")); np("ec_b", ecv("Class B")); np("ec_d", ecv("Class D")); np("ec_a", ecv("Class A")); n0("ec_n", sum(ec$raw))
cv <- A$coverage; cvv <- function(k, col = "pct") cv[[col]][cv$grpc == k]
np("cov_both", cvv("FKTP + FKRTL")); np("cov_fktp", cvv("FKTP only")); np("cov_fkrtl", cvv("FKRTL only")); nM("cov_both_w", cvv("FKTP + FKRTL", "wt")); nM("cov_fktp_w", cvv("FKTP only", "wt"))
pr <- A$prolanis_fktp; n0("prol_ht", pr$ht_pts); n0("prol_dm", pr$dm_pts); n0("prol_tot", pr$tot_fktp_pts); np("prol_ht_sh", 100 * pr$ht_pts / pr$tot_fktp_pts); np("prol_dm_sh", 100 * pr$dm_pts / pr$tot_fktp_pts)
uy <- A$util_year; uyv <- function(l, y) uy$wt_visits[uy$lvl == l & uy$yr == y]
nM("v_fktp16", uyv("fktp", 2016)); nM("v_fktp17", uyv("fktp", 2017)); n1("v_fktp_jump17", uyv("fktp", 2017) / uyv("fktp", 2016), 1)
nM("v_fktp15", uyv("fktp", 2015)); nM("v_fktp24", uyv("fktp", 2024)); n1("v_fktp_fold", uyv("fktp", 2024) / uyv("fktp", 2015))
nM("v_out15", uyv("fkrtl_out", 2015)); nM("v_out24", uyv("fkrtl_out", 2024)); n1("v_out_fold", uyv("fkrtl_out", 2024) / uyv("fkrtl_out", 2015))
nM("v_inp15", uyv("fkrtl_inp", 2015)); nM("v_inp24", uyv("fkrtl_inp", 2024)); n1("v_inp_fold", uyv("fkrtl_inp", 2024) / uyv("fkrtl_inp", 2015))
np("v_out_dip", 100 * (1 - uyv("fkrtl_out", 2020) / uyv("fkrtl_out", 2019))); np("v_inp_dip", 100 * (1 - uyv("fkrtl_inp", 2020) / uyv("fkrtl_inp", 2019))); np("v_fktp_dip", 100 * (1 - uyv("fktp", 2020) / uyv("fktp", 2019)))
fd <- A$fktp_dx_top |> dplyr::filter(icd3 != "" & !is.na(icd3) & nchar(icd3) == 3); n0("fd1_n", fd$raw[1]); n0("fd2_n", fd$raw[2]); n0("fd3_n", fd$raw[3]); n0("fd4_n", fd$raw[4])
n0("fd_empty", A$fktp_dx_top$raw[A$fktp_dx_top$icd3 == ""])
rr <- A$referral_rate_year; rrv <- function(y) rr$pct_via_fktp[rr$yr == y]
np("rr17", rrv(2017)); np("rr18", rrv(2018)); np("rr19", rrv(2019)); np("rr20", rrv(2020)); np("rr24", rrv(2024)); np("rr15", rrv(2015))
rt <- A$referrer_type; np("rt_hosp", rt$pct[rt$perujuk == "Hospital"][1]); np("rt_pusk", rt$pct[rt$perujuk == "Puskesmas (health centre)"]); np("rt_gp", rt$pct[rt$perujuk == "General practitioner"])
np("rt_clin", rt$pct[rt$perujuk == "Primary clinic"]); n0("rt_n", sum(rt$raw))
rg <- A$referral_geo; np("rg_same", 100 * rg$same_kab / rg$tot); np("rg_cross", 100 * rg$cross_kab / rg$tot); np("rg_prov", 100 * rg$cross_prov / rg$tot); n0("rg_n", rg$tot)
mg <- A$mf_geo; n0("mf_n", mg$tot); np("mf_prov", mg$same_prov); np("mf_kab", mg$same_kab)

# ---- RQ3: hospital care ----------------------------------------------------------------------------------------------------------------------------------
lb <- A$los_band; lbv <- function(g, col) lb[[col]][as.character(lb$grp) == g]
n0("los_med1", lbv(B1, "median_los")); n0("los_med2", lbv(B2, "median_los")); n0("los_med4", lbv(B4, "median_los")); n1("los_mean2", lbv(B2, "mean_los")); n1("los_mean4", lbv(B4, "mean_los"))
n0("los_q1", lbv(B2, "q1")); n0("los_q3", lbv(B2, "q3")); n0("los_n", sum(lb$n_inp))
sv <- A$severity; svp <- function(k) 100 * sv$wt[startsWith(sv$severity, k)] / sum(sv$wt)
np("sev_mild", svp("2")); np("sev_mod", svp("3")); np("sev_sev", svp("4")); n0("sev_n", sum(sv$raw)); nM("sev_w", sum(sv$wt))
idx <- A$fkrtl_inp_dx_top |> dplyr::filter(icd3 != "" & !is.na(icd3) & nchar(icd3) == 3); n0("id1_n", idx$raw[1]); n0("id2_n", idx$raw[2]); n0("id3_n", idx$raw[3])
odx <- A$fkrtl_out_dx_top |> dplyr::filter(icd3 != "" & !is.na(icd3) & nchar(icd3) == 3); n0("od1_n", odx$raw[1]); n0("od2_n", odx$raw[2]); n0("od3_n", odx$raw[3])

# ---- RQ4: geriatric syndromes and outcomes ----------------------------------------------------------------------------------------------------------------
np("g_cat", gsp("cataract"), 1); np("g_astroke", gsp("stroke_acute")); np("g_pneu", gsp("pneumonia")); np("g_uti", gsp("uti")); np("g_sseq", gsp("stroke_seq"))
np("g_frac", gsp("frac_fragility")); np("g_glau", gsp("glaucoma")); np("g_hear", gsp("hearing")); np("g_hip", gsp("fall_hipfx")); np("g_dem", gsp("dementia"), 2)
np("g_frail", gsp("frailty"), 2); np("g_delir", gsp("delirium"), 2); np("g_incont", gsp("incontinence"), 2); np("g_pu", gsp("pressure_ulcer"), 2); np("g_malnut", gsp("malnutrition"), 2)
np("gb_frail1", gsb("frailty", B1), 2); np("gb_frail4", gsb("frailty", B4), 2); np("gb_dem1", gsb("dementia", B1), 2); np("gb_dem4", gsb("dementia", B4), 2)
np("gb_hip1", gsb("fall_hipfx", B1), 2); np("gb_hip4", gsb("fall_hipfx", B4), 2); np("gb_cat3", gsb("cataract", B3), 1); np("gb_cat4", gsb("cataract", B4), 1); np("gb_ast3", gsb("stroke_acute", B3), 1); np("gb_ast4", gsb("stroke_acute", B4), 1)
np("gb_pneu1", gsb("pneumonia", B1), 1); np("gb_pneu4", gsb("pneumonia", B4), 1); np("gb_pu4", gsb("pressure_ulcer", B4), 2)
ao <- A$acsc_overall; n0("acsc_n", ao$n_acsc); n0("acsc_adm", ao$n_adm); np("acsc_pct", ao$pct_acsc); ab <- A$acsc_breakdown
n0("acsc_dm", ab$n_adm[ab$key == "dm_comp"]); n0("acsc_chf", ab$n_adm[ab$key == "chf"]); n0("acsc_htn", ab$n_adm[ab$key == "htn"]); n0("acsc_pneu", ab$n_adm[ab$key == "pneumonia_bact"]); n0("acsc_copd", ab$n_adm[ab$key == "copd"])
np("acsc_dm_sh", 100 * ab$n_adm[ab$key == "dm_comp"] / ao$n_acsc); np("acsc_top3", 100 * sum(ab$n_adm[ab$key %in% c("dm_comp", "chf", "htn")]) / ao$n_acsc)
rd <- A$readmit; np("rd30", rd$readmit30_pct); np("rd90", rd$readmit90_pct); n0("rd_n", rd$n_disc)
mo <- A$mort_overall; n0("mort_n", mo$deaths_pstv18); np("mort_pct", mo$crude_pct); eol <- A$eol; n1("eol_adm", eol$mean_adm_death_yr, 2); n1("eol_cost", eol$mean_cost_death_yr / 1e6, 1)
po <- A$polypharmacy_proxy; np("mm2_el", po$pct_mm2); np("mm3_el", po$pct_mm3)
# cited figures from outside the data, each with its source on the same line
np("ext_jencks30", 19.6); np("ext_jencks90", 34.0)                      # Jencks 2009 (Medicare, 2003-2004): rehospitalised within 30 and 90 days
np("ext_prince_lo", 5, 0); np("ext_prince_hi", 7, 0)                    # Prince 2013: age-standardised dementia prevalence at 60 years or more, 5% to 7% in most world regions
np("ext_moy_visits", 42, 0); np("ext_moy_adm", 28, 0); np("ext_moy_all", 37, 0)   # Moynihan 2021: median reductions of visits, admissions and services in the first pandemic period
n0("ext_marta_n", 1558); n0("ext_moy_n", 81); n1("ext_barnett_n", 1.75, 2)    # Marta 2026: adults in the sample; Moynihan 2021: studies included; Barnett 2012: people in millions
np("ext_ram_out", 39, 0); np("ext_ram_inp", 28, 0); np("ext_ram_pri", 34, 0)       # Ramadani 2024: Indonesian NHI sample, fall in outpatient, inpatient and primary care visits
n1("ext_solikha", 180.9, 1)                                             # Solikha 2026: potentially preventable hospitalisations per 10,000 JKN enrolees in 2023
np("ext_wammes10", 68, 0); np("ext_wammes5", 55, 0); np("ext_wammes1", 24, 0)      # Wammes 2018: share of costs of the top 10%, 5% and 1% of patients
np("ext_marta_lo", 1.9, 1); np("ext_marta_mid", 16.6, 1); np("ext_marta_hi", 71.3, 1)  # Marta 2026: older adults with long-term care needs, strictest, recommended and broadest definition
np("ext_hand", 14.7, 1)                                                 # Handajani 2024: prevalence of frailty (Fried criteria) among older adults in Jakarta
np("ext_barnett", 23.2, 1)                                              # Barnett 2012: multimorbidity prevalence among all patients in Scotland

# ---- RQ5: multimorbidity -------------------------------------------------------------------------------------------------------------------------------------
md <- A$mm_dist; mdv <- function(k) md$pct[md$mm_cat == k]
np("mm0", mdv("0")); np("mm1", mdv("1")); np("mm2c", mdv("2")); np("mm3c", mdv("3")); np("mm4c", mdv("4+")); np("mm_ge2", sum(md$pct[md$mm_cat %in% c("2", "3", "4+")])); np("mm_ge3", sum(md$pct[md$mm_cat %in% c("3", "4+")]))
mbb <- A$mm_by_band; mbv <- function(g, col) mbb[[col]][as.character(mbb$grp) == g]
np("mmb1", mbv(B1, "pct_mm2")); np("mmb2", mbv(B2, "pct_mm2")); np("mmb3", mbv(B3, "pct_mm2")); np("mmb4", mbv(B4, "pct_mm2")); n1("mmn1", mbv(B1, "mean_ncc"), 2); n1("mmn3", mbv(B3, "mean_ncc"), 2); n1("mmn4", mbv(B4, "mean_ncc"), 2)
np("mm3b1", mbv(B1, "pct_mm3")); np("mm3b3", mbv(B3, "pct_mm3"))
np("c_ht", ccp("ht")); np("c_dm", ccp("dm")); np("c_copd", ccp("copd")); np("c_oa", ccp("oa")); np("c_stroke", ccp("stroke")); np("c_ihd", ccp("ihd")); np("c_hf", ccp("hf"))
np("c_anemia", ccp("anemia")); np("c_ckd", ccp("ckd")); np("c_cancer", ccp("cancer")); np("c_liver", ccp("liver")); np("c_thyroid", ccp("thyroid")); np("c_dem", ccp("dementia")); np("c_dep", ccp("depress"))
dy <- A$mm_dyads; n0("dy1_n", dy$n_pts[1]); nM("dy1_w", dy$wt_pts[1]); n0("dy2_n", dy$n_pts[2]); n0("dy3_n", dy$n_pts[3]); n0("dy7_n", dy$n_pts[7])
n0("noinfo_pts", sum(is.na(pt$ht))); n0("old_noinfo", 13761)   # editions 1 to 3 (admission diagnosis only): patients with no diagnosis information at all, from the folder README of edition 3
np("noinfo_el", 100 * sum(is.na(Lj$ht)) / nrow(Lj)); n0("noinfo_el_n", sum(is.na(Lj$ht)))

# ---- RQ6: cost -----------------------------------------------------------------------------------------------------------------------------------------------
cy <- A$cost_year; cyv <- function(y, col = "total_bil_idr") cy[[col]][cy$yr == y]
nT("cost15", cyv(2015) * 1e9); nT("cost16", cyv(2016) * 1e9); nT("cost19", cyv(2019) * 1e9); nT("cost20", cyv(2020) * 1e9); nT("cost24", cyv(2024) * 1e9); nT("cost_sum", sum(cy$total_bil_idr) * 1e9)
n1("cost_fold", cyv(2024) / cyv(2015)); n0("claims15", cyv(2015, "n_claims")); n0("claims24", cyv(2024, "n_claims")); n1("claims_fold", cyv(2024, "n_claims") / cyv(2015, "n_claims"))
n1("mean15", cyv(2015, "mean_cost") / 1e6, 2); n1("mean24", cyv(2024, "mean_cost") / 1e6, 2); n1("mean19", cyv(2019, "mean_cost") / 1e6, 2)
n0("med15", cyv(2015, "median_cost") / 1000); n0("med24", cyv(2024, "median_cost") / 1000)
np("cost_jump23", 100 * (cyv(2023) / cyv(2022) - 1)); nT("cost22", cyv(2022) * 1e9); nT("cost23", cyv(2023) * 1e9); np("cost_dip20", 100 * (1 - cyv(2020) / cyv(2019)))
nT("cost_pt_total", A$cost_total_bil_lansia * 1e9); np("cost_gap", 100 * (A$cost_total_bil_lansia / sum(cy$total_bil_idr) - 1))
cpb <- A$cost_percapita_band; cpv <- function(g, col) cpb[[col]][as.character(cpb$grp) == g]
n1("cp1", cpv(B1, "mean_cost_pp") / 1e6); n1("cp2", cpv(B2, "mean_cost_pp") / 1e6); n1("cp3", cpv(B3, "mean_cost_pp") / 1e6); n1("cp4", cpv(B4, "mean_cost_pp") / 1e6)
nT("cp_tot_el", sum(cpb$tot_cost_bil[2:4]) * 1e9); nT("cp_tot_all", sum(cpb$tot_cost_bil) * 1e9)
np("cp_el_share", 100 * sum(cpb$tot_cost_bil[2:4]) / sum(cpb$tot_cost_bil))
pa <- A$pareto; np("par1", pa$spend_share[pa$top_pct == 1]); np("par5", pa$spend_share[pa$top_pct == 5]); np("par10", pa$spend_share[pa$top_pct == 10]); np("par20", pa$spend_share[pa$top_pct == 20])
cb <- A$cbg_top; n0("cb1_n", cb$n_claims[1]); n0("cb3_n", cb$n_claims[3]); nT("cb3_cost", cb$total_bil_idr[3] * 1e9); n1("cb3_mean", cb$mean_cost[3] / 1e6, 2); n0("cb12_n", cb$n_claims[12]); nT("cb12_cost", cb$total_bil_idr[12] * 1e9)
n1("cb12_mean", cb$mean_cost[12] / 1e6, 1); nT("cb1_cost", cb$total_bil_idr[1] * 1e9)
cm <- A$cost_by_mm; cmv <- function(k, col = "mean_cost_pp") cm[[col]][cm$mm_cat == k]
n1("cm0", cmv("0") / 1e6); n1("cm1", cmv("1") / 1e6); n1("cm2", cmv("2") / 1e6); n1("cm3", cmv("3") / 1e6); n1("cm4", cmv("4+") / 1e6); n1("cm_ratio", cmv("4+") / cmv("0")); n1("g3slope", g3slope / 1e6, 1)
np("cm_inp0", cmv("0", "pct_inp")); np("cm_inp4", cmv("4+", "pct_inp"))

# ---- RQ7: equity ------------------------------------------------------------------------------------------------------------------------------------------------
sr <- A$served_rate_prov; srn <- sr[!is.na(sr$prov_name) & sr$prov_name != "Unknown", ]
srv <- function(p) sr$rate_per1000[sr$prov_name == p]
n0("sr_yog", srv("DI Yogyakarta")); n0("sr_bali", srv("Bali")); n0("sr_dki", srv("DKI Jakarta")); n0("sr_papua", srv("Papua")); n0("sr_pbarat", srv("Papua Barat")); n0("sr_maluku", srv("Maluku")); n0("sr_unk", srv("Unknown"))
n0("sr_ntt", srv("Nusa Tenggara Timur")); n0("sr_kalteng", srv("Kalimantan Tengah")); n0("sr_jateng", srv("Jawa Tengah")); n0("sr_jabar", srv("Jawa Barat")); n1("sr_ratio", max(srn$rate_per1000) / min(srn$rate_per1000), 1)
n0("sr_median", median(srn$rate_per1000)); n0("sr_nprov", nrow(srn)); n0("sr_above500", sum(srn$rate_per1000 >= 500)); n0("sr_below400", sum(srn$rate_per1000 < 400))
nM("sr_unk_w", sr$genpop_wt[sr$prov_name == "Unknown"], 2)
eq <- A$equity_segment; eqv <- function(s, col) eq[[col]][eq$segmen == s]
n0("eq_pbpu", eqv("PBPU (self-paying)", "served_rate_per1000")); n0("eq_apbn", eqv("PBI APBN", "served_rate_per1000")); n0("eq_nw", eqv("Non-worker", "served_rate_per1000"))
n0("eq_apbd", eqv("PBI APBD", "served_rate_per1000")); n0("eq_ppu", eqv("PPU (salaried)", "served_rate_per1000"))
n1("ev_apbn", eqv("PBI APBN", "mean_visits")); n1("ev_apbd", eqv("PBI APBD", "mean_visits")); n1("ev_pbpu", eqv("PBPU (self-paying)", "mean_visits")); n1("ev_nw", eqv("Non-worker", "mean_visits")); n1("ev_ppu", eqv("PPU (salaried)", "mean_visits"))
np("ei_apbn", eqv("PBI APBN", "pct_inp")); np("ei_apbd", eqv("PBI APBD", "pct_inp")); np("ei_pbpu", eqv("PBPU (self-paying)", "pct_inp")); np("ei_nw", eqv("Non-worker", "pct_inp")); np("ei_ppu", eqv("PPU (salaried)", "pct_inp"))
n1("ec_apbn", eqv("PBI APBN", "mean_cost_pp") / 1e6); n1("ec_apbd", eqv("PBI APBD", "mean_cost_pp") / 1e6); n1("ec_pbpu", eqv("PBPU (self-paying)", "mean_cost_pp") / 1e6); n1("ec_nw", eqv("Non-worker", "mean_cost_pp") / 1e6); n1("ec_ppu", eqv("PPU (salaried)", "mean_cost_pp") / 1e6)
n1("en_apbn", eqv("PBI APBN", "mean_ncc"), 2); n1("en_nw", eqv("Non-worker", "mean_ncc"), 2); n1("en_pbpu", eqv("PBPU (self-paying)", "mean_ncc"), 2)
n1("des_ratio", max(DESERTS$ratio), 1); n0("des_n", nrow(DESERTS))
n1("ci_inp", ci_inp_j$CI, 3); n1("icl_inp", icl_inp_j$icl_aggregate, 2); n1("icl_inp_pbpu", icl_inp_j$icl_pbpu, 2)
n1("icl_vis", icl_visits_j$icl_aggregate, 2); n1("icl_cost", icl_cost_j$icl_aggregate, 2); n1("icl_vis_pbpu", icl_visits_j$icl_pbpu, 2); n1("icl_cost_pbpu", icl_cost_j$icl_pbpu, 2)
n0("chi", as.numeric(chj$statistic)); n1("cramer", cvj, 3)
n0("qa_ok", sum(QA$Status == "OK")); n0("qa_n", nrow(QA))
np("ses_hi", max(SES_J$pct_inp)); np("ses_lo", min(SES_J$pct_inp))

# ---- values of the earlier edition (8 November 2026), read from data/frozen/edition_2026-11-08/ for the old-to-new statements -------------
o_c <- old_tab("G3_chronic_prev"); oc_v <- function(k) o_c$pct[o_c$key == k]
np("o_ht", oc_v("ht")); np("o_dm", oc_v("dm")); np("o_ihd", oc_v("ihd")); np("o_hf", oc_v("hf")); np("o_stroke", oc_v("stroke")); np("o_copd", oc_v("copd"))
o_f4 <- old_tab("F4_outcomes"); np("o_mm2", as.numeric(sub("%", "", o_f4$Value[grepl("≥2", o_f4$Indicator, fixed = TRUE)][1])))
o_g <- old_tab("F1_geriatric_prev"); np("o_stroke_ac", o_g$pct[o_g$key == "stroke_acute"]); np("o_cat", o_g$pct[o_g$key == "cataract"])
np("o_sev_note", 10.3)   # the folder README of edition 3 gave 10.3% for severe episodes; its own counts give the share in sev_sev
