# 02_tables.R  Every number the report shows, as one list `A`
# Reads:  the list from clean_all() (R/01_clean.R): pt, demo, lv_fkrtl, lv_fktp
# Makes:  A, a list of data frames with the same names the old bundle had; the report draws from it.
# Weights are PSTV15 of the member ("weighted" = national projection of JKN members); "raw" = sample counts.
# Percentages are rounded the way PostgreSQL rounds (halves away from zero) where the old engine rounded in SQL.

pct1 <- function(x, tot) round_half_up(100 * x / tot, 1)

make_tables <- function(cl) {
  pt <- cl$pt; demo <- cl$demo; fk <- cl$lv_fkrtl; fp <- cl$lv_fktp
  A <- list()
  lan <- pt[lansia == TRUE]
  n_lan <- nrow(lan)

  # --- Foundation: cohort flow and strata --------------------------------------------------
  A$cohort_flow <- data.frame(
    member_45plus_latest_def = sum(2024L - as.integer(format(demo$birth_oldest, "%Y")) >= AGE_MIN),
    analytic_cohort_45plus = nrow(pt), fktp_pts = sum(pt$any_fktp), fkrtl_pts = sum(pt$any_fkrtl),
    inpatient_pts = sum(pt$any_inp), analytic_cohort_lansia = n_lan)
  sp <- pt[, .(weighted = sum(w), raw = .N), by = grp][order(grp)]
  sp[, pct_w := pct1(weighted, sum(weighted))]
  A$strata_patient <- as.data.frame(sp)

  # --- A: burden and demography ----------------------------------------------------------
  ev <- rbind(fk[, .(PSTV01, yr = year, age, wc = PSTV15)], fp[, .(PSTV01, yr, age, wc = PSTV15)])
  py <- ev[, .(age = max(age), w = max(wc)), by = .(PSTV01, yr)]   # one row per patient and service year (D5)
  py[, aband := band_of(age)]
  A$prev_year_total  <- as.data.frame(py[, .(raw_pts = .N, wt_pts = round_half_up(sum(w))), by = yr][order(yr)])
  A$prev_year_lansia <- as.data.frame(py[age >= ELDERLY_AGE, .(raw_pts = .N, wt_pts = round_half_up(sum(w))), by = yr][order(yr)])
  A$lansia_visiting_year  <- A$prev_year_lansia
  A$lansia_visiting_total <- data.frame(n_lansia_visiting = n_lan)
  pyb <- py[, .(raw_pts = .N, wt_pts = round_half_up(sum(w))), by = .(yr, aband)][order(yr, aband)]
  pyb[, grp := factor(BAND_LAB[aband], levels = BAND_LAB)]
  A$prev_year <- as.data.frame(pyb)
  pyr <- pt[, .(raw = .N, wt = round_half_up(sum(w))), by = .(ageband = ifelse(age_max >= 90, "90+", paste0(5 * (age_max %/% 5), "–", 5 * (age_max %/% 5) + 4)), sex)]
  A$pyramid <- as.data.frame(pyr[order(as.integer(substr(ageband, 1, 2)), sex)])

  # geography of the elderly served
  gp <- lan[, .(wt_pts = sum(w), raw_pts = .N), by = prov][order(-wt_pts)]
  gp[, `:=`(prov_name = PROV$prov_name[match(prov, PROV$prov)], island = PROV$island[match(prov, PROV$prov)], pct = pct1(wt_pts, sum(wt_pts)))]
  A$geo_prov <- as.data.frame(gp)
  gi <- lan[, .(wt_pts = sum(w), raw_pts = .N), by = island][order(-wt_pts)]
  gi[, pct := pct1(wt_pts, sum(wt_pts))]
  A$geo_island <- as.data.frame(gi)

  # service coverage of the elderly served
  cov <- lan[, .(wt = sum(w), raw = .N), by = .(grpc = ifelse(any_fktp & any_fkrtl, "FKTP + FKRTL", ifelse(any_fktp, "FKTP only", "FKRTL only")))]
  cov <- cov[match(c("FKTP + FKRTL", "FKTP only", "FKRTL only"), grpc)]
  cov[, pct := pct1(wt, sum(wt))]
  A$coverage <- as.data.frame(cov)

  # --- F and G: syndromes, chronic conditions, multimorbidity ----------------------------------
  flag_tab <- function(def, prefix = "") {
    do.call(rbind, lapply(seq_len(nrow(def)), function(i) {
      f <- lan[[paste0(prefix, def$key[i])]]
      data.frame(key = def$key[i], label = def$label[i], n_pts = sum(f, na.rm = TRUE), wt_pts = round_half_up(sum(lan$w * f, na.rm = TRUE)),
                 pct = 100 * sum(f, na.rm = TRUE) / n_lan)
    }))
  }
  gp_ <- flag_tab(SYNDROMES, "g_"); names(gp_)[2] <- "syndrome"
  gp_$pct <- round_half_up(gp_$pct, 2)
  A$geriatric_prev <- gp_[order(-gp_$n_pts), ]
  A$geriatric_by_band <- do.call(rbind, lapply(seq_len(nrow(SYNDROMES)), function(i) {
    f <- pt[[paste0("g_", SYNDROMES$key[i])]]
    r <- pt[, .(pct = round_half_up(100 * sum(f[.I], na.rm = TRUE) / sum(!is.na(f[.I])), 2)), by = grp][order(grp)]   # patients with information
    data.frame(grp = r$grp, pct = r$pct, syndrome = SYNDROMES$label[i], key = SYNDROMES$key[i])
  }))
  cp <- flag_tab(CONDITIONS); names(cp)[2] <- "condition"
  cp$pct <- round_half_up(cp$pct, 1)
  A$chronic_prev <- cp[order(-cp$n_pts), ]
  md <- lan[, .(wt = sum(w), raw = .N), by = mm_cat][order(mm_cat)]
  md[, pct := pct1(wt, sum(wt))]
  A$mm_dist <- as.data.frame(md)
  A$mm_by_band <- as.data.frame(pt[, .(n = .N, mean_ncc = round_half_up(mean(ncc), 2), pct_mm2 = pct1(sum(mm2), .N), pct_mm3 = pct1(sum(mm3), .N)), by = grp][order(grp)])
  A$polypharmacy_proxy <- data.frame(n = n_lan, pct_mm3 = pct1(sum(lan$mm3), n_lan), pct_mm2 = pct1(sum(lan$mm2), n_lan))
  # pairs of chronic conditions that occur together, elderly, most frequent first
  keys <- CONDITIONS$key; lab <- setNames(CONDITIONS$label, keys)
  prs <- utils::combn(keys, 2, simplify = FALSE)
  dy <- do.call(rbind, lapply(prs, function(k) {
    b <- lan[[k[1]]] %in% 1 & lan[[k[2]]] %in% 1
    data.frame(pair = paste(lab[k[1]], "+", lab[k[2]]), n_pts = sum(b), wt_pts = round_half_up(sum(lan$w[b])))
  }))
  A$mm_dyads <- dy[order(-dy$n_pts), ][1:15, ]

  # --- claim-level frame: one row per cohort claim (hospital and primary care) -----------------------------
  mh <- rbind(
    fk[, .(pid = PSTV01, w = PSTV15, yr = year, age, lvl = ifelse(FKL10 == 2, "fkrtl_inp", "fkrtl_out"), d = FKL03, dis = FKL04,
           id = FKL02, cost = ifelse(FKL48 > 0, FKL48, NA_real_), htype = FKL09, dx = princ_dx(FKL15A, FKL16, FKL17A, FKL18), FKL14, FKL19A, FKL23, FKL28, FKP02,
           hprov = FKL05, hkab = FKL06)],
    fp[, .(pid = PSTV01, w = PSTV15, yr, age, lvl = "fktp", d = date_kap, dis = date_kap, id = FKP02, cost = NA_real_, htype = NA_real_,
           dx = ifelse(is.na(FKP14A), substr(FKP15, 1, 3), FKP14A), FKL14 = NA_real_, FKL19A = NA_character_, FKL23 = NA_real_,
           FKL28 = NA_real_, FKP02 = NA_character_, hprov = NA_real_, hkab = NA_real_)], fill = TRUE)
  mh[, aband := band_of(age)]
  LVL_LAB <- c(fktp = "FKTP (Primary)", fkrtl_out = "FKRTL outpatient", fkrtl_inp = "FKRTL inpatient")

  # --- B and C: volumes, length of stay, severity ----------------------------------------------------------
  uy <- mh[, .(raw_visits = .N, wt_visits = round_half_up(sum(w))), by = .(yr, lvl)][order(yr, lvl)]
  uy[, level := LVL_LAB[lvl]]
  A$util_year <- as.data.frame(uy)
  los <- mh[lvl == "fkrtl_inp" & !is.na(dis) & !is.na(d)][, los := as.numeric(dis - d)][los >= 0 & los <= 365]
  lb <- los[, .(n_inp = .N, mean_los = round_half_up(mean(los), 1), median_los = stats::median(los), q1 = unname(stats::quantile(los, .25)),
                q3 = unname(stats::quantile(los, .75))), by = aband][order(aband)]
  lb[, grp := factor(BAND_LAB[aband], levels = BAND_LAB)]
  A$los_band <- as.data.frame(lb)
  inp_l <- mh[lvl == "fkrtl_inp" & age >= ELDERLY_AGE]
  # severity: FKL23 is 2 = mild, 3 = moderate, 4 = severe (BPJS coding); 1 is an outpatient label
  sv <- inp_l[, .(raw = .N, wt = round_half_up(sum(w))), by = .(code = ifelse(FKL23 %in% c(2, 3, 4), as.integer(FKL23), 9L))][order(code)]
  sv[, severity := c(`2` = "2 Mild", `3` = "3 Moderate", `4` = "4 Severe", `9` = "Other or missing code")[as.character(code)]]
  A$severity <- as.data.frame(sv[, .(severity, raw, wt)])

  # --- diagnoses: most frequent three-character codes (Z codes and missing codes left out) -------------------------
  top_dx <- function(x, n = 20, wt = TRUE) {
    x <- x[!is.na(dx) & !grepl("^Z", dx)]
    r <- x[, .(raw = .N, wt = round_half_up(sum(w))), by = .(icd3 = dx)][order(-raw)][seq_len(min(n, .N))]
    as.data.frame(if (wt) r else r[, .(icd3, raw)])
  }
  A$fktp_dx_top        <- top_dx(mh[lvl == "fktp"])
  A$fkrtl_inp_dx_top   <- top_dx(mh[lvl == "fkrtl_inp" & age >= ELDERLY_AGE])
  A$fkrtl_out_dx_top   <- top_dx(mh[lvl == "fkrtl_out" & age >= ELDERLY_AGE])

  # --- first contact of the elderly (entry point) ----------------------------------------------------------
  # D6  First contact: D = earliest date of a claim made at age 60 or older; the contact is the claim dated D
  #     (FKTP wins a tie with FKRTL, outpatient wins a tie with inpatient); its age band is the band of THAT claim.
  e <- mh[pid %in% lan$PSTV01]
  e[, `:=`(src = as.integer(lvl != "fktp"), ri = as.integer(lvl == "fkrtl_inp"), dnum = as.numeric(d))]
  D <- e[age >= ELDERLY_AGE, .(D = min(dnum)), by = pid]
  e <- merge(e, D, by = "pid")[dnum == D]
  # several claims can share the first date; the claim with the smallest claim number is taken (D7)
  data.table::setorder(e, pid, src, ri, id)
  fc <- e[, .SD[1], by = pid]
  fc[, entry := c("1 FKTP (Primary)", "2 FKRTL outpatient (direct to hospital)", "3 FKRTL inpatient (direct admission)")[ifelse(src == 0L, 1L, ifelse(ri == 1L, 3L, 2L))]]
  fc[, w := lan$w[match(pid, lan$PSTV01)]]
  fc[, `:=`(seg_pbi = lan$pbi[match(pid, lan$PSTV01)], fyr = yr)]
  eo <- fc[, .(raw = .N, wt = sum(w)), by = entry][order(entry)]
  eo[, `:=`(wt = round_half_up(wt), pct = pct1(raw, sum(raw)))]
  A$entry_overall <- as.data.frame(eo)
  eb <- fc[, .(raw = .N), by = .(aband, entry)][order(aband, entry)]
  eb[, `:=`(pct = pct1(raw, sum(raw)), grp = factor(BAND_LAB[aband], levels = BAND_LAB)), by = aband]
  A$entry_band <- as.data.frame(eb)
  es <- fc[, .(wt = sum(w)), by = .(pbi = seg_pbi, entry)][order(pbi, entry)]
  es[, pct := pct1(wt, sum(wt)), by = pbi]
  A$entry_segment <- as.data.frame(es)
  ey <- fc[, .(raw = .N), by = .(yr = fyr, entry)][order(yr, entry)]
  ey[, pct := pct1(raw, sum(raw)), by = yr]
  A$entry_year <- as.data.frame(ey)
  hclass <- function(h) ifelse(h %in% c(3, 7, 11), "Class C hospital", ifelse(h %in% c(2, 6, 10), "Class B hospital",
                        ifelse(h %in% c(4, 8, 12), "Class D hospital", ifelse(h %in% c(1, 5, 9), "Class A hospital", "Special or other hospital"))))
  ef <- fc[src == 1L, .(raw = .N), by = .(kelas_rs = hclass(htype))][order(-raw)]
  ef[, pct := pct1(raw, sum(raw))]
  A$entry_fkrtl_class <- as.data.frame(ef)
  A$entry_dx_top <- top_dx(fc, 15, wt = FALSE)

  # --- D: referral and connectivity -------------------------------------------------------------------------------
  # share of the elderly's hospital claims (outpatient and inpatient) that carry a referral number from primary care
  rr <- mh[lvl != "fktp" & age >= ELDERLY_AGE, .(pct_via_fktp = round_half_up(100 * mean(!is.na(FKP02) & nzchar(FKP02)), 1)), by = yr][order(yr)]
  A$referral_rate_year <- as.data.frame(rr)
  REFERRER <- c(`1` = "Puskesmas (health centre)", `2` = "Hospital", `3` = "Primary clinic", `4` = "General practitioner",
                `5` = "Specialist clinic", `6` = "Pharmacy", `7` = "Dentist", `8` = "Laboratory", `9` = "Government", `10` = "Other",
                `12` = "Other", `99` = "Other")
  rf <- cl$ref_inp
  rt <- rf[, .(raw = .N), by = .(code = FKL28)][order(-raw, -code)]
  rt[, `:=`(perujuk = REFERRER[as.character(code)], pct = pct1(raw, sum(raw)))]
  A$referrer_type <- as.data.frame(rt)
  rfv <- rf[!is.na(FKL05) & !is.na(FKL06) & !is.na(FKL25) & !is.na(FKL26)]
  A$referral_geo <- data.frame(same_kab = sum(rfv$FKL06 == rfv$FKL26), cross_kab = sum(rfv$FKL06 != rfv$FKL26 & rfv$FKL05 == rfv$FKL25),
                               cross_prov = sum(rfv$FKL05 != rfv$FKL25), tot = nrow(rfv))

  # --- E: member and registered primary-care facility -------------------------------------------------------------------
  # The population of the published table (2,450,206 members) could not be re-derived from the raw member file, so the
  # published values are read from data/frozen/mf_geo.csv (see README, notes for the PI).
  A$mf_geo <- read.csv("data/frozen/mf_geo.csv")

  # --- F: preventable hospitalisations (ACSC), readmission, mortality, end of life -----------------------------------
  ACSC_RX <- list(dm_comp = "E1[0-4]", chf = "I50", htn = "I1[01]", pneumonia_bact = "J1[3-8]", copd = "J4[0-4]", angina = "I20",
               asthma = "J4[56]", cellulitis = "L0[34]", dehydration = "E86", uti = "N39")
  ACSC_LAB <- c(dm_comp = "Diabetes (E10–14)", chf = "Heart failure (I50)", htn = "Hypertension (I10–11)", pneumonia_bact = "Bacterial pneumonia (J13–18)",
                copd = "COPD (J40–44)", angina = "Angina (I20)", asthma = "Asthma (J45–46)", cellulitis = "Cellulitis (L03–04)",
                dehydration = "Dehydration (E86)", uti = "Urinary tract infection (N39)")
  inp_l[, acsc := NA_character_]
  for (k in names(ACSC_RX)) inp_l[is.na(acsc) & grepl(paste0("^(", ACSC_RX[[k]], ")"), dx), acsc := k]
  ab <- inp_l[!is.na(acsc), .(n_adm = .N, wt_adm = round_half_up(sum(w))), by = .(key = acsc)][order(-n_adm)]
  ab[, condition := ACSC_LAB[key]]
  A$acsc_breakdown <- as.data.frame(ab[, .(key, condition, n_adm, wt_adm)])
  A$acsc_overall <- data.frame(n_adm = nrow(inp_l), n_acsc = sum(ab$n_adm), pct_acsc = pct1(sum(ab$n_adm), nrow(inp_l)))
  # readmission: the patient has another inpatient episode that starts after the discharge and within 30 (90) days
  inp_all <- mh[lvl == "fkrtl_inp" & !is.na(d) & !is.na(dis), .(pid, d = as.numeric(d), dis = as.numeric(dis), age)]
  ix <- inp_all[age >= ELDERLY_AGE]
  ix[, `:=`(r30 = FALSE, r90 = FALSE)]
  setkey(inp_all, pid, d)
  nxt <- inp_all[ix, on = .(pid, d > dis), .(first_d = min(x.d)), by = .EACHI]
  ix[, gap := nxt$first_d - dis]
  A$readmit <- data.frame(n_disc = nrow(ix), readmit30_pct = pct1(sum(ix$gap <= 30, na.rm = TRUE), nrow(ix)),
                          readmit90_pct = pct1(sum(ix$gap <= 90, na.rm = TRUE), nrow(ix)))
  mo <- lan[!is.na(dyear)]
  A$mort_overall <- list(n_lansia = n_lan, deaths_pstv18 = nrow(mo), deaths_pstv18_wt = round_half_up(sum(mo$w)), crude_pct = round_half_up(100 * nrow(mo) / n_lan, 2))
  # end of life: inpatient episodes and verified cost of the elderly patients who died, in their year of death (PSTV18)
  dd <- mh[pid %in% mo$PSTV01 & yr == mo$dyear[match(pid, mo$PSTV01)]]
  A$eol <- data.frame(n_dead = nrow(mo),
                      mean_adm_death_yr = round_half_up(sum(dd$lvl == "fkrtl_inp") / nrow(mo), 2),
                      mean_cost_death_yr = round_half_up(sum(dd$cost, na.rm = TRUE) / nrow(mo)))

  # --- H: economics (verified cost FKL48, claims with a positive verified amount, elderly) -----------------------------------
  cl_l <- mh[lvl != "fktp" & age >= ELDERLY_AGE & !is.na(cost)]
  cy <- cl_l[, .(n_claims = .N, total_bil_idr = round_half_up(sum(cost * w) / 1e9, 1), mean_cost = round_half_up(mean(cost)),
                 median_cost = stats::median(cost)), by = yr][order(yr)]
  A$cost_year <- as.data.frame(cy)
  A$cost_total_bil_lansia <- round_half_up(sum(lan$total_cost * lan$w, na.rm = TRUE) / 1e9, 1)   # patient weight x total cost (as Table H.2)
  A$meta <- list(aband_lab = BAND_LAB)
  cb <- mh[lvl != "fktp" & age >= ELDERLY_AGE & !is.na(FKL19A) & nzchar(trimws(FKL19A))]
  cb[, cbg := toupper(trimws(FKL19A))]
  # claims are counted all; cost and mean cost use the claims with a positive verified amount
  cbt <- cb[, .(n_claims = .N, total_bil_idr = round_half_up(sum(cost * w, na.rm = TRUE) / 1e9, 2), mean_cost = round_half_up(mean(cost, na.rm = TRUE))),
            by = cbg][order(-n_claims)][1:15]
  A$cbg_top <- as.data.frame(cbt)
  pc <- lan[!is.na(total_cost) & total_cost > 0][order(-total_cost)]
  pc[, `:=`(cum = cumsum(total_cost * w) / sum(total_cost * w), cump = cumsum(w) / sum(w))]
  A$pareto <- data.frame(top_pct = c(1, 5, 10, 20),
                         spend_share = sapply(c(.01, .05, .10, .20), function(p) round_half_up(100 * pc$cum[which(pc$cump >= p)[1]], 1)))
  cpb <- pt[, .(n = .N, wt_pts = round_half_up(sum(w)), tot_cost_bil = round_half_up(sum(total_cost * w, na.rm = TRUE) / 1e9, 1),
                mean_cost_pp = round_half_up(sum(total_cost * w, na.rm = TRUE) / sum(w[!is.na(total_cost)]))), by = grp][order(grp)]
  A$cost_percapita_band <- as.data.frame(cpb)
  cmm <- lan[!is.na(total_cost), .(n = .N, mean_cost_pp = round_half_up(sum(total_cost * w) / sum(w)), pct_inp = pct1(sum(any_inp), .N)), by = mm_cat][order(mm_cat)]
  A$cost_by_mm <- as.data.frame(cmm)
  # primary care patients with a hypertension or diabetes diagnosis in primary care (Prolanis relevance)
  tokf <- dx_tokens(fp, "PSTV01", c("FKP14A", "FKP15"))
  A$prolanis_fktp <- data.frame(ht_pts = length(dx_patients(tokf, "I1[0-5]")), dm_pts = length(dx_patients(tokf, "E1[0-4]")),
                                tot_fktp_pts = sum(pt$any_fktp))

  # --- I: equity and the general elderly population -------------------------------------------------------------------
  # General elderly population = every member aged 60 or older in the latest snapshot (member file), claim or no claim.
  gm <- demo[2024L - as.integer(format(birth, "%Y")) >= ELDERLY_AGE]
  gm[, `:=`(island = PROV$island[match(prov, PROV$prov)], pbi = ifelse(seg %in% 2:3, "PBI (subsidised)", "Non-PBI"))]
  gm[is.na(island), island := "Unknown"]
  A$genpop_lansia_n <- data.frame(raw = nrow(gm), wt = round_half_up(sum(gm$w)))
  A$genpop_prov <- as.data.frame(gm[, .(raw = .N, wt = round_half_up(sum(w))), by = prov][order(prov)])
  A$genpop_seg <- as.data.frame(gm[, .(raw = .N, wt = round_half_up(sum(w))), by = seg][order(seg)])
  # Table 1: characteristics, % of weighted patients with the characteristic known
  ISL <- c("Jawa", "Sumatera", "Sulawesi", "Bali-Nusra", "Kalimantan", "Maluku-Papua")
  chars <- function(x, w) {
    pick <- function(v, lev) { ok <- !is.na(v) & v %in% lev; setNames(sapply(lev, function(l) 100 * sum(w[ok & v == l]) / sum(w[ok])), lev) }
    rbind(
      data.frame(char = "Sex", level = c("Female", "Male"), v = pick(x$sex_lab, c("Female", "Male"))),
      data.frame(char = "Age group", level = BAND_LAB[2:4], v = pick(x$grp_c, BAND_LAB[2:4])),
      data.frame(char = "Membership segment", level = SEG_EN, v = pick(x$seg_en, SEG_EN)),
      data.frame(char = "Ward class", level = paste("Class", c("III", "I", "II")), v = pick(x$kelas_lab, paste("Class", c("III", "I", "II")))),
      data.frame(char = "Island", level = ISL, v = pick(x$island, ISL)))
  }
  gm[, `:=`(sex_lab = ifelse(sex == 2, "Female", "Male"), seg_en = SEG_EN[seg], kelas_lab = paste("Class", c("I", "II", "III")[kelas]),
            grp_c = BAND_LAB[band_of(2024L - as.integer(format(birth, "%Y")))])]
  lan2 <- copy(lan); lan2[, grp_c := as.character(grp)]
  cols <- list(FKTP = lan2[any_fktp == TRUE], FKRTL = lan2[any_fkrtl == TRUE], Overall = lan2)
  t1 <- NULL
  for (nm in names(cols)) { r <- chars(cols[[nm]], cols[[nm]]$w); names(r)[3] <- nm; t1 <- if (is.null(t1)) r else cbind(t1, r[3]) }
  gp1 <- chars(gm, gm$w); t1$GeneralPop <- gp1$v
  t1[, c("FKTP", "FKRTL", "Overall", "GeneralPop")] <- lapply(t1[, c("FKTP", "FKRTL", "Overall", "GeneralPop")], round_half_up, 1)
  t1 <- t1[order(match(t1$char, unique(t1$char)), -t1$Overall), ]   # characteristics in report order, levels by size of the Overall column
  rownames(t1) <- NULL
  A$table1 <- t1
  A$table1_n <- data.frame(kolom = c("FKTP", "FKRTL", "Overall (Lansia)", "Elderly GenPop"),
                           wt = round_half_up(c(sum(cols$FKTP$w), sum(cols$FKRTL$w), sum(lan$w), sum(gm$w))),
                           raw = c(nrow(cols$FKTP), nrow(cols$FKRTL), n_lan, nrow(gm)))
  # representation index: share among the elderly served divided by share in the general elderly population
  ri <- t1[, c("char", "level", "Overall", "GeneralPop")]
  ri$repr <- round_half_up(ri$Overall / ri$GeneralPop, 2)
  A$repr_index <- ri
  # served rate per province: elderly served (weighted) per 1,000 members aged 60 or older
  sv <- lan[, .(served_wt = sum(w)), by = prov]
  sv <- merge(sv, as.data.frame(A$genpop_prov)[, c("prov", "wt")], by = "prov")
  names(sv)[3] <- "genpop_wt"
  sv[, `:=`(prov_name = PROV$prov_name[match(prov, PROV$prov)], island = PROV$island[match(prov, PROV$prov)],
            rate_per1000 = round_half_up(1000 * served_wt / genpop_wt))]
  A$served_rate_prov <- as.data.frame(sv[order(-rate_per1000, -served_wt), .(prov, prov_name, island, served_wt, genpop_wt, rate_per1000)])   # ties in the rounded rate: larger served population first
  # segment gradient among the elderly served
  eq <- lan[, .(n_pts = .N, served_wt = round_half_up(sum(w)), mean_visits = round_half_up(mean(visits_total), 1), pct_inp = pct1(sum(any_inp), .N),
                mean_cost_pp = round_half_up(sum(total_cost * w, na.rm = TRUE) / sum(w[!is.na(total_cost)])),
                mean_ncc = round_half_up(mean(ncc), 2)), by = .(seg, segmen = seg_en, pbi)]
  eq[, genpop_wt := as.data.frame(A$genpop_seg)$wt[match(seg, as.data.frame(A$genpop_seg)$seg)]]
  eq[, served_rate_per1000 := round_half_up(1000 * served_wt / genpop_wt)]
  A$equity_segment <- as.data.frame(eq[order(-served_rate_per1000)])
  A
}
