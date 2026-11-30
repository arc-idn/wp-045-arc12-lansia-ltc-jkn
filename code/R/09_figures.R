# Step 9. Figures of the paper, one function per figure. Each returns the ggplot (or patchwork) that its chunk in the text prints; the
# title, the note and the source of each figure are written in its caption in the text. Reads the objects of R/05_objects.R and
# R/08_numbers.R (the equity block and the stable subcohort) and the chart theme and helpers of R/06_house.R; every figure also writes the
# numbers it shows to outputs/tables/<name>.csv (the name of the companion file of the earlier edition). Axes are black lines on every
# chart (theme_arc).

# conceptual framework: the pathway of an older person in JKN and what the claims record at each step; no data.
f_framework <- function() {
  wrap <- function(x, w = 17) vapply(x, function(s) paste(strwrap(s, w), collapse = "\n"), "")
  step <- c("Older person in the community", "Contact with primary care (FKTP)", "Referral to a hospital (FKRTL)", "Hospital outpatient and inpatient care", "Outcomes and cost over time")
  seen <- c("Not recorded: only the member who reaches a covered service appears", "Primary care visits with a diagnosis; no fee per visit under capitation",
            "Referral number, referrer and the first observed contact", "Diagnoses, length of stay, severity, INA-CBG group and verified amount",
            "Syndromes, conditions, avoidable admissions, readmission, death")
  hyp  <- c("H1", "H2", "H2, H3", "H3, H4", "H4, H5, H6")
  xmin <- 1 + (0:4) * 19.8; w <- 17.8
  top  <- data.frame(x0 = xmin, x1 = xmin + w, y0 = 46, y1 = 66, lab = wrap(step), tag = hyp)
  mid  <- data.frame(x0 = xmin, x1 = xmin + w, y0 = 18, y1 = 38, lab = wrap(seen))
  out  <- data.frame(x0 = 1, x1 = 99, y0 = 3, y1 = 12,
    lab = "Outside claims: older people who never reach a facility or are served through community programmes, laboratory values and blood pressure, medicines dispensed, care at home and by the family, deaths outside hospital")
  wcsv(rbind(data.frame(row = "pathway", label = step), data.frame(row = "recorded in claims", label = seen), data.frame(row = "outside claims", label = out$lab)), "framework_fig1")
  sz <- 3.5
  ggplot2::ggplot() +
    ggplot2::geom_rect(data = top, ggplot2::aes(xmin = x0, xmax = x1, ymin = y0, ymax = y1), fill = "white", colour = "black", linewidth = 0.5) +
    ggplot2::geom_text(data = top, ggplot2::aes(x = (x0 + x1) / 2, y = (y0 + y1) / 2, label = lab), size = sz, lineheight = 0.95, colour = "black") +
    ggplot2::geom_text(data = top, ggplot2::aes(x = (x0 + x1) / 2, y = 69.5, label = tag), size = sz, fontface = "bold", colour = ARC_INK) +
    ggplot2::geom_segment(data = top[-5, ], ggplot2::aes(x = x1, xend = x1 + 2, y = 56, yend = 56), colour = "black", linewidth = 0.5,
                          arrow = grid::arrow(length = grid::unit(2.2, "mm"), type = "closed")) +
    ggplot2::geom_segment(data = top, ggplot2::aes(x = (x0 + x1) / 2, xend = (x0 + x1) / 2, y = y0, yend = 38), colour = "black", linewidth = 0.4, linetype = "22") +
    ggplot2::geom_rect(data = mid, ggplot2::aes(xmin = x0, xmax = x1, ymin = y0, ymax = y1), fill = "white", colour = "black", linewidth = 0.5) +
    ggplot2::geom_text(data = mid, ggplot2::aes(x = (x0 + x1) / 2, y = (y0 + y1) / 2, label = lab), size = sz, lineheight = 0.95, colour = "black") +
    ggplot2::geom_rect(data = out, ggplot2::aes(xmin = x0, xmax = x1, ymin = y0, ymax = y1), fill = "white", colour = "black", linewidth = 0.5, linetype = "22") +
    ggplot2::geom_text(data = out, ggplot2::aes(x = (x0 + x1) / 2, y = (y0 + y1) / 2, label = vapply(lab, function(s) paste(strwrap(s, 80), collapse = "\n"), "")),
                       size = sz, lineheight = 0.95, colour = "black") +
    ggplot2::scale_x_continuous(limits = c(0, 100), expand = c(0, 0)) + ggplot2::scale_y_continuous(limits = c(0, 72), expand = c(0, 0)) +
    ggplot2::theme_void() + ggplot2::theme(plot.background = ggplot2::element_rect(fill = "white", colour = NA), plot.margin = ggplot2::margin(4, 4, 4, 4))
}

# ---- RQ1: size, trend and profile ---------------------------------------------------------------------------------------------
# patients aged 45 or older served per year, by age group; reads A$prev_year and A$prev_year_total; writes A1_prev_year_band.csv.
f_prev_year <- function() {
  py <- A$prev_year |> dplyr::filter(!is.na(grp)) |> dplyr::mutate(grp = factor(grp, levels = ABAND_LAB)) |> wcsv("A1_prev_year_band")
  ggplot2::ggplot(py, aes(yr, wt_pts, fill = grp)) + geom_col(width = .72) +
    scale_fill_manual(values = ABAND_COLS, name = NULL) + yrx() +
    scale_y_continuous(labels = short, expand = expansion(mult = c(0, .08))) + labs(x = NULL, y = "Patients (weighted)") + th() }
# age-sex pyramid of the patients served; reads A$pyramid; writes A2_pyramid.csv.
f_pyramid <- function() {
  pyr <- A$pyramid |> dplyr::mutate(sex_lab = ifelse(sex == 1, "Male", "Female"), wt_signed = ifelse(sex == 1, -wt, wt)) |> wcsv("A2_pyramid")
  ord <- pyr |> dplyr::distinct(ageband) |> dplyr::arrange(ageband) |> dplyr::pull(ageband)
  pyr <- pyr |> dplyr::mutate(ageband = factor(ageband, levels = ord)); mx <- max(pyr$wt)
  ggplot2::ggplot(pyr, aes(wt_signed, ageband, fill = sex_lab)) + geom_col(width = .85) + scale_fill_manual(values = SEX_COLS, name = NULL) +
    scale_x_continuous(labels = function(x) short(abs(x)), limits = c(-mx, mx)) + labs(x = "Patients (weighted)", y = "Age group (5 years)") + th() }
# elderly served by island; reads A$geo_island; writes A3_geo_island.csv.
f_geo_island <- function() {
  gi <- A$geo_island |> dplyr::mutate(island = forcats::fct_reorder(island, wt_pts)) |> wcsv("A3_geo_island")
  ggplot2::ggplot(gi, aes(wt_pts, island, fill = island)) + geom_col(width = .7) +
    geom_text(aes(label = paste0(fmt(wt_pts), " (", pc1(pct), ")")), hjust = -0.04, size = 3.2, colour = "black") +
    scale_fill_manual(values = ISLAND_COLS, guide = "none") + scale_x_continuous(labels = short, expand = expansion(mult = c(0, .26))) +
    labs(x = "Patients aged 60 or more (weighted)", y = NULL) + th() }
# elderly visiting JKN services per year; reads A$lansia_visiting_year; writes E0_lansia_visiting_year.csv.
f_visiting <- function() {
  lvy <- A$lansia_visiting_year |> wcsv("E0_lansia_visiting_year")
  ggplot2::ggplot(lvy, aes(yr, wt_pts)) + geom_col(width = .7, fill = LEAD) +
    geom_text(aes(label = short(wt_pts)), vjust = -0.5, size = 3.2, colour = "black") + yrx() +
    scale_y_continuous(labels = short, expand = expansion(mult = c(0, .1))) + labs(x = NULL, y = "Patients aged 60 or more (weighted)") + th() }
# the pandemic dip: elderly served per year with the years 2020 and 2021 shaded; reads A$lansia_visiting_year.
f_covid <- function() {
  lv <- A$lansia_visiting_year
  ggplot2::ggplot(lv, aes(yr, wt_pts)) +
    annotate("rect", xmin = 2019.5, xmax = 2021.5, ymin = -Inf, ymax = Inf, alpha = .18, fill = GOLD) +
    geom_line(colour = LEAD, linewidth = 1.1) + geom_point(colour = LEAD, size = 2.4) +
    geom_text(aes(label = fmt(wt_pts)), vjust = -0.9, size = 3, colour = "black") +
    scale_x_continuous(breaks = 2015:2024) + scale_y_continuous(labels = short, expand = expansion(c(0.02, .14))) +
    labs(x = NULL, y = "Patients aged 60 or more (weighted)") + th() }

# ---- RQ2: pathway ----------------------------------------------------------------------------------------------------------------
# entry point at the first observed contact, one stacked bar; reads A$entry_overall; writes E1_entry_overall.csv.
f_entry_overall <- function() {
  eo <- A$entry_overall |> wcsv("E1_entry_overall") |> dplyr::mutate(entry = factor(entry, levels = names(ENTRY_COLS)))
  ggplot2::ggplot(eo, aes(x = pct, y = "", fill = entry)) + geom_col(width = .5) +
    geom_text(aes(label = pc1(pct)), position = position_stack(vjust = .5), colour = "white", fontface = "bold", size = 3.6) +
    scale_fill_manual(values = ENTRY_COLS, name = NULL) + scale_x_continuous(labels = scales::percent_format(scale = 1), expand = expansion(mult = c(0, .02))) +
    guides(fill = guide_legend(nrow = 3)) + labs(x = "Share of the elderly patients", y = NULL) + th() + theme(axis.text.y = element_blank()) }
# entry point by age group; reads A$entry_band; writes E2_entry_band.csv.
f_entry_band <- function() {
  eb <- A$entry_band |> dplyr::filter(!is.na(grp)) |> dplyr::mutate(grp = factor(grp, levels = ABAND_LAB), entry = factor(entry, levels = names(ENTRY_COLS))) |> wcsv("E2_entry_band")
  ggplot2::ggplot(eb, aes(grp, pct, fill = entry)) + geom_col(width = .7, position = "fill") +
    geom_text(aes(label = ifelse(pct >= 5, pc1(pct), "")), position = position_fill(vjust = .5), colour = "white", size = 3.2, fontface = "bold") +
    scale_fill_manual(values = ENTRY_COLS, name = NULL) + scale_y_continuous(labels = scales::percent, expand = expansion(mult = c(0, .02))) +
    guides(fill = guide_legend(nrow = 3)) + labs(x = NULL, y = "Share of the patients") + th() }
# entry point by membership group and by year (two panels); reads A$entry_segment and A$entry_year; writes E3_entry_segment.csv and E4_entry_year.csv.
f_entry_seg_year <- function() {
  es <- A$entry_segment |> dplyr::mutate(entry = factor(entry, levels = names(ENTRY_COLS))) |> wcsv("E3_entry_segment")
  p1 <- ggplot2::ggplot(es, aes(pbi, pct, fill = entry)) + geom_col(width = .65, position = "fill") + scale_fill_manual(values = ENTRY_COLS, name = NULL) +
    scale_y_continuous(labels = scales::percent, expand = expansion(mult = c(0, .02))) + guides(fill = guide_legend(ncol = 1)) + labs(title = "A. By membership group", x = NULL, y = "Share of the patients") + th()
  ey <- A$entry_year |> dplyr::mutate(entry = factor(entry, levels = names(ENTRY_COLS))) |> wcsv("E4_entry_year")
  p2 <- ggplot2::ggplot(ey, aes(yr, pct, fill = entry)) + geom_area(position = "fill", colour = "white", linewidth = .2) + scale_fill_manual(values = ENTRY_COLS, name = NULL) +
    yrx() + scale_y_continuous(labels = scales::percent, expand = expansion(mult = c(0, .02))) + guides(fill = guide_legend(ncol = 1)) + labs(title = "B. By year of first contact", x = NULL, y = "Share of the patients") + th()
  (p1 | p2) + patchwork::plot_layout(guides = "collect") & theme(legend.position = "bottom") }
# the 15 most frequent primary care diagnoses; reads A$fktp_dx_top; writes B1_fktp_dx_top.csv.
f_fktp_dx <- function() {
  fd <- A$fktp_dx_top |> dplyr::filter(icd3 != "" & !is.na(icd3) & nchar(icd3) == 3) |> head(15) |> addlab() |> dplyr::mutate(lbl = forcats::fct_reorder(lbl, wt)) |> wcsv("B1_fktp_dx_top")
  ggplot2::ggplot(fd, aes(wt, lbl)) + geom_col(width = .7, fill = TEAL) + geom_text(aes(label = fmt(wt)), hjust = -0.05, size = 3.1, colour = "black") +
    scale_x_continuous(labels = short, expand = expansion(mult = c(0, .32))) + labs(x = "Primary care visits (weighted)", y = NULL) + th() }
# visits by service level per year, patients aged 45 or older; reads A$util_year; writes C1_util_year.csv.
f_util_year <- function() {
  uy <- A$util_year |> wcsv("C1_util_year")
  ggplot2::ggplot(uy, aes(yr, wt_visits, colour = level)) + geom_line(linewidth = 1) + geom_point(size = 1.9) +
    scale_colour_manual(values = LVL_COLS, name = NULL) + yrx() +
    scale_y_continuous(labels = short, limits = c(0, NA), expand = expansion(mult = c(.02, .1))) + guides(colour = guide_legend(nrow = 1)) +
    labs(x = NULL, y = "Visits (weighted)") + th() }

# ---- RQ3: hospital care ----------------------------------------------------------------------------------------------------------
# median length of stay by age group with the interquartile range; reads A$los_band; writes C2_los_band.csv.
f_los_band <- function() {
  lb <- A$los_band |> dplyr::filter(!is.na(grp)) |> dplyr::mutate(grp = factor(grp, levels = ABAND_LAB)) |> wcsv("C2_los_band")
  ggplot2::ggplot(lb, aes(grp, median_los, fill = grp)) + geom_col(width = .6) + geom_errorbar(aes(ymin = q1, ymax = q3), width = .2, colour = "black") +
    geom_text(aes(label = median_los), vjust = -0.6, size = 3.4, colour = "black", nudge_y = 0.1) +
    scale_fill_manual(values = ABAND_COLS, guide = "none") + scale_y_continuous(expand = expansion(mult = c(0, .14)), limits = c(0, NA)) +
    labs(x = NULL, y = "Median length of stay (days)") + th() }

# ---- RQ4: geriatric syndromes and outcomes ----------------------------------------------------------------------------------------
# served prevalence of the geriatric syndromes; reads A$geriatric_prev; writes F1_geriatric_prev.csv.
f_geri <- function() {
  gpv <- A$geriatric_prev |> dplyr::filter(n_pts > 0) |> dplyr::mutate(syndrome = forcats::fct_reorder(syndrome, pct)) |> wcsv("F1_geriatric_prev")
  ggplot2::ggplot(gpv, aes(pct, syndrome)) + geom_col(width = .7, fill = PURPLE) +
    geom_text(aes(label = paste0(pc1(pct), " (", fmt(wt_pts), ")")), hjust = -0.04, size = 3.1, colour = "black") +
    scale_x_continuous(expand = expansion(mult = c(0, .3)), limits = c(0, NA)) + labs(x = "Share of the elderly patients (%)", y = NULL) + th() }
# syndromes by age group, those with a prevalence of 1% or more; reads A$geriatric_by_band; writes F2_geriatric_by_band.csv.
f_geri_band <- function() {
  gbb <- A$geriatric_by_band |> dplyr::filter(!is.na(grp)) |> dplyr::group_by(key) |> dplyr::filter(max(pct) >= 1) |> dplyr::ungroup() |>
    dplyr::mutate(grp = factor(grp, levels = ABAND_LAB)) |> wcsv("F2_geriatric_by_band")
  ggplot2::ggplot(gbb, aes(grp, pct, group = syndrome, colour = syndrome)) + geom_line(linewidth = .8) + geom_point(size = 1.6) +
    scale_colour_manual(values = rep_len(CAT_MANY, length(unique(gbb$syndrome))), name = NULL) +
    scale_y_continuous(limits = c(0, NA)) + guides(colour = guide_legend(nrow = 9)) + labs(x = NULL, y = "Share of the patients with information (%)") + th() }
# admissions for ambulatory care sensitive conditions; reads A$acsc_breakdown; writes F3_acsc_breakdown.csv.
f_acsc <- function() {
  ab <- A$acsc_breakdown |> dplyr::filter(n_adm > 0) |> dplyr::mutate(condition = forcats::fct_reorder(condition, n_adm)) |> wcsv("F3_acsc_breakdown")
  ggplot2::ggplot(ab, aes(n_adm, condition)) + geom_col(width = .7, fill = LEAD) + geom_text(aes(label = fmt(n_adm)), hjust = -0.05, size = 3.1, colour = "black") +
    scale_x_continuous(labels = short, expand = expansion(mult = c(0, .16))) + labs(x = "Inpatient episodes (sample)", y = NULL) + th() }

# ---- RQ5: multimorbidity -----------------------------------------------------------------------------------------------------------
# number of chronic conditions among the elderly patients; reads A$mm_dist; writes G1_mm_dist.csv.
f_mm_dist <- function() {
  md <- A$mm_dist |> dplyr::mutate(mm_cat = factor(mm_cat, levels = c("0", "1", "2", "3", "4+"))) |> wcsv("G1_mm_dist")
  ggplot2::ggplot(md, aes(mm_cat, pct, fill = mm_cat)) + geom_col(width = .7) + geom_text(aes(label = pc1(pct)), vjust = -0.5, size = 3.4, colour = "black") +
    scale_fill_manual(values = setNames(SEQ[c(2, 3, 4, 5, 6)], c("0", "1", "2", "3", "4+")), guide = "none") +
    scale_y_continuous(expand = expansion(mult = c(0, .12)), limits = c(0, NA)) + labs(x = "Number of chronic conditions", y = "Share of the elderly patients (%)") + th() }
# served prevalence of the 14 chronic conditions; reads A$chronic_prev; writes G3_chronic_prev.csv.
f_chronic <- function() {
  cp <- A$chronic_prev |> dplyr::mutate(condition = forcats::fct_reorder(condition, pct)) |> wcsv("G3_chronic_prev")
  ggplot2::ggplot(cp, aes(pct, condition)) + geom_col(width = .7, fill = LEAD) + geom_text(aes(label = pc1(pct)), hjust = -0.05, size = 3.1, colour = "black") +
    scale_x_continuous(expand = expansion(mult = c(0, .12)), limits = c(0, NA)) + labs(x = "Share of the elderly patients (%)", y = NULL) + th() }
# the 15 most frequent pairs of chronic conditions; reads A$mm_dyads.
f_pairs <- function() {
  dy <- A$mm_dyads |> dplyr::arrange(dplyr::desc(wt_pts)) |> head(15) |> dplyr::mutate(pair = forcats::fct_reorder(pair, wt_pts))
  ggplot2::ggplot(dy, aes(wt_pts, pair)) + geom_col(width = .72, fill = LEAD) + geom_text(aes(label = fmt(wt_pts)), hjust = -0.06, size = 3, colour = "black") +
    scale_x_continuous(labels = short, expand = expansion(c(0, .26))) + labs(x = "Elderly patients with both conditions (weighted)", y = NULL) + th() }

# ---- RQ6: cost ---------------------------------------------------------------------------------------------------------------------
# verified hospital expenditure of the elderly per year; reads A$cost_year; writes H1_cost_year.csv.
f_cost_year <- function() {
  cy <- A$cost_year |> wcsv("H1_cost_year")
  ggplot2::ggplot(cy, aes(yr, total_bil_idr / 1000)) + geom_col(width = .7, fill = LEAD) +
    geom_text(aes(label = formatC(total_bil_idr / 1000, format = "f", digits = 1)), vjust = -0.5, size = 3.1, colour = "black") + yrx() +
    scale_y_continuous(expand = expansion(mult = c(0, .12)), limits = c(0, NA)) + labs(x = NULL, y = "Trillion IDR (verified amount, national projection)") + th() }
# mean verified cost per patient by number of chronic conditions; reads A$cost_by_mm and g3slope (R/08_numbers.R).
f_cost_mm <- function() {
  ggplot2::ggplot(A$cost_by_mm, aes(mm_cat, mean_cost_pp)) + geom_col(width = .6, fill = LEAD) +
    geom_text(aes(label = fmt(mean_cost_pp)), vjust = -0.5, size = 3.1, colour = "black") +
    scale_y_continuous(labels = fmt, expand = expansion(c(0, .16))) + labs(x = "Number of chronic conditions", y = "Mean verified cost per patient (IDR)") + th() }

# ---- RQ7: equity ------------------------------------------------------------------------------------------------------------------
# the 20 provinces with the highest served rate; reads A$served_rate_prov; writes I1_served_rate_prov.csv.
f_served_prov <- function() {
  sr <- A$served_rate_prov |> dplyr::filter(!is.na(rate_per1000)) |> dplyr::arrange(dplyr::desc(rate_per1000)) |> head(20) |>
    dplyr::mutate(prov_name = forcats::fct_reorder(prov_name, rate_per1000)) |> wcsv("I1_served_rate_prov")
  ggplot2::ggplot(sr, aes(rate_per1000, prov_name, fill = island)) + geom_col(width = .72) + geom_text(aes(label = fmt(rate_per1000)), hjust = -0.06, size = 3, colour = "black") +
    scale_fill_manual(values = ISLAND_COLS, name = NULL) + scale_x_continuous(expand = expansion(mult = c(0, .14)), limits = c(0, NA)) +
    labs(x = "Elderly patients per 1,000 elderly members", y = NULL) + th() }
# map of the served rate by province; reads A$served_rate_prov and geo/ through R/arc_map.R.
f_map <- function() {
  source("R/arc_map.R")
  srg <- A$served_rate_prov |> dplyr::filter(!is.na(rate_per1000)) |> dplyr::filter(!grepl("diketahui|unknown", prov_name, ignore.case = TRUE))
  m <- arc_map(srg, region = "prov_name", value = "rate_per1000", level = "province", legend = "per 1,000", palette = "ltc", collapse_papua = TRUE, write = FALSE)
  m$plot + labs(title = NULL, subtitle = NULL, caption = NULL) }
# the 12 provinces with the lowest served rate; reads A$served_rate_prov.
f_deserts <- function() {
  ggplot2::ggplot(DESERTS, aes(reorder(prov_name, -rate_per1000), rate_per1000)) + geom_col(width = .72, fill = LEAD) +
    geom_text(aes(label = format(round(rate_per1000), big.mark = ",")), hjust = -0.12, size = 3, colour = "black") +
    coord_flip() + scale_y_continuous(expand = expansion(c(0, .16))) + labs(x = NULL, y = "Elderly patients per 1,000 elderly members") + th() }
# share ever hospitalised by membership segment; reads SES_J (R/08_numbers.R).
f_ses <- function() {
  ggplot2::ggplot(SES_J, aes(pct_inp, seg_lab)) + geom_col(width = .66, fill = LEAD) + geom_text(aes(label = sprintf("%.1f%%", pct_inp)), hjust = -0.1, size = 3.2, colour = "black") +
    scale_x_continuous(expand = expansion(c(0, .16))) + labs(x = "Share ever hospitalised (%, weighted)", y = NULL) + th() }
