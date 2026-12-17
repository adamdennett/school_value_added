# Figures and numbers for the keynote at the East Sussex Annual Attendance
# Conference, 14 January 2027 ("How to Pull the Right Lever").
#
# Every figure is rebuilt from the site's own published-data outputs:
#   data/va_v2.rds              Value Added v2.1 (R/01-R/02)
#   data/v21_candidates.rds     Shapley importance of the VA intake terms (R/v21)
#   data/place_absence.rds      absence against intake, by school and authority (R/04)
#   data/absence_causes.rds     the national expected-absence model (R/15)
#   data/covid_shift.rds        rise since 2018/19, reach, pre-pandemic benchmarks (R/63)
#   data/absence_attainment.rds DfE KS4 and absence by authority and pupil group (R/67)
#   data/three_gaps.rds         the three disadvantage gaps (R/68)
#   data/sussex_lads.rds        Sussex district boundaries (ONS)
# All are school- or authority-level published statistics (DfE, ONS); nothing
# uses pupil-level records.
#
# Output: talks/es_attendance_2027/figures/*.png and talks/es_attendance_2027/numbers.csv
# Run from the repo root: Rscript R/70_keynote_figures.R

suppressMessages({
  source(here::here("R", "site_helpers.R"))
  library(data.table); library(sf)
})

OUT <- here::here("talks", "es_attendance_2027", "figures")
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)

BG <- "#FBF9FD"                        # the slides' light background
ES <- "East Sussex"; LAS3 <- c("East Sussex", "Brighton and Hove", "West Sussex")
G3 <- c(all = "All pupils", disadvantaged = "Disadvantaged", non_disadvantaged = "Non-disadvantaged")
AREA4 <- c("East Sussex" = BPURPLE, "Brighton and Hove" = DPURPLE, "West Sussex" = BLUE, "England" = GREY)
GOOD <- "#1b7837"; POOR <- "#762a83"   # the site's maps: green is better, purple worse

theme_slide <- function(base = 17) {
  theme_note(base) +
    theme(plot.background = element_rect(fill = BG, colour = NA),
          panel.background = element_rect(fill = BG, colour = NA),
          legend.background = element_rect(fill = BG, colour = NA),
          axis.text = element_text(colour = "#4a4458"),
          strip.text = element_text(face = "bold", colour = DPURPLE, size = rel(1.05)),
          legend.position = "top", legend.text = element_text(size = rel(0.95)))
}
save_fig <- function(p, name, w = 12, h = 6.2, dpi = 160) {
  ggsave(file.path(OUT, paste0(name, ".png")), p, width = w, height = h, dpi = dpi, bg = BG)
  message("wrote ", name)
}

NUM <- list()                          # every number the slides quote, with where it came from
num <- function(key, value, source) NUM[[key]] <<- data.table(item = key, value = as.character(value), source = source)

V <- load_va(); W <- va_wide(V)
P <- readRDS(here::here("data", "place_absence.rds"))
W <- merge(as.data.table(W), as.data.table(P$abs_schools), by = "URN", all.x = TRUE)
yrs <- V$spec$years

num("schools_all", V$summary$schools[V$summary$group == "all"], "va_v2.rds summary")
num("years", paste(yl(min(yrs)), yl(max(yrs)), sep = " to "), "va_v2.rds spec")
num("reliability_all", round(V$summary$reliability_4yr[V$summary$group == "all"], 2), "va_v2.rds summary")

# ---------------------------------------------------------------------------
# 1. Expected against actual: most of a school's result is its intake
# ---------------------------------------------------------------------------
va <- as.data.table(V$va)[group %in% names(G3)]
va <- merge(va, W[, .(URN, LANAME)], by = "URN")
va[, g := factor(G3[group], G3)]
va[, area := fifelse(LANAME == ES, ES, "Rest of England")]
r2 <- va[, .(r2 = cor(att8, base)^2), by = g]
for (i in seq_len(nrow(r2))) num(paste0("r2_expected_", names(G3)[i]), round(r2$r2[i], 2), "cor(att8, expected)^2, school means")
p <- ggplot(va[order(area == ES)], aes(base, att8)) +
  geom_abline(slope = 1, intercept = 0, colour = GREY, linetype = "31") +
  geom_point(aes(colour = area, size = area), alpha = 0.75) +
  geom_text(data = r2, aes(x = -Inf, y = Inf, label = sprintf("r\u00b2 = %.2f", r2)),
            hjust = -0.08, vjust = 1.6, colour = DPURPLE, fontface = "bold", size = 5.2) +
  facet_wrap(~ g) +
  scale_colour_manual(values = c("Rest of England" = "#d8d1e4", "East Sussex" = BPURPLE), name = NULL) +
  scale_size_manual(values = c("Rest of England" = 0.9, "East Sussex" = 2.6), name = NULL) +
  coord_equal() +
  labs(x = "Attainment 8 expected from intake and context", y = "Attainment 8 achieved") +
  theme_slide(17)
save_fig(p, "f01_expected_actual", w = 12, h = 5.4)

# ---------------------------------------------------------------------------
# 2. What matters most: Shapley shares of the intake terms, three groups
# ---------------------------------------------------------------------------
IMP <- readRDS(here::here("data", "v21_candidates.rds"))
SHAP_LAB <- c("ks2_c" = "Prior attainment (KS2)", "log(PERCTOT)" = "Absence",
              "log(PTFSM6CLA1A)" = "Disadvantage (FSM6)", "ADMPOL_PT" = "Selective admissions",
              "sen_support" = "SEN support", "z_l4" = "Neighbourhood education", "mobile" = "Pupil mobility",
              "girls_school" = "Single-sex school", "sen_ehcp" = "EHC plans",
              "log(PNUMEAL)" = "English as an additional language", "age16" = "11-16 school")
sh <- as.data.table(IMP$shapley)[spec == "v2.1" & group %in% names(G3)]
sh[, share := 100 * shapley / sum(shapley), by = group]
sh[, lab := SHAP_LAB[term]][, g := factor(G3[group], G3)][, is_abs := term == "log(PERCTOT)"]
for (gg in names(G3)) {
  num(paste0("shap_absence_", gg), round(sh[group == gg & is_abs, share], 1), "v21_candidates.rds shapley, v2.1")
  num(paste0("shap_ks2_", gg), round(sh[group == gg & term == "ks2_c", share], 1), "v21_candidates.rds shapley, v2.1")
  num(paste0("shap_fsm_", gg), round(sh[group == gg & term == "log(PTFSM6CLA1A)", share], 1), "v21_candidates.rds shapley, v2.1")
}
shap_ord <- sh[group == "all"][order(share), lab]
sh[, lab := factor(lab, shap_ord)]
p <- ggplot(sh, aes(share, lab, fill = is_abs)) +
  geom_col(width = 0.72) +
  geom_text(aes(label = sprintf("%.0f%%", share), colour = is_abs), hjust = -0.15, size = 5, fontface = "bold") +
  facet_wrap(~ g) +
  scale_fill_manual(values = c(`TRUE` = BLUE, `FALSE` = LPURPLE), guide = "none") +
  scale_colour_manual(values = c(`TRUE` = BLUE, `FALSE` = DPURPLE), guide = "none") +
  scale_x_continuous(expand = expansion(mult = c(0, 0.22)), breaks = c(0, 10, 20, 30)) +
  labs(x = "Share of the differences in Attainment 8 that intake explains (%)", y = NULL) +
  theme_slide(17) + theme(panel.grid.major.y = element_blank())
save_fig(p, "f02_importance", w = 12, h = 6)

# ---------------------------------------------------------------------------
# 3. What absence takes away, and what a school adds back (national), three groups
# ---------------------------------------------------------------------------
b <- setNames(V$coefs$estimate[V$coefs$term == "log(PERCTOT)"], V$coefs$group[V$coefs$term == "log(PERCTOT)"])
m8 <- setNames(V$summary$mean_att8, V$summary$group)
ab <- quantile(W$absence[!is.na(W$absence)], c(.5, .95), names = FALSE)
num("absence_median_school", round(ab[1], 1), "va_wide latest full-year absence, median school")
num("absence_p95_school", round(ab[2], 1), "va_wide latest full-year absence, 95th percentile")
AT <- rbindlist(lapply(names(G3), function(gg) {
  v <- W[[paste0("va_shrunk_", gg)]]; v <- v[!is.na(v)]
  q <- quantile(v, c(.5, .9), names = FALSE)
  drop <- m8[[gg]] * (exp(b[[gg]] * log(ab[2] / ab[1])) - 1)
  data.table(group = gg, mean = m8[[gg]], drop = drop, climb = q[2] - q[1])
}))
AT[, g := factor(G3[group], G3)][, short := -(drop + climb)][, back := 100 * climb / -drop]
for (i in seq_len(nrow(AT))) {
  num(paste0("addtake_drop_", AT$group[i]), round(AT$drop[i], 1), "national gradient, median to 95th pct absence")
  num(paste0("addtake_climb_", AT$group[i]), round(AT$climb[i], 1), "VA median to top decile")
  num(paste0("addtake_back_pct_", AT$group[i]), round(AT$back[i]), "climb / drop")
}
num("gradient_steeper_dis_vs_non_pct", round(100 * (b[["disadvantaged"]] / b[["non_disadvantaged"]] - 1)), "VA v2.1 log(PERCTOT) coefficients")
ST <- AT[, .(i = 1:3, y0 = c(mean, mean, mean + drop), y1 = c(mean, mean + drop, mean + drop + climb),
             kind = c("start", "Absence takes away", "The school adds back")), by = g]
bars <- ST[kind != "start"]
foot <- c("Average\nschool", "Top 5%\nabsence", "Top 10%\nvalue added")
p <- ggplot() +
  geom_hline(data = AT, aes(yintercept = mean), linetype = "31", colour = GREY) +
  geom_rect(data = bars, aes(xmin = i - 0.36, xmax = i + 0.36, ymin = pmin(y0, y1), ymax = pmax(y0, y1), fill = kind)) +
  geom_point(data = ST[kind == "start"], aes(i, y1), size = 5, colour = DPURPLE) +
  geom_text(data = bars, aes(i, (y0 + y1) / 2, label = sprintf("%+.1f", y1 - y0)), colour = "white", fontface = "bold", size = 5.6) +
  geom_text(data = ST[kind == "start"], aes(i, y1 + 0.9, label = sprintf("%.1f", y1)), colour = DPURPLE, fontface = "bold", size = 5) +
  geom_segment(data = AT, aes(x = 3.48, xend = 3.48, y = mean + drop + climb, yend = mean), colour = BLUE, linewidth = 0.8, arrow = grid::arrow(length = grid::unit(0.18, "cm"), ends = "both")) +
  geom_text(data = AT, aes(x = 3.56, y = mean + (drop + climb) / 2, label = sprintf("still\n%.1f\nshort", short)), colour = BLUE, fontface = "bold", size = 4.6, hjust = 0, lineheight = 0.9) +
  facet_wrap(~ g, scales = "free_y") +
  scale_x_continuous(breaks = 1:3, labels = foot, limits = c(0.5, 4.25)) +
  scale_fill_manual(values = c("Absence takes away" = BLUE, "The school adds back" = DPURPLE), name = NULL) +
  labs(x = NULL, y = "Attainment 8") +
  theme_slide(16) + theme(panel.grid.major.x = element_blank(), axis.text.x = element_text(size = rel(0.78), lineheight = 0.9))
save_fig(p, "f03_add_take", w = 12.5, h = 5.8)

# ---------------------------------------------------------------------------
# 4. The same absence costs disadvantaged pupils more: the gradient
# ---------------------------------------------------------------------------
xs <- seq(5, 15, by = 0.1)
GR <- rbindlist(lapply(names(G3), function(gg)
  data.table(g = factor(G3[[gg]], G3), absence = xs, pct = 100 * (exp(b[[gg]] * log(xs / ab[1])) - 1))))
cut10 <- sapply(names(G3), function(gg) 100 * (exp(b[[gg]] * log(0.9)) - 1))
for (gg in names(G3)) num(paste0("cut10_gain_pct_", gg), round(cut10[[gg]], 1), "exp(b*log(0.9))-1, VA v2.1")
lab_end <- GR[absence == 15]
p <- ggplot(GR, aes(absence, pct, colour = g)) +
  geom_hline(yintercept = 0, colour = GREY) +
  geom_vline(xintercept = ab[1], colour = GREY, linetype = "31") +
  annotate("text", x = ab[1] + 0.15, y = 13, label = sprintf("typical school, %.1f%%", ab[1]), hjust = 0, colour = GREY, size = 4.8) +
  geom_line(linewidth = 1.6) +
  geom_text(data = lab_end, aes(label = sprintf("%s  %+.0f%%", g, pct)), hjust = -0.05, size = 5, fontface = "bold", show.legend = FALSE) +
  scale_colour_manual(values = GROUP_COL, name = NULL) +
  scale_x_continuous(limits = c(5, 19.5), breaks = seq(5, 15, 2.5), labels = function(x) paste0(x, "%")) +
  labs(x = "School's overall absence (full year)", y = "Expected Attainment 8 against a typical school (%)") +
  theme_slide(17) + theme(legend.position = "none")
save_fig(p, "f04_gradient", w = 10, h = 6)

# ---------------------------------------------------------------------------
# 5. Adding value and holding attendance are different things
# ---------------------------------------------------------------------------
PL <- rbindlist(lapply(names(G3), function(gg) W[!is.na(abs_excess) & !is.na(get(paste0("va_shrunk_", gg))),
  .(URN, LANAME, g = factor(G3[[gg]], G3), x = abs_excess, y = get(paste0("va_shrunk_", gg)))]))
PL[, area := fifelse(LANAME == ES, ES, "Rest of England")]
rr <- PL[, .(r = cor(x, y)), by = g]
for (i in seq_len(nrow(rr))) num(paste0("r_va_absexcess_", names(G3)[i]), round(rr$r[i], 2), "cor(VA, absence vs intake), England")
QD <- PL[area == ES, .(both = sum(y > 0 & x <= 0), despite = sum(y > 0 & x > 0),
                       neither = sum(y <= 0 & x > 0), hold = sum(y <= 0 & x <= 0), n = .N), by = g]
for (i in seq_len(nrow(QD))) num(paste0("es_quadrants_", names(G3)[i]),
  sprintf("both %d, VA despite worse attendance %d, below with worse %d, below despite better %d (n %d)",
          QD$both[i], QD$despite[i], QD$neither[i], QD$hold[i], QD$n[i]), "ES schools, VA v2.1 x absence vs intake")
p <- ggplot(PL[order(area == ES)], aes(x, y)) +
  geom_hline(yintercept = 0, colour = GREY) + geom_vline(xintercept = 0, colour = GREY) +
  geom_point(aes(colour = area, size = area), alpha = 0.8) +
  geom_text(data = QD, aes(x = -3.6, y = 11, label = paste0(both, " East Sussex schools\ndo both")), hjust = 0, vjust = 1,
            colour = GOOD, fontface = "bold", size = 4.6, lineheight = 0.9) +
  geom_text(data = rr, aes(x = 5.6, y = -11, label = sprintf("r = %.2f", r)), hjust = 1, colour = GREY, size = 4.6) +
  facet_wrap(~ g) +
  scale_colour_manual(values = c("Rest of England" = "#d8d1e4", "East Sussex" = BPURPLE), name = NULL) +
  scale_size_manual(values = c("Rest of England" = 0.9, "East Sussex" = 3), name = NULL) +
  coord_cartesian(xlim = c(-3.8, 5.8), ylim = c(-11, 11)) +
  labs(x = "Absence against what the intake predicts (percentage points; left is better)",
       y = "Value added (Attainment 8 points)") +
  theme_slide(17)
save_fig(p, "f05_va_vs_attendance", w = 12, h = 5.8)

# ---------------------------------------------------------------------------
# 6. Absence over time: East Sussex, Brighton and Hove, West Sussex, England
# ---------------------------------------------------------------------------
AA <- readRDS(here::here("data", "absence_attainment.rds"))
LY <- as.data.table(AA$la_years)[!is.na(absence) & year != "202021"]   # 2020/21: partial closure, not comparable
LY[, yr := as.integer(substr(year, 1, 4)) + 1L][, g := factor(group, G3)][, area := factor(area, names(AREA4))]
fwrite(LY, file.path(dirname(OUT), "absence_by_area_group.csv"))
le <- LY[yr == max(yr)]
p <- ggplot(LY, aes(yr, absence, colour = area)) +
  geom_line(aes(linetype = area == "England"), linewidth = 1.3) + geom_point(size = 2.4) +
  ggrepel::geom_text_repel(data = le, aes(label = sprintf("%.1f", absence)), nudge_x = 0.5, direction = "y", hjust = 0, size = 4.6, fontface = "bold", show.legend = FALSE, segment.colour = NA, min.segment.length = Inf, box.padding = 0.15) +
  facet_wrap(~ g) +
  scale_colour_manual(values = AREA4, name = NULL) +
  scale_linetype_manual(values = c(`TRUE` = "22", `FALSE` = "solid"), guide = "none") +
  scale_x_continuous(breaks = c(2019, 2021, 2023, 2025), labels = c("18/19", "20/21", "22/23", "24/25"),
                     expand = expansion(mult = c(0.04, 0.16))) +
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  labs(x = NULL, y = "Overall absence, state-funded secondary") +
  theme_slide(17)
save_fig(p, "f06_absence_trend", w = 12, h = 5.6)
for (a in names(AREA4)) for (gg in G3) {
  r <- LY[area == a & group == gg]
  num(paste0("abs_", slug(a), "_", slug(gg), "_first"), round(r[yr == min(yr), absence], 1), paste("absence_attainment.rds la_years", min(r$year)))
  num(paste0("abs_", slug(a), "_", slug(gg), "_last"), round(r[yr == max(yr), absence], 1), paste("absence_attainment.rds la_years", max(r$year)))
}

# ---------------------------------------------------------------------------
# 7. How much is within a school's reach; 8. the pre-pandemic benchmark
# ---------------------------------------------------------------------------
CV <- readRDS(here::here("data", "covid_shift.rds"))
MAG <- as.data.table(CV$mag)
MAG[, what := factor(c("England's rise since 2018/19", "Best quarter of schools for their intake, against the middle",
                       "After a change of trust", "Intake: upper against lower quartile of expected absence")[rep(1:4, 2)],
                     rev(c("England's rise since 2018/19", "Intake: upper against lower quartile of expected absence",
                           "Best quarter of schools for their intake, against the middle", "After a change of trust")))]
MAG[, panel := factor(c(overall = "Overall absence", persistent = "Persistent absence")[outcome], c("Overall absence", "Persistent absence"))]
MAG[, kind := fifelse(grepl("rise|Intake", what), "Outside the school's control", "What schools show they can do")]
for (i in seq_len(nrow(MAG))) num(paste0("reach_", MAG$outcome[i], "_", i), round(MAG$pct[i]), paste("covid_shift.rds mag:", MAG$what[i]))
p <- ggplot(MAG, aes(pct, what, fill = kind)) +
  geom_col(width = 0.62) + geom_vline(xintercept = 0, colour = GREY) +
  geom_text(aes(label = sprintf("%+.0f%%", pct), hjust = ifelse(pct > 0, -0.15, 1.15)), size = 5.2, fontface = "bold", colour = INK) +
  facet_wrap(~ panel) +
  scale_fill_manual(values = c("Outside the school's control" = LPURPLE, "What schools show they can do" = BLUE), name = NULL) +
  scale_x_continuous(expand = expansion(mult = c(0.3, 0.25)), labels = function(x) paste0(x, "%")) +
  scale_y_discrete(labels = function(x) stringr::str_wrap(x, 30)) +
  labs(x = "% of a school's absence", y = NULL) +
  theme_slide(17) + theme(panel.grid.major.y = element_blank())
save_fig(p, "f07_reach", w = 12, h = 5.6)

B <- as.data.table(CV$back)[, .(now_med = 100 * mean(now_med / pre_med), now_q1 = 100 * mean(now_q1 / pre_med)), by = outcome]
OUT_LAB <- c(overall = "Overall absence", persistent = "Persistent absence", unauth = "Unauthorised", severe = "Severe absence", illness = "Illness")
B <- B[outcome %in% names(OUT_LAB)]
B[, measure := factor(OUT_LAB[outcome], rev(OUT_LAB))]
for (i in seq_len(nrow(B))) num(paste0("precovid_", B$outcome[i]), sprintf("median now %.0f, top quarter now %.0f", B$now_med[i], B$now_q1[i]), "covid_shift.rds back; pre-pandemic median = 100")
BL <- melt(B, id.vars = c("outcome", "measure"))
BL[, what := factor(c(now_med = "Similar schools' median now", now_q1 = "Their top quarter now (the 'realistic' target)")[as.character(variable)],
                    c("Similar schools' median now", "Their top quarter now (the 'realistic' target)"))]
p <- ggplot(B, aes(y = measure)) +
  geom_vline(xintercept = 100, colour = GREY, linewidth = 0.6) +
  geom_segment(aes(x = 100, xend = now_med, yend = measure), colour = "#e4dcef", linewidth = 3) +
  geom_point(data = BL, aes(x = value, colour = what), size = 5) +
  geom_text(data = BL, aes(x = value, label = round(value), colour = what), vjust = -1.1, size = 4.8, fontface = "bold", show.legend = FALSE) +
  annotate("text", x = 102, y = 0.35, label = "100 = the same similar schools before the pandemic", hjust = 0, size = 4.4, colour = GREY) +
  scale_colour_manual(values = c("Similar schools' median now" = DPURPLE, "Their top quarter now (the 'realistic' target)" = BLUE), name = NULL) +
  scale_x_continuous(limits = c(95, NA), expand = expansion(mult = c(0, 0.06))) +
  scale_y_discrete(expand = expansion(add = c(1, 0.7))) +
  labs(x = "Absence, the same 20 similar schools before the pandemic = 100", y = NULL) +
  theme_slide(17) + theme(panel.grid.major.y = element_blank())
save_fig(p, "f08_precovid", w = 11, h = 5.6)

# ---------------------------------------------------------------------------
# 9. What predicts a school's absence (national expected-absence model)
# ---------------------------------------------------------------------------
A <- readRDS(here::here("data", "absence_causes.rds"))
AS <- as.data.table(A$shapley)[outcome %in% c("overall", "persistent", "unauth", "illness")]
AS[, out := factor(c(overall = "Overall", persistent = "Persistent", unauth = "Unauthorised", illness = "Illness")[outcome],
                   c("Overall", "Persistent", "Unauthorised", "Illness"))]
AS[, pp := 100 * shapley][group == "The school", group := "School type (mostly selective admissions)"]
gord <- AS[outcome == "overall"][order(pp), group]
AS[, grp := factor(group, gord)]
R2 <- unique(AS[, .(out, r2 = 100 * r2_full)])
for (i in seq_len(nrow(R2))) num(paste0("absmodel_r2_", R2$out[i]), round(R2$r2[i]), "absence_causes.rds shapley r2_full, 2025/26 autumn+spring")
for (gg in unique(AS$group)) num(paste0("absmodel_overall_", slug(gg)), round(AS[outcome == "overall" & group == gg, pp], 1), "absence_causes.rds shapley, overall")
sp <- as.data.table(A$school_spread)
for (o in c("overall", "persistent", "unauth", "severe")) {
  num(paste0("spread_iqr_", o), round(sp[outcome == o, iqr_pct]), "absence_causes.rds school_spread: quarter from top vs bottom, same intake, same LA")
  num(paste0("spread_r_years_", o), round(sp[outcome == o, r_years], 2), "absence_causes.rds school_spread: correlation 2025/26 with 2024/25")
}
p <- ggplot(AS, aes(out, grp, fill = pp)) +
  geom_tile(colour = BG, linewidth = 1.4) +
  geom_text(aes(label = sprintf("%.0f", pp), colour = pp > 9), size = 5.6, fontface = "bold") +
  geom_text(data = R2, aes(out, 0.15, label = sprintf("Total: %.0f%%", r2)), inherit.aes = FALSE, colour = DPURPLE, fontface = "bold", size = 5) +
  scale_fill_gradient(low = PPURPLE, high = DPURPLE, guide = "none") +
  scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = INK), guide = "none") +
  scale_x_discrete(position = "top") +
  scale_y_discrete(expand = expansion(add = c(1, 0.5))) +
  labs(x = NULL, y = NULL) +
  theme_slide(17) + theme(panel.grid = element_blank(), axis.text.x.top = element_text(face = "bold", colour = DPURPLE, size = rel(1.1)))
save_fig(p, "f09_absence_model", w = 10, h = 6)

# ---------------------------------------------------------------------------
# 10. Sussex map: value added and absence against intake, school by school
# ---------------------------------------------------------------------------
L <- readRDS(here::here("data", "sussex_lads.rds"))
LA_OUT <- L |> dplyr::group_by(la) |> dplyr::summarise(.groups = "drop")
SX <- W[LANAME %in% LAS3 & !is.na(lon)]
pts <- st_as_sf(SX, coords = c("lon", "lat"), crs = 4326)
mk <- function(v, title, lim, lab_lo, lab_hi) {
  pts$v <- pmax(pmin(pts[[v]], lim), -lim)
  ggplot() +
    geom_sf(data = L, fill = "#f1ecf7", colour = "white", linewidth = 0.5) +
    geom_sf(data = LA_OUT, fill = NA, colour = DPURPLE, linewidth = 0.7) +
    geom_sf(data = pts[order(abs(pts$v)), ], aes(fill = v, size = pupils), shape = 21, colour = "white", stroke = 0.4) +
    scale_fill_gradient2(low = if (v == "abs_excess") GOOD else POOR, mid = "#f4f1f6", high = if (v == "abs_excess") POOR else GOOD,
                         midpoint = 0, limits = c(-lim, lim), name = NULL, breaks = c(-lim, 0, lim), labels = c(lab_lo, "as expected", lab_hi)) +
    scale_size(range = c(2.2, 7), guide = "none") +
    labs(title = title) +
    theme_void(base_size = 17) +
    theme(plot.background = element_rect(fill = BG, colour = NA), legend.position = "bottom",
          legend.key.width = unit(2.4, "cm"), plot.title = element_text(face = "bold", colour = DPURPLE, hjust = 0.02))
}
m1 <- mk("va_shrunk_all", "Value added, all pupils", 5, "below", "above")
m2 <- mk("abs_excess", "Absence against what the intake predicts", 3, "lower", "higher")
ggsave(file.path(OUT, "f10a_map_va.png"), m1, width = 9, height = 5.4, dpi = 160, bg = BG)
ggsave(file.path(OUT, "f10b_map_absence.png"), m2, width = 9, height = 5.4, dpi = 160, bg = BG)

# ---------------------------------------------------------------------------
# 11. Why East Sussex's results trail England's: the decomposition, three groups
# ---------------------------------------------------------------------------
DC <- as.data.table(decompose(V, W[LANAME == ES, URN], ES))
keep <- c("Absence", "Prior attainment (KS2)", "English as an additional language", "Neighbourhood education")
# Value added against England is the region, authority and school effects together: the region is
# shown on its own (the South East), the authority and school effects as what East Sussex's schools add
DC[, comp := fifelse(component %in% keep, component, fifelse(component == "Region", "Region (the South East)",
             fifelse(component %in% c("Local authority", "Unexplained (school)"), "Unexplained (school)", "Everything else")))]
DC <- DC[, .(points = sum(points)), by = .(group, comp)]
DC[comp == "Unexplained (school)", comp := "East Sussex's schools (authority and school effects)"]
DC[, g := factor(group, G3)]
cord <- DC[group == "All pupils"][order(-points), comp]
DC[, comp := factor(comp, cord)]
DC[, fillk := fifelse(comp == "Absence", "Absence", fifelse(grepl("^East Sussex", comp), "Schools", "Other"))]
tot <- DC[, .(total = sum(points)), by = g]
DC <- merge(DC, tot, by = "g")
DC[, g := factor(sprintf("%s\n%.1f points below England", g, -total), sprintf("%s\n%.1f points below England", G3, -tot$total[match(G3, tot$g)]))]
for (i in seq_len(nrow(tot))) num(paste0("es_gap_total_", slug(as.character(tot$g[i]))), round(tot$total[i], 1), "decompose(): ES A8 against England")
for (i in which(DC$comp %in% c("Absence", "East Sussex's schools (authority and school effects)", "Prior attainment (KS2)", "Region (the South East)")))
  num(paste0("es_decomp_", slug(as.character(DC$g[i])), "_", slug(as.character(DC$comp[i]))), round(DC$points[i], 2), "decompose()")
p <- ggplot(DC, aes(points, comp, fill = fillk)) +
  geom_vline(xintercept = 0, colour = GREY) +
  geom_col(width = 0.7) +
  geom_text(aes(label = sprintf("%+.1f", points), hjust = ifelse(points < 0, 1.15, -0.2)), size = 5, fontface = "bold", colour = INK) +
  facet_wrap(~ g) +
  scale_fill_manual(values = c(Absence = BLUE, Schools = DPURPLE, Other = LPURPLE), guide = "none") +
  scale_x_continuous(expand = expansion(mult = c(0.32, 0.3))) +
  scale_y_discrete(limits = rev, labels = function(x) stringr::str_wrap(x, 24)) +
  labs(x = "Attainment 8 points against England, 2021/22 to 2024/25", y = NULL) +
  theme_slide(17) + theme(panel.grid.major.y = element_blank())
save_fig(p, "f11_es_decomp", w = 12.5, h = 6.2)

# ---------------------------------------------------------------------------
# 12. What absence moves, and what the schools move, in each authority
# ---------------------------------------------------------------------------
ab_eng <- mean(W$absence, na.rm = TRUE)
num("absence_england_mean_school", round(ab_eng, 1), "va_wide latest full-year absence, mean of schools")
AM <- rbindlist(lapply(LAS3, function(a) rbindlist(lapply(names(G3), function(gg) {
  ww <- W[LANAME == a]; x <- mean(ww$absence, na.rm = TRUE)
  data.table(area = a, g = factor(G3[[gg]], G3), absence = x,
             `What absence moves` = m8[[gg]] * (exp(b[[gg]] * log(x / ab_eng)) - 1),
             `What the schools move` = mean(ww[[paste0("va_shrunk_", gg)]], na.rm = TRUE))
}))))
for (i in seq_len(nrow(AM))) {
  num(paste0("am_abs_", slug(AM$area[i]), "_", slug(as.character(AM$g[i]))), round(AM$`What absence moves`[i], 1), "national gradient at area mean absence vs England")
  num(paste0("am_va_", slug(AM$area[i]), "_", slug(as.character(AM$g[i]))), round(AM$`What the schools move`[i], 1), "mean VA v2.1")
  num(paste0("am_absence_", slug(AM$area[i])), round(AM$absence[i], 1), "mean of schools, latest full year")
}
AML <- melt(AM, id.vars = c("area", "g", "absence"), variable.name = "part", value.name = "pts")
AML[, area := factor(area, rev(LAS3))]
p <- ggplot(AML, aes(pts, area, fill = part)) +
  geom_vline(xintercept = 0, colour = GREY, linetype = "31") +
  geom_col(position = position_dodge(width = 0.78), width = 0.7) +
  geom_text(aes(label = sprintf("%+.1f", pts), hjust = ifelse(pts < 0, 1.15, -0.2)),
            position = position_dodge(width = 0.78), size = 4.8, fontface = "bold", colour = INK) +
  facet_wrap(~ g) +
  scale_fill_manual(values = c("What absence moves" = BLUE, "What the schools move" = DPURPLE), name = NULL) +
  scale_x_continuous(expand = expansion(mult = 0.3)) +
  labs(x = "Attainment 8 points against England", y = NULL) +
  theme_slide(17) + theme(panel.grid.major.y = element_blank())
save_fig(p, "f12_area_add_take", w = 12, h = 5)

# ---------------------------------------------------------------------------
# 13. Who makes the gap: each group against the same group in England (average over the years)
# ---------------------------------------------------------------------------
TG <- readRDS(here::here("data", "three_gaps.rds"))
LV <- as.data.table(TG$lev)[area %in% LAS3 & measure %in% c("absence", "a8", "arrive", "p8")]
LV <- LV[, .(better = mean(better), years = .N), by = .(area, group, measure)]
LV[, m := factor(GAP_M_SHORT[measure], GAP_M_SHORT[GAP_M_ORD])][, area := factor(area, rev(LAS3))][, group := factor(group, G3)]
SEG <- dcast(LV[group != "All pupils"], area + m ~ group, value.var = "better")
setnames(SEG, c("Disadvantaged", "Non-disadvantaged"), c("x", "xend"))
for (i in seq_len(nrow(LV))) num(paste0("gapsplit_", slug(as.character(LV$area[i])), "_", LV$measure[i], "_", slug(as.character(LV$group[i]))),
                                 round(LV$better[i], 2), "three_gaps.rds lev, mean over years; + = better than same group in England")
p <- ggplot(LV, aes(better, area)) +
  geom_vline(xintercept = 0, colour = GREY) +
  geom_segment(data = SEG, aes(x = x, xend = xend, y = area, yend = area), colour = LIGHT, linewidth = 3) +
  geom_point(aes(colour = group), size = 5) +
  facet_wrap(~ m, nrow = 1, scales = "free_x") +
  scale_colour_manual(values = GROUP_COL, name = NULL) +
  scale_x_continuous(breaks = scales::breaks_pretty(3)) +
  labs(x = "Better (+) or worse (-) than the same group in England, average of the years", y = NULL) +
  theme_slide(17) + theme(panel.grid.major.y = element_blank(), panel.spacing.x = unit(1.4, "lines"))
save_fig(p, "f13_gap_split", w = 12.5, h = 4.6)

# ---------------------------------------------------------------------------
# 14. The disadvantage absence gap: how far it widened, every authority
# ---------------------------------------------------------------------------
AB <- as.data.table(TG$lev)[measure == "absence" & group %in% c("Disadvantaged", "Non-disadvantaged") & year %in% c("201819", "202425")]
GW <- dcast(AB, area + year ~ group, value.var = "value")[, gap := Disadvantaged - `Non-disadvantaged`]
GW <- dcast(GW, area ~ year, value.var = "gap")[!is.na(`201819`) & !is.na(`202425`)]
GW[, widen := `202425` - `201819`]
eng_w <- GW[area == "England", widen]
GW <- GW[area != "England"][order(-widen)][, rank := .I]
nl <- nrow(GW)
num("n_las_gap_widening", nl, "three_gaps.rds lev, authorities with both years")
num("england_abs_gap_widening", round(eng_w, 1), "three_gaps.rds lev")
for (a in LAS3) {
  num(paste0("abs_gap_widen_", slug(a)), round(GW[area == a, widen], 1), "three_gaps.rds lev, 2018/19 to 2024/25")
  num(paste0("abs_gap_widen_rank_", slug(a)), GW[area == a, rank], paste("of", nl, "; 1 = widened most"))
}
# The gap over time, and how far it moved in the latest year
GT <- as.data.table(TG$lev)[measure == "absence" & group %in% c("Disadvantaged", "Non-disadvantaged")]
GT <- dcast(GT, area + year ~ group, value.var = "value")[, gap := Disadvantaged - `Non-disadvantaged`]
LY1 <- dcast(GT[year %in% c("202324", "202425")], area ~ year, value.var = "gap")[!is.na(`202324`) & !is.na(`202425`)]
LY1[, change := `202425` - `202324`]
LY1o <- LY1[area != "England"][order(change)][, rank_narrow := .I]
for (a in c(LAS3, "England")) {
  for (y in unique(GT$year)) num(paste0("abs_gap_", slug(a), "_", y), round(GT[area == a & year == y, gap], 1), "three_gaps.rds lev, disadvantaged minus non-disadvantaged absence")
  num(paste0("abs_gap_change_2425_", slug(a)), round(LY1[area == a, change], 1), "three_gaps.rds lev, 2023/24 to 2024/25")
  if (a != "England") num(paste0("abs_gap_narrow_rank_2425_", slug(a)), LY1o[area == a, rank_narrow], paste("of", nrow(LY1o), "; 1 = narrowed most in 2024/25"))
}
GT <- GT[area %in% names(AREA4)][, area := factor(area, names(AREA4))][, yr := as.integer(substr(year, 1, 4)) + 1L]
p <- ggplot(GT, aes(yr, gap, colour = area)) +
  annotate("rect", xmin = 2019.6, xmax = 2022.4, ymin = -Inf, ymax = Inf, fill = "#efeaf5") +
  annotate("text", x = 2021, y = 1.2, label = "pandemic years\nnot in this series", colour = GREY, size = 4.2, lineheight = 0.9) +
  geom_line(aes(linetype = area == "England"), linewidth = 1.5) + geom_point(size = 3.2) +
  ggrepel::geom_text_repel(data = GT[yr == max(yr)], aes(label = sprintf("%s  %.1f", area, gap)), nudge_x = 0.15, direction = "y", hjust = 0, size = 4.9, fontface = "bold", show.legend = FALSE, segment.colour = NA, min.segment.length = Inf, box.padding = 0.25) +
  scale_colour_manual(values = AREA4, guide = "none") +
  scale_linetype_manual(values = c(`TRUE` = "22", `FALSE` = "solid"), guide = "none") +
  scale_x_continuous(breaks = c(2019, 2023, 2024, 2025), labels = c("2018/19", "2022/23", "2023/24", "2024/25"),
                     limits = c(2018.8, 2026.6)) +
  scale_y_continuous(limits = c(0, NA)) +
  labs(x = NULL, y = "Disadvantaged minus other pupils'\nabsence (percentage points)") +
  theme_slide(17) + theme(panel.grid.minor = element_blank())
save_fig(p, "f14_gap_widening", w = 11, h = 5.4)

# ---------------------------------------------------------------------------
# Days: what the reach is worth in an East Sussex school
# ---------------------------------------------------------------------------
es_abs <- AM[area == ES & g == "All pupils", absence]
best_q <- MAG[outcome == "overall" & grepl("Best quarter", what), pct]
days <- 190 * es_abs / 100
num("es_days_missed_per_pupil", round(days, 1), "190 days x ES mean school absence")
num("es_best_quarter_days_saved", round(days * -best_q / 100, 1), "days x best-quarter-vs-middle %")
for (gg in names(G3)) num(paste0("best_quarter_gain_pct_", gg), round(100 * (exp(b[[gg]] * log(1 + best_q / 100)) - 1), 1), "VA gradient at the best-quarter cut")

fwrite(rbindlist(NUM), here::here("talks", "es_attendance_2027", "numbers.csv"))
message("numbers: ", length(NUM))
