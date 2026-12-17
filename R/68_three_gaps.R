# 68_three_gaps.R - Three disadvantage gaps (absence, attainment, progress), and who makes them
# ---------------------------------------------------------------------------
# Three gaps between disadvantaged and non-disadvantaged pupils, for England and every authority:
#   absence     secondary absence, % of sessions, full year (DfE absence by characteristics,
#               FSM ever 6), disadvantaged minus the rest;
#   attainment  Attainment 8 (KS4 performance, disadvantage status: FSM in the last 6 years or
#               looked after), the rest minus disadvantaged;
#   progress    Progress 8, the rest minus disadvantaged, in grades per subject.
# And a fourth, derived: the gap pupils arrive with, the attainment their KS2 results predict.
# Progress 8 is Attainment 8 over 10 (grades per subject) less the attainment predicted from KS2,
# so the predicted part is A8/10 - P8, and the attainment gap (/10) = arrival gap + progress gap.
# This is approximate: Progress 8 covers only pupils with KS2 results.
# All inputs come from R/67 (data/absence_attainment.rds: $la, the authority by group table, and
# $la_years). Authorities are on their 2018 boundaries; those with fewer than 100 disadvantaged
# pupils at KS4 are left out.
#
# Who makes the gap? Every gap is (the rest) - (disadvantaged). Against England:
#   local gap - England gap = [non-disadvantaged here - non-disadvantaged in England]
#                           - [disadvantaged here - disadvantaged in England]
# Each bracket is written so that positive means 'better than the same group in England' (for
# absence, lower absence is better). The first bracket is the part of a wider gap that comes from
# non-disadvantaged pupils doing better than their England peers, the second the part that comes
# from disadvantaged pupils doing worse than theirs. The two add up exactly.
# Across all authorities: regressing each part on the authority's gap (unweighted, HC1 errors)
# gives the share of the variation in gaps that comes from each group; the two slopes add to 1.
# The same is done for the change since 2018/19 (within each authority, no England comparison).
# Output: data/three_gaps.rds                                Rscript R/68_three_gaps.R
# ---------------------------------------------------------------------------
source(here::here("R", "00_config.R"))
suppressPackageStartupMessages(library(data.table))
AT <- readRDS(here::here("data", "absence_attainment.rds"))

YEARS <- c("201819", "202223", "202324", "202425")
MEAS <- c(absence = "Absence (% of sessions)", a8 = "Attainment 8", p8 = "Progress 8", arrive = "Attainment predicted from KS2")
good <- c(absence = -1, a8 = 1, p8 = 1, arrive = 1)          # +1: higher is better

long_of <- function(d) {                                     # d: area, year, group, absence, a8, p8
  d <- copy(d)[year %in% YEARS][, arrive := a8 / 10 - p8]
  melt(d, id.vars = c("area", "year", "group"), measure.vars = names(MEAS), variable.name = "measure",
       variable.factor = FALSE)[is.finite(value)]
}
ENG <- long_of(as.data.table(AT$la_years)[area == "England"])
LA <- as.data.table(AT$la)[, .(area = la_name, region_name, year, group, pupils, absence, a8, p8)]
keep <- LA[year == "202324" & group == "Disadvantaged" & pupils >= 100, area]
LAL <- long_of(LA[area %in% keep, .(area, year, group, absence, a8, p8)])

# ---- 1. each group against the same group in England ------------------------------------------------
lev <- merge(rbind(LAL, ENG), ENG[, .(year, group, measure, eng = value)], by = c("year", "group", "measure"))
lev[, better := good[measure] * (value - eng)]               # positive = better than England's same group

# ---- 2. the gaps, and how a local gap splits ---------------------------------------------------------
w <- dcast(lev[group != "All pupils"], area + year + measure ~ group, value.var = c("value", "better"))
setnames(w, function(x) sub("_Non-disadvantaged", "_non", sub("_Disadvantaged", "_dis", x)))
w[, gap := good[measure] * (value_non - value_dis)]          # positive = the rest ahead
w <- merge(w, w[area == "England", .(year, measure, eng_gap = gap)], by = c("year", "measure"))
w[, `:=`(excess = gap - eng_gap, from_non = better_non, from_dis = -better_dis)]   # excess = from_non + from_dis
w[, ratio := fifelse(measure == "absence", value_dis / value_non, NA_real_)]
w[area != "England", `:=`(n_las = .N, rank_gap = frank(-gap, ties.method = "min")), by = .(year, measure)]   # 1st = widest
# the mean over the years each measure has (2018/19, 2022/23, 2023/24, and 2024/25 for absence and Attainment 8):
# a single year's split moves with a few hundred disadvantaged pupils' results
avg <- w[, .(years = .N, gap = mean(gap), eng_gap = mean(eng_gap), excess = mean(excess), from_non = mean(from_non), from_dis = mean(from_dis)),
         by = .(area, measure)]

# ---- 3. change since 2018/19 for each group ----------------------------------------------------------
chg <- merge(lev[year != "201819", .(area, group, measure, to = year, v1 = value)],
             lev[year == "201819", .(area, group, measure, v0 = value)], by = c("area", "group", "measure"))
chg[, better := good[measure] * (v1 - v0)]                   # positive = improved
chg_w <- dcast(chg[group != "All pupils"], area + measure + to ~ group, value.var = "better")
setnames(chg_w, c("Disadvantaged", "Non-disadvantaged"), c("better_dis", "better_non"))
chg_w[, `:=`(widen = better_non - better_dis, from_non = better_non, from_dis = -better_dis)]

# ---- 4. across authorities: which group drives the variation? ----------------------------------------
share <- function(d, kind, y) {
  d <- d[area != "England" & is.finite(from_non) & is.finite(from_dis)]
  d[, g := from_non + from_dis]
  rbindlist(lapply(c(from_non = "Non-disadvantaged pupils doing better", from_dis = "Disadvantaged pupils doing worse"), function(p) p) |>
              names() |> lapply(function(v) {
    f <- lm(reformulate("g", v), data = d); V <- sandwich::vcovHC(f, type = "HC1")
    data.table(kind = kind, year = y, part = c(from_non = "Non-disadvantaged pupils doing better", from_dis = "Disadvantaged pupils doing worse")[[v]],
               las = nrow(d), b = coef(f)[["g"]], se = sqrt(V["g", "g"]))
  }))
}
cross <- rbind(
  rbindlist(lapply(split(w, by = c("measure", "year")), function(d) share(d, "Level against England", d$year[1])[, measure := d$measure[1]])),
  rbindlist(lapply(split(chg_w, by = c("measure", "to")), function(d) share(d, "Change since 2018/19", d$to[1])[, measure := d$measure[1]])))
cross[, `:=`(lo = b - 1.96 * se, hi = b + 1.96 * se)]

res <- list(lev = lev, gaps = w, avg = avg, chg = chg, chg_w = chg_w, cross = cross, meas = MEAS, n_las = length(keep), built = Sys.Date())
saveRDS(res, here::here("data", "three_gaps.rds"))

options(width = 220)
A <- c("England", SUSSEX_LAS)
print(w[area %in% A, .(area, year, measure, gap = round(gap, 2), eng_gap = round(eng_gap, 2), excess = round(excess, 2),
                       from_non = round(from_non, 2), from_dis = round(from_dis, 2), rank_gap, n_las)][order(measure, year, area)])
print(avg[area %in% A][order(measure, area)])
print(chg_w[area %in% A, .(area, measure, to, widen = round(widen, 2), from_non = round(from_non, 2), from_dis = round(from_dis, 2))][order(measure, to, area)])
print(cross[, .(kind, measure, year, part, las, b = round(b, 2), lo = round(lo, 2), hi = round(hi, 2))][order(kind, measure, year)])
