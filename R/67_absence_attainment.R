# 67_absence_attainment.R - Did the rise in absence cost attainment, and did it stall grade inflation?
# ---------------------------------------------------------------------------
# GCSE grades are set each year by Ofqual's comparable outcomes (since 2010/11, carried into the
# reformed 9-1 GCSEs of 2017 to 2020): the national grade distribution is tied to the cohort's KS2
# prior attainment, so a national change in what pupils know barely shows in national grades.
# Three ways round that:
#   1. National series, for the timing. DfE secondary absence (full year, 2006/07 to 2024/25,
#      Pupil absence in schools in England, 'Absence sessions by reason', EES API data set
#      019d209b-b031-7497-8205-af255b581d91); GCSE grades, all subjects, % at 9-7/A*-A and
#      9-4/A*-C, 2009/10 to 2025/26 (Key stage 4 performance, 'Subject timeseries data',
#      1ae39901-dc7f-3870-b08a-d398a5ecd5c4); the disadvantage gap index, 2010/11 to 2025/26,
#      which ranks pupils and so is unmoved by grading ('Disadvantaged gap data',
#      18e39901-f753-4d74-be23-064fce842619); Attainment 8 and Progress 8 by disadvantage,
#      2018/19 to 2025/26 ('All state-funded pupil characteristics and geography data',
#      b3e19901-5d2b-b676-bb4c-e60937d74725). And Ofqual's National Reference Test (NRT), a
#      test of year 11 English and maths taken every February/March since 2017 that measures
#      real changes in performance: % at or above grades 4, 5 and 7, NFER's 2026 results
#      digest (typed in below from that publication).
#   2. Local authorities, three pupil groups. The change in Attainment 8 and Progress 8 from
#      2018/19 to 2022/23 and 2023/24 (and Attainment 8 to 2024/25) for all, disadvantaged and
#      non-disadvantaged pupils, on the change in the same group's secondary absence (full
#      year, DfE absence by characteristics, FSM ever 6), with region, weighted by pupils.
#      And within each authority, disadvantaged against non-disadvantaged pupils (authority
#      fixed effects): grading, and anything else common to an authority, cancels out.
#   3. Schools. Progress 8 (all, disadvantaged, non-disadvantaged) in 2021/22, 2022/23 and
#      2023/24 on the school's absence that year (autumn and spring, R/09's panel), with school
#      and year fixed effects, errors clustered by school: does a school's absence rising go
#      with its pupils' progress falling? And across schools in 2023/24, with intake.
#   4. Local view, for the Sussex area pages: every authority's widening progress gap against what its
#      widening absence gap predicts at the national within-authority rate, and the within-school slope
#      for each Sussex area's schools against the rest of England.
# Absence is the whole school's (years 7 to 11), not only the exam cohort's.
# Output: data/absence_attainment.rds                    Rscript R/67_absence_attainment.R
# ---------------------------------------------------------------------------
source(here::here("R", "00_config.R"))
suppressPackageStartupMessages(library(data.table))
num <- function(x) suppressWarnings(as.numeric(x))
TS <- here::here("data-raw", "ees", "ks4_timeseries"); dir.create(TS, showWarnings = FALSE, recursive = TRUE)
api <- function(id, f) { f <- file.path(TS, f)
  if (!file.exists(f)) download.file(sprintf("https://api.education.gov.uk/statistics/v1/data-sets/%s/csv", id), f, mode = "wb", quiet = TRUE)
  as.data.table(readr::read_csv(f, col_types = readr::cols(.default = "c"), progress = FALSE)) }

# ---- 1. national series ------------------------------------------------------------------------------
ab <- api("019d209b-b031-7497-8205-af255b581d91", "absence_by_reason_2006-07_2024-25.csv.gz")
abs_nat <- ab[geographic_level == "National" & phase_type_grouping == "State-funded secondary" &
                attendance_reason %in% c("Overall absence", "Illness (i)", "All unauthorised"),
              .(year = time_period, what = attendance_reason, pct = num(session_percent))]
sj <- api("1ae39901-dc7f-3870-b08a-d398a5ecd5c4", "subject_timeseries_2009-10_2025-26.csv.gz")
grades <- sj[subject == "All Subjects" & sex == "Total" & establishment_type_group == "All schools" & qualification_type == "GCSE" &
               grade %in% c("9 to 7 / A* to A", "9 to 4 / A* to C"), .(year = time_period, grade, pct = num(percentage_achieving))]
gap <- api("18e39901-f753-4d74-be23-064fce842619", "disadvantage_gap_2010-11_2025-26.csv.gz")[, .(year = time_period, version, gap = num(disadvantage_gap_index))]
K <- api("b3e19901-5d2b-b676-bb4c-e60937d74725", "ks4_characteristics_geography_2009-10_2024-25.csv.gz")
K <- K[establishment_type_group == "All state-funded" & breakdown_topic %in% c("Total", "Disadvantage status") &
         geographic_level %in% c("National", "Local authority"),
       .(year = time_period, level = geographic_level, la_name, region_name, version,
         group = fifelse(breakdown_topic == "Total", "All pupils", fifelse(disadvantage_status == "Disadvantaged", "Disadvantaged", "Non-disadvantaged")),
         pupils = num(pupil_count), a8 = num(attainment8_average), p8 = num(progress8_average), em4 = num(engmath_94_percent))]
ks4_nat <- K[level == "National"]

# year-11 English and maths, % at or above grade: NFER, National Reference Test results digest 2026 (gov.uk)
NRT <- data.table(year = 2017:2026,
  eng4 = c(69.9, 69.3, 66.0, 68.3, 67.6, 65.8, 66.1, 65.1, 66.9, 66.1), eng5 = c(53.3, 53.5, 50.2, 52.8, 53.2, 50.1, 50.8, 49.1, 51.8, 50.3),
  eng7 = c(16.8, 17.4, 16.7, 18.4, 19.8, 17.2, 17.5, 16.2, 18.3, 17.6),
  eng4_lo = c(68.3, 67.6, 64.4, 66.7, 65.6, 64.1, 64.4, 63.4, 65.3, 64.6), eng4_hi = c(71.5, 71.0, 67.7, 69.9, 69.6, 67.6, 67.9, 66.8, 68.6, 67.6),
  mat4 = c(70.7, 73.3, 73.2, 74.5, 70.2, 71.6, 70.1, 70.8, 70.8, 71.6), mat5 = c(49.7, 52.4, 51.8, 54.9, 49.9, 50.3, 48.8, 50.3, 50.7, 51.4),
  mat7 = c(19.9, 21.6, 22.6, 24.4, 21.9, 21.2, 20.0, 22.3, 22.2, 23.9),
  mat4_lo = c(69.3, 71.9, 71.8, 73.2, 68.3, 70.1, 68.6, 69.3, 69.5, 70.2), mat4_hi = c(72.1, 74.7, 74.6, 75.9, 72.2, 73.1, 71.5, 72.3, 72.2, 73.0))

# absence by disadvantage, secondary, full year (national and local authority)
E <- fread(here::here("data-raw", "ees", "ees_absence_characteristics.csv"), colClasses = "character",
           select = c("time_period", "geographic_level", "la_name", "education_phase", "breakdown_topic", "breakdown",
                      "sess_possible", "sess_overall", "enrolments"))
E <- E[education_phase == "State-funded secondary" & geographic_level %in% c("National", "Local authority") &
         (breakdown_topic == "Total" | (breakdown_topic == "FSM ever 6" & breakdown %in% c("FSM eligible in last 6 years", "FSM not eligible in last 6 years")))]
E[, group := fcase(breakdown == "Total", "All pupils", breakdown == "FSM eligible in last 6 years", "Disadvantaged", default = "Non-disadvantaged")]
la_2018 <- function(la) fcase(la %in% c("Cumberland", "Westmorland and Furness"), "Cumbria",
                              la %in% c("North Northamptonshire", "West Northamptonshire"), "Northamptonshire",
                              la %in% c("Bournemouth", "Poole"), "Bournemouth, Christchurch and Poole", default = la)
E <- E[, .(poss = sum(num(sess_possible)), sess = sum(num(sess_overall)), enr = sum(num(enrolments))),
       by = .(year = time_period, level = geographic_level, la_name = la_2018(la_name), group)][, absence := 100 * sess / poss]
abs_grp_nat <- E[level == "National", .(year, group, absence)]

# ---- 2. local authorities: change since 2018/19, three groups --------------------------------------------
KL <- K[level == "Local authority", .(pupils = sum(pupils), a8 = weighted.mean(a8, pupils), p8 = weighted.mean(p8, pupils),
                                       region_name = region_name[1]), by = .(year, la_name = la_2018(la_name), group)]
L <- merge(KL, E[level == "Local authority", .(year, la_name, group, absence, enr)], by = c("year", "la_name", "group"))
base <- L[year == "201819", .(la_name, group, a8_0 = a8, p8_0 = p8, abs_0 = absence, w = pupils)]
TO <- list(c("a8", "202223"), c("a8", "202324"), c("a8", "202425"), c("p8", "202223"), c("p8", "202324"))
la_fit <- rbindlist(lapply(TO, function(z) {
  m <- z[1]; t <- z[2]
  d <- merge(L[year == t, .(la_name, group, region_name, y1 = get(m), abs_1 = absence)], base, by = c("la_name", "group"))
  d[, `:=`(dy = y1 - get(paste0(m, "_0")), dabs = abs_1 - abs_0)]
  d <- d[is.finite(dy) & is.finite(dabs) & w >= 100]
  per_group <- rbindlist(lapply(c("All pupils", "Disadvantaged", "Non-disadvantaged"), function(g) {
    x <- d[group == g]; f <- lm(dy ~ dabs + region_name, data = x, weights = w); V <- sandwich::vcovHC(f, type = "HC1")
    data.table(measure = m, to = t, model = g, las = nrow(x), mean_dy = weighted.mean(x$dy, x$w), mean_dabs = weighted.mean(x$dabs, x$w),
               b = coef(f)[["dabs"]], se = sqrt(V["dabs", "dabs"]))
  }))
  x <- d[group != "All pupils"]                                    # within each authority: disadvantaged against the rest
  f <- lm(dy ~ dabs + group + la_name, data = x, weights = w); V <- sandwich::vcovCL(f, cluster = ~la_name, type = "HC1")
  rbind(per_group, data.table(measure = m, to = t, model = "Within authority, disadvantaged against the rest", las = uniqueN(x$la_name),
                              mean_dy = NA_real_, mean_dabs = NA_real_, b = coef(f)[["dabs"]], se = sqrt(V["dabs", "dabs"])))
}))
la_fit[, `:=`(lo = b - 1.96 * se, hi = b + 1.96 * se)]

# ---- 3. schools: Progress 8 and the school's own absence -----------------------------------------------
A9 <- readRDS(here::here("data", "absence_change.rds"))
S9 <- as.data.table(A9$series)[, .(URN = as.integer(URN), tp = as.integer(tp), absence = overall)]
P <- as.data.table(readRDS(here::here("data", "panel_data.rds")))[
  , .(URN = as.integer(URN), tp = as.integer(time_period), p8 = num(P8MEA), p8_dis = num(P8MEA_FSM6CLA1A), p8_non = num(P8MEA_NFSM6CLA1A),
      a8 = num(ATT8SCR), pupils = num(TPUP), ks2_c, fsm6 = num(PTFSM6CLA1A), eal = num(PNUMEAL))]
P <- merge(P[tp %in% c(202122L, 202223L, 202324L)], S9, by = c("URN", "tp"))
P <- P[is.finite(absence) & is.finite(pupils) & pupils >= 20]
sch_fe <- rbindlist(lapply(c(p8 = "All pupils", p8_dis = "Disadvantaged", p8_non = "Non-disadvantaged") |> names(), function(v) {
  x <- P[is.finite(get(v))][, n := .N, by = URN][n >= 2]
  f <- lm(reformulate(c("absence", "factor(URN)", "factor(tp)"), v), data = x)
  V <- sandwich::vcovCL(f, cluster = ~URN, type = "HC1")
  data.table(model = "Within school, 2021/22 to 2023/24", group = c(p8 = "All pupils", p8_dis = "Disadvantaged", p8_non = "Non-disadvantaged")[[v]],
             schools = uniqueN(x$URN), obs = nrow(x), b = coef(f)[["absence"]], se = sqrt(V["absence", "absence"]))
}))
sch_x <- rbindlist(lapply(c("p8", "p8_dis", "p8_non"), function(v) {
  x <- P[tp == 202324L & is.finite(get(v)) & is.finite(ks2_c) & is.finite(fsm6) & is.finite(eal)]
  f <- lm(reformulate(c("absence", "fsm6", "eal"), v), data = x)
  V <- sandwich::vcovHC(f, type = "HC1")
  data.table(model = "Across schools, 2023/24, with disadvantage and EAL", group = c(p8 = "All pupils", p8_dis = "Disadvantaged", p8_non = "Non-disadvantaged")[[v]],
             schools = nrow(x), obs = nrow(x), b = coef(f)[["absence"]], se = sqrt(V["absence", "absence"]))
}))
sch_fit <- rbind(sch_fe, sch_x)[, `:=`(lo = b - 1.96 * se, hi = b + 1.96 * se)]

# ---- 4. what the national rise in absence would imply ---------------------------------------------------
# Progress 8 is in grades per subject: x10 gives Attainment 8 points (8 subjects, English and maths double).
d_abs <- abs_nat[what == "Overall absence" & year == "202324", pct] - abs_nat[what == "Overall absence" & year == "201819", pct]
implied <- rbind(
  la_fit[measure == "p8" & to == "202324", .(source = model, b_p8 = b, lo = lo, hi = hi)],
  sch_fit[group == "All pupils", .(source = model, b_p8 = b, lo = lo, hi = hi)])
implied[, `:=`(d_abs = d_abs, a8 = 10 * b_p8 * d_abs, a8_lo = 10 * lo * d_abs, a8_hi = 10 * hi * d_abs)]

# ---- 5. local view (Sussex area pages) ------------------------------------------------------------------
# (a) Every authority: how far the progress gap (disadvantaged minus the rest) widened from 2018/19,
#     against what the national within-authority rate predicts from the widening of its absence gap.
#     The residual says whether the gap widened more (negative) or less than the absence would predict.
gap_of <- function(t, b, lo, hi) {
  g <- dcast(L[year %in% c("201819", t) & group != "All pupils"], la_name + region_name ~ group + year, value.var = c("absence", "p8", "pupils"))
  setnames(g, function(x) sub(paste0("_", t, "$"), "_1", sub("_201819$", "_0", sub("Non-disadvantaged", "non", sub("Disadvantaged", "dis", x)))))
  g <- g[is.finite(p8_dis_0) & is.finite(p8_dis_1) & pupils_dis_1 >= 100]
  g[, `:=`(to = t, dabs_dis = absence_dis_1 - absence_dis_0, dabs_non = absence_non_1 - absence_non_0,
           dp8_dis = p8_dis_1 - p8_dis_0, dp8_non = p8_non_1 - p8_non_0)]
  g[, `:=`(dabs_gap = dabs_dis - dabs_non, dp8_gap = dp8_dis - dp8_non)]
  g[, `:=`(pred = b * dabs_gap, pred_lo = hi * dabs_gap, pred_hi = lo * dabs_gap)][, resid := dp8_gap - pred]
  g[, `:=`(n_las = .N, rank_dabs_gap = frank(-dabs_gap, ties.method = "min"), rank_resid = frank(resid, ties.method = "min"), sd_resid = sd(resid))]
  g[]
}
la_gap <- rbindlist(lapply(c("202223", "202324"), function(t) {
  z <- la_fit[measure == "p8" & to == t & grepl("^Within", model)]; gap_of(t, z$b, z$lo, z$hi) }))
nat_gap <- rbindlist(lapply(c("202223", "202324"), function(t) {
  z <- la_fit[measure == "p8" & to == t & grepl("^Within", model)]
  p <- function(y, g) ks4_nat[year == y & group == g, p8]; a <- function(y, g) abs_grp_nat[year == y & group == g, absence]
  dg <- (a(t, "Disadvantaged") - a("201819", "Disadvantaged")) - (a(t, "Non-disadvantaged") - a("201819", "Non-disadvantaged"))
  data.table(to = t, dabs_gap = dg, dp8_gap = (p(t, "Disadvantaged") - p("201819", "Disadvantaged")) - (p(t, "Non-disadvantaged") - p("201819", "Non-disadvantaged")),
             pred = z$b * dg, pred_lo = z$hi * dg, pred_hi = z$lo * dg) }))

# (b) Sussex areas: is a point of absence worth more or less progress in their schools than elsewhere?
#     The within-school model of section 3 with a separate slope for the area's schools (fixest).
sus <- as.data.table(readRDS(here::here("data", "va_v2.rds"))$schools)[, .(URN = as.integer(URN), LANAME, lad)]
PS <- merge(P, sus, by = "URN", all.x = TRUE)
AREAS_L <- c(list(Sussex = PS$LANAME %in% SUSSEX_LAS), setNames(lapply(SUSSEX_LAS, function(l) PS$LANAME %in% l), SUSSEX_LAS),
             setNames(lapply(sort(setdiff(unique(PS$lad[PS$LANAME %in% SUSSEX_LAS]), c(NA, "Brighton and Hove"))), function(d) PS$lad %in% d),
                      sort(setdiff(unique(PS$lad[PS$LANAME %in% SUSSEX_LAS]), c(NA, "Brighton and Hove")))))
local_slope <- rbindlist(lapply(names(AREAS_L), function(a) {
  PS[, loc := as.integer(AREAS_L[[a]])]
  rbindlist(lapply(c(p8 = "All pupils", p8_dis = "Disadvantaged", p8_non = "Non-disadvantaged") |> names(), function(v) {
    x <- PS[is.finite(get(v))][, n := .N, by = URN][n >= 2]
    f <- fixest::feols(as.formula(paste(v, "~ absence + absence:loc | URN + tp")), data = x, cluster = ~URN)
    cf <- coef(f); V <- vcov(f); k <- c("absence", "absence:loc")
    data.table(area = a, group = c(p8 = "All pupils", p8_dis = "Disadvantaged", p8_non = "Non-disadvantaged")[[v]],
               schools = uniqueN(x[loc == 1L, URN]), b = sum(cf[k]), se = sqrt(sum(V[k, k])),
               rest = cf[["absence"]], diff = cf[["absence:loc"]], diff_se = sqrt(V["absence:loc", "absence:loc"]))
  }))
}))
local_slope[, `:=`(lo = b - 1.96 * se, hi = b + 1.96 * se, diff_p = 2 * pnorm(-abs(diff / diff_se)))]
la_years <- rbind(L[la_name %in% SUSSEX_LAS, .(area = la_name, year, group, absence, p8, a8)],
                  merge(abs_grp_nat, ks4_nat[, .(year, group, p8, a8)], by = c("year", "group"), all = TRUE)[, area := "England"])

res <- list(abs_nat = abs_nat, grades = grades, gap = gap, ks4_nat = ks4_nat, nrt = NRT, abs_grp_nat = abs_grp_nat,
            la = L, la_fit = la_fit, school = sch_fit, school_panel = P, implied = implied, d_abs = d_abs,
            la_gap = la_gap, nat_gap = nat_gap, local_slope = local_slope, la_years = la_years, built = Sys.Date())
saveRDS(res, here::here("data", "absence_attainment.rds"))
options(width = 200)
print(dcast(abs_nat, year ~ what, value.var = "pct")); print(dcast(grades, year ~ grade, value.var = "pct")); print(gap)
print(dcast(ks4_nat, year ~ group, value.var = c("a8", "p8"))); print(dcast(abs_grp_nat, year ~ group, value.var = "absence"))
print(la_fit[, .(measure, to, model, las, mean_dy = round(mean_dy, 2), mean_dabs = round(mean_dabs, 2), b = round(b, 3), lo = round(lo, 3), hi = round(hi, 3))])
print(sch_fit[, .(model, group, schools, obs, b = round(b, 4), lo = round(lo, 4), hi = round(hi, 4))])
print(implied)
print(la_gap[la_name %in% SUSSEX_LAS, .(to, la_name, dabs_dis, dabs_non, dabs_gap, dp8_dis, dp8_non, dp8_gap, pred = round(pred, 3), resid = round(resid, 3), n_las, rank_dabs_gap, rank_resid, sd_resid = round(sd_resid, 3))]); print(nat_gap)
print(local_slope[, .(area, group, schools, b = round(b, 3), lo = round(lo, 3), hi = round(hi, 3), rest = round(rest, 3), diff_p = round(diff_p, 3))])
