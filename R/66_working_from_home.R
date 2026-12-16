# 66_working_from_home.R - Did absence rise more where more parents now work from home?
# ---------------------------------------------------------------------------
# The idea: since the pandemic many more parents work from home some or all of the week, so a child
# who is a bit unwell, anxious or reluctant can more easily stay at home with a parent there. If so,
# absence should have risen more, for the same intake, where working from home grew most, and most
# for the pupils whose parents are likeliest to work from home (the non-disadvantaged).
#
# The 2021 Census question on travel to work is not used: Census day (21 March 2021) was in the
# third lockdown, so it records who could work from home then, not who does now. Two measures of
# the lasting change instead, neither from a lockdown:
#   1. Occupation-based (each school's neighbourhood). ONS, Homeworking in the UK - regional
#      patterns, 2019 to 2022 (Labour Force Survey, released 11 July 2022), worksheet 4: the share
#      of workers whose main place of work is at or from home, by occupation (SOC 2020 major
#      group), England, October to December 2019 and January to March 2022. Multiplied by each
#      output area's mix of occupations (Census 2021 TS063, residents in employment) and summed:
#      the share of working residents who would work mainly from home at each date if they did as
#      others in their occupation in England, and the change between them. Averaged over the 150
#      output areas nearest each school (population-weighted centroids), as neighbourhood
#      education is (pipeline/08_census.R). Occupation is used for the mix only, not for anyone's
#      place of work in lockdown.
#   2. Observed (local authority). Google COVID-19 Community Mobility Reports, 2022 GB file
#      (gstatic.com/covid19/mobility, final release 15 October 2022): the change in time spent at
#      home ('residential') and in visits to workplaces, against the same weekday in 3 January to
#      6 February 2020, averaged over school-term weekdays from 1 March to 14 October 2022 (bank
#      holidays, Easter, half-term and summer holiday weeks left out), plus Fridays' extra time at
#      home over Tuesday to Thursday. By county, unitary authority or London borough, matched by
#      name to the education local authority (Cumbria for Cumberland and Westmorland and Furness;
#      Northamptonshire for North and West Northamptonshire).
#
#   A. Schools (all pupils): the change in log absence from 2018/19 to 2024/25 and to 2025/26 on
#      each measure (per SD across schools), with the school's 2018/19 intake (R/08 model
#      variables, R/65's 2018/19 values), the change in its intake to the later year, and region;
#      errors clustered by local authority. With and without neighbourhood education, which the
#      occupation measure follows closely. R/09's panel (autumn and spring terms; schools followed
#      through changes of URN).
#   B. Local authorities (all, disadvantaged and non-disadvantaged pupils): the change in log
#      absence, state-funded secondary, full year, 2018/19 to 2024/25, from DfE's absence by pupil
#      characteristics (FSM ever 6 breakdown, ees_absence_characteristics.csv), on each measure
#      (per SD across authorities), with and without region, weighted by 2018/19 enrolments, HC1.
#   What this cannot show: a rise common to every school, wherever its parents work, is not
#   identified by differences between places; nor is the daily pattern (Fridays) in these data.
# Output: data/working_from_home.rds                    Rscript R/66_working_from_home.R
# ---------------------------------------------------------------------------
source(here::here("R", "00_config.R"))
suppressPackageStartupMessages(library(data.table))
AC <- readRDS(here::here("data", "absence_causes.rds"))
D <- as.data.table(readRDS(here::here("data", "absence_school_frame.rds")))
AY <- readRDS(here::here("data", "absence_by_year.rds"))
A9 <- readRDS(here::here("data", "absence_change.rds"))
CONT <- names(AC$cont); FACT <- names(AC$fact)
RAW <- here::here("data-raw", "wfh"); dir.create(RAW, showWarnings = FALSE)
fetch <- function(url, f) { f <- file.path(RAW, f); if (!file.exists(f)) download.file(url, f, mode = "wb", quiet = TRUE); f }

# ---- 1. occupation-based homeworking, each output area and each school's 150 nearest -------------
f_lfs <- fetch("https://www.ons.gov.uk/file?uri=/employmentandlabourmarket/peopleinwork/employmentandemployeetypes/datasets/homeworkingintheukregionalpatterns/current/regionalpatternsinhomeworkingv3.xlsx",
             "lfs_regional_homeworking.xlsx")
L <- as.data.frame(suppressMessages(readxl::read_excel(f_lfs, sheet = "4", col_names = FALSE)))
hdr <- unlist(L[10, ]); eng <- which(grepl("^England", L[[1]]))
OCC <- c("Managers, directors and senior officials", "Professional", "Associate professional and technical",
         "Administrative and secretarial", "Skilled trades", "Caring, leisure and other services",
         "Sales and customer service", "Process, plant and machine operatives", "Elementary")
lfs <- data.table(soc = 1:9, occupation = OCC,
                  r19 = as.numeric(unlist(L[eng, grep("2019 \\[note 2\\] %", hdr)])),
                  r22 = as.numeric(unlist(L[eng, grep("2022 \\[note 2\\] %", hdr)])))
stopifnot(nrow(lfs) == 9, !anyNA(lfs$r19), !anyNA(lfs$r22))
z63 <- here::here("data-raw", "census2021", "census2021-ts063.zip")
if (!file.exists(z63)) download.file("https://www.nomisweb.co.uk/output/census/2021/census2021-ts063.zip", z63, mode = "wb", quiet = TRUE)
ts <- fread(text = readLines(unz(z63, "census2021-ts063-oa.csv")), check.names = FALSE)
oc <- sapply(1:9, function(k) grep(paste0("Occupation \\(current\\): ", k, "\\."), names(ts)))
tot <- grep("Total: All usual residents", names(ts))
sh <- as.matrix(ts[, ..oc]) / ts[[tot]]
oa <- data.table(oa21cd = ts[["geography code"]], wfh19 = as.vector(sh %*% lfs$r19), wfh22 = as.vector(sh %*% lfs$r22),
                 prof = 100 * rowSums(sh[, 1:4]))
oa[, dwfh := wfh22 - wfh19]
oa <- merge(oa, as.data.table(readRDS(here::here("data", "cache", "oa_pwc_2021.rds"))), by = "oa21cd")
gias <- as.data.table(readRDS(here::here("data", "gias", "gias_establishments.rds")))[
  , .(URN = as.integer(urn), easting = as.numeric(easting), northing = as.numeric(northing))]
sch <- merge(D[, .(URN)], gias[!is.na(easting) & easting > 0][!duplicated(URN)], by = "URN")
nn <- nabor::knn(as.matrix(oa[, .(easting, northing)]), as.matrix(sch[, .(easting, northing)]), k = 150)
nbr <- function(v) rowMeans(matrix(v[nn$nn.idx], ncol = 150))
sch[, `:=`(wfh19 = nbr(oa$wfh19), wfh22 = nbr(oa$wfh22), dwfh = nbr(oa$dwfh), prof = nbr(oa$prof))]
eng_occ <- oa[, .(wfh19 = mean(wfh19), wfh22 = mean(wfh22), dwfh = mean(dwfh))]

# ---- 2. Google mobility, 2022, each local authority -------------------------------------------------
zg <- fetch("https://www.gstatic.com/covid19/mobility/Region_Mobility_Report_CSVs.zip", "Region_Mobility_Report_CSVs.zip")
fg <- file.path(RAW, "2022_GB_Region_Mobility_Report.csv")
if (!file.exists(fg)) unzip(zg, "2022_GB_Region_Mobility_Report.csv", exdir = RAW)
g <- fread(fg, na.strings = NULL)[sub_region_1 != ""]               # GB has no metro_area rows
setnames(g, c("residential_percent_change_from_baseline", "workplaces_percent_change_from_baseline"), c("res", "wp"))
OFF <- c(seq(as.IDate("2022-04-04"), as.IDate("2022-04-18"), 1), seq(as.IDate("2022-05-30"), as.IDate("2022-06-03"), 1),
         as.IDate("2022-09-19"), seq(as.IDate("2022-07-23"), as.IDate("2022-09-04"), 1))
g <- g[date >= as.IDate("2022-03-01") & date <= as.IDate("2022-10-14") & !(date %in% OFF) & wday(date) %in% 2:6]
g[, dow := wday(date)]
key <- function(x) {
  x <- tolower(x)
  x <- gsub("london borough of |royal borough of |metropolitan borough of |borough of |^city of | district$| principal area$| council$", "", x)
  x <- gsub(", county of$|, city of$| city$", "", x); x <- gsub("^st\\. ", "st ", x); x <- gsub("&", "and", x)
  trimws(x)
}
g[, area := ifelse(sub_region_2 != "", sub_region_2, sub_region_1)]
gm <- g[, .(res = mean(res, na.rm = TRUE), wp = mean(wp, na.rm = TRUE),
            fri = mean(res[dow == 6], na.rm = TRUE) - mean(res[dow %in% 3:5], na.rm = TRUE), sr2 = sub_region_2[1] != "", days = .N), by = area]
gm[, k := key(area)]; gm <- gm[order(k, -sr2)][!duplicated(k)]
la_key <- function(la) { k <- key(la)
  k[k %in% c("cumberland", "westmorland and furness")] <- "cumbria"
  k[k %in% c("north northamptonshire", "west northamptonshire")] <- "northamptonshire"
  k[k == "isles of scilly"] <- "cornwall"; k }
LAS <- data.table(la = sort(unique(as.character(D$la))))[, k := la_key(la)]
LAS <- merge(LAS, gm[, .(k, area, res, wp, fri, days)], by = "k", all.x = TRUE)
unmatched <- LAS[is.na(res), la]
if (length(unmatched)) message("No Google residential value for: ", paste(unmatched, collapse = ", "))

# ---- 3. one row per school ------------------------------------------------------------------------
W <- merge(sch[, .(URN, wfh19, wfh22, dwfh, prof)], D[, .(URN, la = as.character(la), region, fsm, z_l4)], by = "URN")
W <- merge(W, LAS[, .(la, area, res, wp, fri)], by = "la", all.x = TRUE)
MEAS <- c(dwfh = "Rise in working from home, from neighbourhood occupations (LFS, late 2019 to early 2022)",
          res = "Extra time at home, 2022 (Google, local authority)",
          wp = "Fewer workplace visits, 2022 (Google, local authority)",
          fri = "Fridays' extra time at home over Tuesday to Thursday, 2022 (Google, local authority)")
W[, wp := -wp]                                     # fewer workplace visits = more working from home
for (m in names(MEAS)) set(W, j = paste0("z_", m), value = (W[[m]] - mean(W[[m]], na.rm = TRUE)) / sd(W[[m]], na.rm = TRUE))
sds <- sapply(names(MEAS), function(m) sd(W[[m]], na.rm = TRUE))
cors <- cor(W[, .(dwfh, res, wp, fri, z_l4, fsm)], use = "pairwise.complete.obs")

# ---- A. schools: the change from 2018/19 ---------------------------------------------------------------
OUT <- c("overall", "illness", "auth_other", "unauth", "persistent")
Y <- merge(as.data.table(A9$series)[, c("cid", "tp", OUT), with = FALSE], as.data.table(A9$now)[, .(cid, URN = URN_now)], by = "cid")
mu <- sapply(CONT, function(v) mean(D[[v]], na.rm = TRUE)); sdv <- sapply(CONT, function(v) sd(D[[v]], na.rm = TRUE))
Z_year <- function(yr) {
  x <- if (yr == "2025/26") copy(D[, c("URN", CONT, FACT, "region"), with = FALSE]) else copy(AY$X[year == yr, c("URN", CONT, FACT, "region"), with = FALSE])
  for (v in CONT) set(x, j = v, value = (x[[v]] - mu[[v]]) / sdv[[v]])
  x[complete.cases(x)]
}
tp_of <- function(yr) as.integer(paste0(substr(yr, 1, 4), substr(yr, 6, 7)))
TV <- c("fsm", "eal", "girls", "size", "sen_sup", "ehcp", "wbri", "grt", "semh", "asd", "learning")
pair <- function(o, y1) {
  a <- merge(Z_year("2018/19"), Y[tp == tp_of("2018/19"), .(URN, y0 = get(o))], by = "URN")
  b <- merge(Z_year(y1)[, c("URN", TV), with = FALSE], Y[tp == tp_of(y1), .(URN, y1 = get(o))], by = "URN")
  ab <- merge(a, b, by = "URN", suffixes = c("", "_1"))[!is.na(y0) & !is.na(y1)]
  ab[, dlog := log(y1 + 0.1) - log(y0 + 0.1)]
  for (v in TV) set(ab, j = paste0("d_", v), value = ab[[paste0(v, "_1")]] - ab[[v]])
  merge(ab, W[, c("URN", "la", paste0("z_", names(MEAS))), with = FALSE], by = "URN")
}
sch_fit <- rbindlist(lapply(OUT, function(o) rbindlist(lapply(c("2024/25", "2025/26"), function(y1) {
  ab <- pair(o, y1)
  rbindlist(lapply(names(MEAS), function(m) rbindlist(lapply(c(TRUE, FALSE), function(with_l4) {
    zz <- ab[!is.na(get(paste0("z_", m)))]
    terms <- c(paste0("z_", m), if (with_l4) CONT else setdiff(CONT, "z_l4"), FACT, paste0("d_", TV), "region")
    fit <- lm(reformulate(terms, "dlog"), data = zz)
    V <- sandwich::vcovCL(fit, cluster = ~la, type = "HC1")
    raw <- lm(reformulate(paste0("z_", m), "dlog"), data = zz)
    data.table(outcome = o, to = y1, measure = m, l4 = with_l4, schools = nrow(zz), las = uniqueN(zz$la),
               mean_rise = 100 * (exp(mean(zz$dlog)) - 1), est = coef(fit)[[2]], se = sqrt(V[2, 2]),
               raw = coef(raw)[[2]], raw_se = sqrt(sandwich::vcovCL(raw, cluster = ~la, type = "HC1")[2, 2]))
  }))))
}))))
sch_fit[, `:=`(pct = 100 * (exp(est) - 1), lo = 100 * (exp(est - 1.96 * se) - 1), hi = 100 * (exp(est + 1.96 * se) - 1),
               raw_pct = 100 * (exp(raw) - 1), raw_lo = 100 * (exp(raw - 1.96 * raw_se) - 1), raw_hi = 100 * (exp(raw + 1.96 * raw_se) - 1))]

# rise by quarter of the occupation-based measure (all schools, raw)
quart <- rbindlist(lapply(c("overall", "persistent"), function(o) {
  ab <- merge(merge(Y[tp == 201819L, .(URN, y0 = get(o))], Y[tp == 202526L, .(URN, y1 = get(o))], by = "URN"), W[, .(URN, wfh19, wfh22, dwfh, prof, z_l4)], by = "URN")
  ab[, q := cut(dwfh, quantile(dwfh, 0:4 / 4), include.lowest = TRUE, labels = c("Smallest rise", "Second", "Third", "Largest rise"))]
  ab[, .(outcome = o, schools = .N, wfh19 = mean(wfh19), wfh22 = mean(wfh22), dwfh = mean(dwfh), prof = mean(prof),
         pre = mean(y0), now = mean(y1), rise = 100 * (exp(mean(log(y1 + 0.1) - log(y0 + 0.1))) - 1)), by = q][order(q)]
}))

# ---- B. local authorities, three pupil groups ------------------------------------------------------
num <- function(x) suppressWarnings(as.numeric(x))
# authorities reorganised since 2018/19, joined back up so both years cover the same area
la_2018 <- function(la) fcase(la %in% c("Cumberland", "Westmorland and Furness"), "Cumbria",
                              la %in% c("North Northamptonshire", "West Northamptonshire"), "Northamptonshire",
                              la %in% c("Bournemouth", "Poole"), "Bournemouth, Christchurch and Poole", default = la)
E <- fread(here::here("data-raw", "ees", "ees_absence_characteristics.csv"), colClasses = "character",
           select = c("time_period", "geographic_level", "region_name", "la_name", "education_phase", "breakdown_topic", "breakdown",
                      "sess_possible", "sess_overall", "sess_auth_illness", "sess_auth_other", "sess_unauthorised", "enrolments_pa_10_exact", "enrolments"))
E <- E[geographic_level == "Local authority" & education_phase == "State-funded secondary" & time_period %in% c("201819", "202425") &
         ((breakdown_topic == "FSM ever 6" & breakdown %in% c("FSM eligible in last 6 years", "FSM not eligible in last 6 years")) | breakdown_topic == "Total")]
E[, group := fcase(breakdown == "Total", "All pupils", breakdown == "FSM eligible in last 6 years", "Disadvantaged", default = "Non-disadvantaged")]
E <- E[, .(poss = sum(num(sess_possible)), sess = sum(num(sess_overall)), ill = sum(num(sess_auth_illness)), oth = sum(num(sess_auth_other)),
          una = sum(num(sess_unauthorised)), pa = sum(num(enrolments_pa_10_exact)), enr = sum(num(enrolments))),   # Dorset 2018/19: old and new codes
       by = .(time_period, la_name = la_2018(la_name), group)]
E[, `:=`(overall = 100 * sess / poss, illness = 100 * ill / poss, auth_other = 100 * oth / poss, unauth = 100 * una / poss, persistent = 100 * pa / enr)]
LA_OUT <- c("overall", "illness", "auth_other", "unauth", "persistent")
LA <- dcast(E, la_name + group ~ time_period, value.var = c(LA_OUT, "enr"))
LA <- LA[enr_201819 >= 300 & !is.na(overall_202425)]
la_occ <- W[, .(dwfh = mean(dwfh), wfh19 = mean(wfh19), wfh22 = mean(wfh22), res = res[1], wp = wp[1], fri = fri[1],
                region_name = as.character(region[1]), schools = .N), by = .(la_name = la_2018(la))]
LA <- merge(LA, la_occ, by = "la_name")
for (m in names(MEAS)) { s <- unique(LA[, c("la_name", m), with = FALSE]); set(LA, j = paste0("z_", m), value = (LA[[m]] - mean(s[[m]], na.rm = TRUE)) / sd(s[[m]], na.rm = TRUE)) }
la_sds <- sapply(names(MEAS), function(m) sd(unique(LA[, c("la_name", m), with = FALSE])[[m]], na.rm = TRUE))
la_fit <- rbindlist(lapply(LA_OUT, function(o) rbindlist(lapply(unique(LA$group), function(gr) rbindlist(lapply(names(MEAS), function(m) {
  x <- LA[group == gr & !is.na(get(m))]
  x[, dlog := log(get(paste0(o, "_202425"))) - log(get(paste0(o, "_201819")))]
  rbindlist(lapply(c(FALSE, TRUE), function(with_region) {
    f <- lm(reformulate(c(paste0("z_", m), if (with_region) "region_name"), "dlog"), data = x, weights = enr_201819)
    V <- sandwich::vcovHC(f, type = "HC1")
    data.table(outcome = o, group = gr, measure = m, region = with_region, las = nrow(x),
               rise = 100 * (exp(weighted.mean(x$dlog, x$enr_201819)) - 1), est = coef(f)[[2]], se = sqrt(V[2, 2]))
  }))
}))))))
la_fit[, `:=`(pct = 100 * (exp(est) - 1), lo = 100 * (exp(est - 1.96 * se) - 1), hi = 100 * (exp(est + 1.96 * se) - 1))]
LA[, `:=`(rise_overall = 100 * (overall_202425 / overall_201819 - 1), rise_persistent = 100 * (persistent_202425 / persistent_201819 - 1))]

res <- list(lfs = lfs, england_occ = eng_occ, W = W, las = LAS, unmatched = unmatched, measures = MEAS, sds = sds, la_sds = la_sds,
            cors = cors, school = sch_fit, quart = quart, la = LA, la_fit = la_fit, built = Sys.Date())
saveRDS(res, here::here("data", "working_from_home.rds"))
options(width = 220)
print(lfs); print(eng_occ); print(round(cors, 2)); print(round(sds, 2)); print(round(la_sds, 2))
print(sch_fit[, .(outcome, to, measure, l4, n = schools, las, rise = round(mean_rise), raw = round(raw_pct, 1), pct = round(pct, 1), lo = round(lo, 1), hi = round(hi, 1))])
print(quart)
print(la_fit[, .(outcome, group, measure, region, las, rise = round(rise), pct = round(pct, 1), lo = round(lo, 1), hi = round(hi, 1))])
