# 65_absence_by_year.R - The absence model fitted each year on that year's own intake, and what
#                        the rise in absence since 2018/19 is made of
# ---------------------------------------------------------------------------
# R/59 fits R/08's overall-absence model to each year's absence with the January 2026
# characteristics, to sit beside DfE's similar-schools benchmark. This script fits the same
# model each year with that year's own characteristics, so the modelled absence for a year is
# what that year's intake predicts, and the rise since before the pandemic can be split into
# a change in intakes and a change in how absence relates to them.
#
#   Years     2018/19 (the last full year before the pandemic), 2021/22 to 2024/25 (full year),
#             2025/26 (autumn and spring, R/59's frame as it stands).
#   Schools   R/08's frame (state-funded secondaries, January 2026), each followed back through
#             changes of URN with R/09's GIAS successor chains.
#   Absence   overall absence, DfE school-level files (data/cache/absence_api_raw.csv; 2025/26
#             from the two-term file, as R/59).
#   Intake, each year's January census:
#     FSM (current), EAL, girls, size, SEN support, EHC plans: CSCP census files
#       (data/extracted/<year>/england_census.csv), 2018/19 and 2021/22 to 2024/25
#     White British, Gypsy/Roma/Traveller: school census underlying data (data-raw/ees/spc_all)
#     Young carers: the same, first collected January 2023 (2018/19 and 2021/22 take 2022/23's)
#     SEMH, autism, learning difficulty (SEN primary need): SEN underlying data (data-raw/ees/sen_all)
#     The census and SEN files start at January 2020 here, so 2018/19 takes January 2020's
#     ethnicity and primary need (the nearest; four months after 2018/19 ended).
#     KS2 prior attainment and mobility (the KS4 cohort's, data/inputs.rds) for 2021/22 to 2024/25;
#       2018/19 takes 2021/22's (the 2018/19 performance tables are no longer served and its KS2
#       was in levels, not scaled scores).
#     Held at January 2026: neighbourhood education (Census 2021), region, local authority,
#       rural/urban, religious character, sixth form, admissions, governance.
#   Each continuous term is standardised with the January 2026 mean and SD, so a coefficient means
#   the same thing every year.
#
#   Decomposition, for the schools in both years: mean predicted absence for each pairing of a
#   year's intake with a year's model, so that the rise = intake change (at either year's
#   relationships) + change in relationships (at either year's intake); and term by term
#   (X̄_t - X̄_0) * b on the log scale. A within-school check: the change in log absence on the
#   change in each school's own intake (first differences), whose intercept is the rise
#   common to a school whose intake did not change.
# Output: data/absence_by_year.rds                         Rscript R/65_absence_by_year.R
# ---------------------------------------------------------------------------
source(here::here("R", "00_config.R"))
suppressPackageStartupMessages({ library(data.table); library(lme4) })
num <- function(x) suppressWarnings(readr::parse_number(as.character(x)))
AC <- readRDS(here::here("data", "absence_causes.rds"))
D <- as.data.table(readRDS(here::here("data", "absence_school_frame.rds")))
X9 <- readRDS(here::here("data", "absence_change.rds"))
CONT <- names(AC$cont); FACT <- names(AC$fact)
YEARS <- c("2018/19", "2021/22", "2022/23", "2023/24", "2024/25")
ay <- function(y) paste0(substr(y, 1, 4), "-", as.integer(substr(y, 1, 4)) + 1)        # 2018/19 -> 2018-2019
ees_y <- function(y) sub("/", "-", y)                                                # 2018/19 -> 2018-19

# ---- each year's URN -> the school's URN in January 2026 -----------------------------------
chain <- unique(as.data.table(X9$series)[, .(URN, cid)])
now <- as.data.table(X9$now)[, .(cid, URN_now)]
to_now <- function(dt) {          # dt has URN; returns it keyed on URN_now (one row a school)
  dt <- merge(dt, chain, by = "URN")
  dt <- merge(dt, now, by = "cid")
  dt[URN_now %in% D$URN][order(URN_now)][!duplicated(URN_now)][, `:=`(URN = URN_now, URN_now = NULL, cid = NULL)][]
}

# ---- absence ---------------------------------------------------------------------------------
raw <- fread(here::here("data", "cache", "absence_api_raw.csv"), colClasses = "character",
             select = c("time_period", "geographic_level", "education_phase", "school_urn", "sess_overall_percent"))
raw <- raw[geographic_level == "School" & education_phase == "State-funded secondary"]
A <- rbindlist(lapply(YEARS, function(y) {
  tp <- paste0(substr(y, 1, 4), substr(y, 6, 7))
  a <- raw[time_period == tp, .(URN = as.integer(school_urn), overall = num(sess_overall_percent))][!is.na(overall) & overall > 0]
  to_now(a[order(-overall)][!duplicated(URN)])[, year := y][]
}))

# ---- intake, each year ----------------------------------------------------------------------
cscp <- function(y) {
  d <- readr::read_csv(here::here("data", "extracted", ay(y), "england_census.csv"), col_types = readr::cols(.default = "c"), progress = FALSE)
  nor <- num(d$NOR)
  data.table(URN = suppressWarnings(as.integer(d$URN)), fsm = 100 * num(d$NUMFSM) / nor,
             eal = 100 * num(d$NUMEAL) / (num(d$NUMEAL) + num(d$NUMENGFL) + num(d$NUMUNCFL)),
             girls = 100 * num(d$NORG) / nor, size = log(nor),
             sen_sup = 100 * num(d$TSENELK) / nor, ehcp = 100 * num(d$TSENELSE) / nor, fsm6 = num(d$PNUMFSMEVER))[!is.na(URN) & nor > 0]
}
read_zip <- function(z, pattern) {
  f <- grep(pattern, unzip(z, list = TRUE)$Name, value = TRUE, ignore.case = TRUE)[1]
  tmp <- tempfile(); dir.create(tmp); unzip(z, files = f, exdir = tmp, junkpaths = TRUE)
  fread(file.path(tmp, basename(f)), colClasses = "character", showProgress = FALSE)
}
col <- function(x, pat) { m <- grep(pat, names(x), ignore.case = TRUE, value = TRUE); if (length(m)) num(x[[m[1]]]) else rep(NA_real_, nrow(x)) }
spc <- function(y) {
  x <- read_zip(here::here("data-raw", "ees", "spc_all", paste0("spc_", ees_y(y), ".zip")), "spc_school_level_underlying")
  data.table(URN = as.integer(x[[grep("^urn$", names(x), ignore.case = TRUE, value = TRUE)[1]]]),
             wbri = col(x, "^% of pupils classified as white British ethnic origin$"),
             grt = col(x, "^% of pupils classified as traveller of Irish heritage ethnic origin$") +
                   col(x, "^% of pupils classified as Gypsy/Roma ethnic origin$"),
             carer = col(x, "^% of pupils who are a young carer$"))
}
senf <- function(y) {
  x <- read_zip(here::here("data-raw", "ees", "sen_all", paste0("sen_", ees_y(y), ".zip")), "supporting-files/sen_school_level_u")
  tot <- col(x, "^total.pupils$")
  need <- function(k) 100 * (col(x, paste0("^EHC_Primary_need_", k, "$")) + col(x, paste0("^SUP_Primary_need_", k, "$"))) / tot
  data.table(URN = as.integer(x[[grep("^urn$", names(x), ignore.case = TRUE, value = TRUE)[1]]]),
             semh = need("semh"), asd = need("asd"), learning = need("mld") + need("spld"))
}
inp <- readRDS(here::here("data", "inputs.rds")) |> as.data.table()
inp <- inp[, .(URN, year = sub("-", "/", year_label), ks2_c, mobile)]
ks4 <- function(y) to_now(inp[year == y, .(URN, ks2_c, mobile)])
static <- D[, c("URN", "region", "la", "z_l4", FACT), with = FALSE]

X <- rbindlist(lapply(YEARS, function(y) {
  sy <- if (y == "2018/19") "2019/20" else y                      # nearest census and SEN release
  cy <- if (y %in% c("2018/19", "2021/22")) "2022/23" else y      # young carers first collected 2023
  ky <- if (y == "2018/19") "2021/22" else y
  x <- to_now(cscp(y))
  x <- merge(x, to_now(spc(sy)[, !"carer"]), by = "URN", all.x = TRUE)
  x <- merge(x, to_now(spc(cy)[, .(URN, carer)]), by = "URN", all.x = TRUE)
  x <- merge(x, to_now(senf(sy)), by = "URN", all.x = TRUE)
  x <- merge(x, ks4(ky), by = "URN", all.x = TRUE)
  merge(x, static, by = "URN")[, year := y][]
}))
# 2025/26 is R/59's year as it stands: the January 2026 frame and the two-term absence
X <- rbind(X, D[, c("URN", CONT, "region", "la", FACT), with = FALSE][, year := "2025/26"], fill = TRUE)
t2 <- fread(text = readLines(unz(here::here("data-raw", "ees", "absence_2term_school_2025-26.zip"), "data/Absence_2term_school.csv")),
            colClasses = "character", select = c("geographic_level", "education_phase", "school_urn", "sess_overall_percent"))
t2 <- t2[geographic_level == "School" & education_phase == "State-funded secondary", .(URN = as.integer(school_urn), overall = num(sess_overall_percent))]
A <- rbind(A, to_now(t2[!is.na(overall) & overall > 0][order(-overall)][!duplicated(URN)])[, year := "2025/26"])
ALLY <- c(YEARS, "2025/26")

# ---- the model, each year, on that year's intake -------------------------------------------
mu <- sapply(CONT, function(v) mean(D[[v]], na.rm = TRUE)); sdv <- sapply(CONT, function(v) sd(D[[v]], na.rm = TRUE))
zs <- function(x) { x <- copy(x); for (v in CONT) set(x, j = v, value = (x[[v]] - mu[[v]]) / sdv[[v]]); x }
F <- merge(X, A, by = c("URN", "year"))
F <- F[complete.cases(F[, c(CONT, FACT, "overall"), with = FALSE])]
F[, `:=`(region = factor(region), la = factor(la))]
Z <- zs(F)[, y := log(overall + 0.1)]
RHS <- paste(c(CONT, FACT), collapse = " + ")
fits <- setNames(lapply(ALLY, function(yr) lmer(as.formula(paste("y ~", RHS, "+ (1 | region / la)")), data = Z[year == yr], REML = TRUE, control = CTRL)), ALLY)
smear <- sapply(ALLY, function(yr) { lp <- predict(fits[[yr]], re.form = ~ (1 | region)); mean(exp(Z[year == yr]$y - lp)) })
pred <- function(m, newdata, s) exp(predict(m, newdata = newdata, re.form = ~ (1 | region), allow.new.levels = TRUE)) * s - 0.1
P <- rbindlist(lapply(ALLY, function(yr) { z <- Z[year == yr]; data.table(URN = z$URN, year = yr, actual = z$overall, model = pred(fits[[yr]], z, smear[[yr]])) }))
r2 <- rbindlist(lapply(ALLY, function(yr) { p <- P[year == yr]; data.table(year = yr, schools = nrow(p), r2 = cor(log(p$actual + 0.1), log(p$model + 0.1))^2,
                                                                         mean_actual = mean(p$actual), mean_model = mean(p$model)) }))

# coefficients: % change in absence per (January 2026) SD, each year
co <- rbindlist(lapply(ALLY, function(yr) { s <- summary(fits[[yr]])$coefficients
  data.table(year = yr, term = rownames(s), est = s[, 1], se = s[, 2]) }))
co[, `:=`(pct = 100 * (exp(est) - 1), lo = 100 * (exp(est - 1.96 * se) - 1), hi = 100 * (exp(est + 1.96 * se) - 1))]

# ---- what the rise is made of, for the schools in both years --------------------------------
decomp <- function(y0, y1) {
  both <- intersect(Z[year == y0]$URN, Z[year == y1]$URN)
  z0 <- Z[year == y0 & URN %in% both][order(URN)]; z1 <- Z[year == y1 & URN %in% both][order(URN)]
  m0 <- fits[[y0]]; m1 <- fits[[y1]]; s0 <- smear[[y0]]; s1 <- smear[[y1]]
  a00 <- mean(pred(m0, z0, s0)); a11 <- mean(pred(m1, z1, s1))
  a10 <- mean(pred(m0, z1, s0))          # this year's intake, 2018/19's relationships
  a01 <- mean(pred(m1, z0, s1))          # 2018/19's intake, this year's relationships
  b0 <- fixef(m0); dX <- colMeans(as.matrix(z1[, CONT, with = FALSE])) - colMeans(as.matrix(z0[, CONT, with = FALSE]))
  raw_dX <- colMeans(as.matrix(z1[, CONT, with = FALSE])) * sdv - colMeans(as.matrix(z0[, CONT, with = FALSE])) * sdv
  terms <- data.table(term = CONT, change = raw_dX, contrib_log = dX * b0[CONT], contrib_log_now = dX * fixef(m1)[CONT])
  list(summary = data.table(from = y0, to = y1, schools = length(both), actual0 = mean(z0$overall), actual1 = mean(z1$overall),
                            model0 = a00, model1 = a11, intake_at_old = a10 - a00, intake_at_new = a11 - a01,
                            relation_at_old_intake = a01 - a00, relation_at_new_intake = a11 - a10,
                            cf_new_intake_old_relations = a10, cf_old_intake_new_relations = a01,
                            dlog = mean(z1$y) - mean(z0$y)),
       terms = terms[, `:=`(from = y0, to = y1)][])
}
DC <- lapply(setdiff(ALLY, "2018/19"), function(y) decomp("2018/19", y))
dsum <- rbindlist(lapply(DC, `[[`, "summary")); dterms <- rbindlist(lapply(DC, `[[`, "terms"))

# within-school: change in log absence on the change in each school's own intake (time-varying terms)
TV <- c("fsm", "eal", "girls", "size", "sen_sup", "ehcp", "wbri", "grt", "semh", "asd", "learning")
within <- rbindlist(lapply(c("2022/23", "2024/25"), function(y1) {
  w <- merge(F[year == "2018/19", c("URN", "overall", TV), with = FALSE], F[year == y1, c("URN", "overall", TV), with = FALSE], by = "URN", suffixes = c("0", "1"))
  dd <- data.table(dy = log(w$overall1 + 0.1) - log(w$overall0 + 0.1))
  for (v in TV) set(dd, j = v, value = w[[paste0(v, "1")]] - w[[paste0(v, "0")]])
  m <- lm(reformulate(TV, "dy"), data = dd)
  v <- sandwich::vcovHC(m, type = "HC1"); b <- coef(m)
  data.table(to = y1, schools = nrow(dd), mean_dlog = mean(dd$dy), common = b[["(Intercept)"]], common_se = sqrt(v[1, 1]),
             intake = sum(b[TV] * colMeans(dd[, ..TV])), share_intake = sum(b[TV] * colMeans(dd[, ..TV])) / mean(dd$dy))
}))


# ---- the same split with whole-school FSM6 (eligible at any time in six years) in place of current FSM ----
# Current FSM eligibility rose by about ten points after 2018/19 while FSM6 barely moved: Universal
# Credit's transitional protection (from April 2018) keeps pupils eligible once they qualify, so
# current FSM counts more pupils who would earlier have left it. FSM6 is in the CSCP census for
# 2018/19 and 2021/22 to 2024/25, not 2025/26, so this check runs on those years.
alt <- function(y0, y1) {
  CONT6 <- replace(CONT, CONT == "fsm", "fsm6")
  G <- F[year %in% c(y0, y1) & !is.na(fsm6)]
  m6 <- mean(G$fsm6); s6 <- sd(G$fsm6)
  G <- zs(G)[, `:=`(fsm6 = (fsm6 - m6) / s6, y = log(overall + 0.1))]
  both <- intersect(G[year == y0]$URN, G[year == y1]$URN)
  z0 <- G[year == y0 & URN %in% both][order(URN)]; z1 <- G[year == y1 & URN %in% both][order(URN)]
  f <- function(z) lmer(as.formula(paste("y ~", paste(c(CONT6, FACT), collapse = " + "), "+ (1 | region / la)")), data = z, REML = TRUE, control = CTRL)
  m0 <- f(z0); m1 <- f(z1)
  s0 <- mean(exp(z0$y - predict(m0, re.form = ~ (1 | region)))); s1 <- mean(exp(z1$y - predict(m1, re.form = ~ (1 | region))))
  a00 <- mean(pred(m0, z0, s0)); a11 <- mean(pred(m1, z1, s1)); a10 <- mean(pred(m0, z1, s0)); a01 <- mean(pred(m1, z0, s1))
  data.table(from = y0, to = y1, schools = length(both), fsm6_0 = mean(z0$fsm6 * s6 + m6), fsm6_1 = mean(z1$fsm6 * s6 + m6),
             model0 = a00, model1 = a11, intake_at_old = a10 - a00, intake_at_new = a11 - a01,
             relation_at_old_intake = a01 - a00, relation_at_new_intake = a11 - a10, cf_new_intake_old_relations = a10,
             fsm6_b0 = fixef(m0)[["fsm6"]] / s6, fsm6_b1 = fixef(m1)[["fsm6"]] / s6)
}
dsum6 <- rbindlist(lapply(c("2022/23", "2024/25"), function(y) alt("2018/19", y)))
saveRDS(list(P = P, X = X, r2 = r2, coefs = co, decomp = dsum, decomp_fsm6 = dsum6, terms = dterms, within = within, labels = AC$cont, smear = smear,
             years = ALLY, built = Sys.Date()), here::here("data", "absence_by_year.rds"))
options(width = 200)
print(r2); print(dsum[, lapply(.SD, function(x) if (is.numeric(x)) round(x, 3) else x)])
print(dterms[to == "2024/25", .(term, change = round(change, 2), contrib_pct = round(100 * contrib_log, 1), contrib_now_pct = round(100 * contrib_log_now, 1))])
print(within)
print(dcast(co[term %in% CONT & year %in% c("2018/19", "2022/23", "2024/25")], term ~ year, value.var = "pct")[, lapply(.SD, function(x) if (is.numeric(x)) round(x, 1) else x)])
print(dsum6)
