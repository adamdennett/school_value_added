# 69_peer_effect.R - EPI's "peer effect" and the share of disadvantaged pupils, on published school data
# ---------------------------------------------------------------------------
# EPI's Breaking down the gap (2025) attributes 1.1 months of the 2023 GCSE disadvantage gap to
# disadvantaged pupils attending schools with lower-attaining cohorts (the explained Oaxaca-Blinder
# term for 'cohort attainment', the school's mean prior attainment; pupil-level model with the
# pupil's own KS2, absence and characteristics, school type, size and region, but no share of
# disadvantaged pupils). How the Right Lever had it: at the same prior attainment and absence,
# disadvantaged pupils do better in schools with more disadvantaged pupils.
# Both in one model, on published school-level data: Progress 8 (already adjusted pupil by pupil for
# KS2, like EPI's pupil-level control) for all, disadvantaged and non-disadvantaged pupils, 2021/22 to
# 2023/24, on the school's share of disadvantaged pupils (FSM6/CLA, PTFSM6CLA1A), its mean KS2 prior
# attainment (ks2_c, the cohort's) and its absence (autumn and spring, R/09), each standardised
# across school-years, with year fixed effects, weighted by the group's pupils, errors clustered by
# school. Schools with at least 10 pupils in the group. Inputs: R/67's school panel and panel_data.rds.
# Output: data/peer_effect.rds                                Rscript R/69_peer_effect.R
# ---------------------------------------------------------------------------
source(here::here("R", "00_config.R"))
suppressPackageStartupMessages({ library(data.table); library(fixest) })
num <- function(x) suppressWarnings(as.numeric(x))
S <- as.data.table(readRDS(here::here("data", "absence_attainment.rds"))$school_panel)
N <- as.data.table(readRDS(here::here("data", "panel_data.rds")))[
  , .(URN = as.integer(URN), tp = as.integer(time_period), n_all = num(TPUP), n_dis = num(TFSM6CLA1A), n_non = num(TNOTFSM6CLA1A))]
S <- merge(S, N, by = c("URN", "tp"))[is.finite(fsm6) & is.finite(ks2_c) & is.finite(absence)]
z <- function(x) (x - mean(x)) / sd(x)
S[, `:=`(z_fsm = z(fsm6), z_ks2 = z(ks2_c), z_abs = z(absence))]
sds <- S[, .(fsm6 = sd(fsm6), ks2_c = sd(ks2_c), absence = sd(absence), r_fsm_ks2 = cor(fsm6, ks2_c))]

SPECS <- c("School KS2 only (EPI's term)" = "z_ks2", "Share disadvantaged only" = "z_fsm",
           "Both" = "z_fsm + z_ks2", "Both, with school absence" = "z_fsm + z_ks2 + z_abs")
GRP <- c(p8 = "All pupils", p8_dis = "Disadvantaged", p8_non = "Non-disadvantaged")
WT <- c(p8 = "n_all", p8_dis = "n_dis", p8_non = "n_non")
TERM <- c(z_fsm = "Share of disadvantaged pupils", z_ks2 = "School mean KS2 (cohort attainment)", z_abs = "School absence")
est <- rbindlist(lapply(names(GRP), function(v) rbindlist(lapply(names(SPECS), function(s) {
  x <- S[is.finite(get(v)) & get(WT[[v]]) >= 10]
  f <- feols(as.formula(paste(v, "~", SPECS[[s]], "| tp")), data = x, weights = as.formula(paste0("~", WT[[v]])), cluster = ~URN)
  ct <- coeftable(f)
  data.table(spec = s, group = GRP[[v]], term = TERM[rownames(ct)], b = ct[, 1], se = ct[, 2], obs = nobs(f), schools = uniqueN(x$URN))
}))))
est[, `:=`(lo = b - 1.96 * se, hi = b + 1.96 * se)]

# EPI's own figures (Breaking down the gap, 2025, figures 7, 9 and A3; months of learning)
epi <- data.table(stage = c("Age 16 (GCSE)", "Age 16 (GCSE)", "Age 16 (GCSE)", "Age 16 (GCSE)", "Age 16 (GCSE)", "Age 16 (GCSE)"),
                  year = c(2019, 2023, 2019, 2023, 2019, 2023),
                  term = c("Cohort attainment ('peer effect')", "Cohort attainment ('peer effect')", "School type", "School type", "Whole gap", "Whole gap"),
                  months = c(0.96, 1.11, -0.01, -0.33, 18.1, 18.6))

saveRDS(list(est = est, sds = sds, epi = epi, built = Sys.Date()), here::here("data", "peer_effect.rds"))
options(width = 200); print(sds)
print(est[, .(spec, group, term, b = round(b, 3), lo = round(lo, 3), hi = round(hi, 3), obs)])
