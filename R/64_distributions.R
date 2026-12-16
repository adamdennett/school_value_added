# 64_distributions.R - The model's outcomes and inputs, school by school, by year and region
# ---------------------------------------------------------------------------
# For the method page's summary statistics (method.qmd #sec-distributions): one row a school-year
# in the all-pupils model's sample (model_rows(), R/00_config.R), 2021/22 to 2024/25, with
#   outcomes  value added v2.1 (against England, each school-year, R/02) and Attainment 8, for all,
#             disadvantaged and non-disadvantaged pupils (each group's own model sample, so a
#             school-year can have a value for all pupils and not for a group)
#   absence   recorded overall absence (the model input, full year) and modelled absence: what
#             the absence model expects from the school's intake and region (R/65: R/08's
#             specification fitted each year on that year's own characteristics)
#   inputs    the model's continuous terms on their natural scale: disadvantage (% FSM6), EAL %,
#             KS2 prior attainment (centred), neighbourhood education (% level 4+), SEN support %,
#             EHCP %, pupil mobility %
# Input: data/inputs.rds (R/01, not committed), data/va_v2.rds, data/absence_by_year.rds (R/65),
#        data/absence_change.rds (R/09: URN chains), data/extracted/2018-2019 (January 2019 census).
# Output: data/distributions.rds (committed, so the page renders without R/01).
#                                                              Rscript R/64_distributions.R
# ---------------------------------------------------------------------------
source(here::here("R", "00_config.R"))
d <- readRDS(here::here("data", "inputs.rds"))
V <- readRDS(here::here("data", "va_v2.rds"))
suppressPackageStartupMessages(library(data.table))
AY <- readRDS(here::here("data", "absence_by_year.rds"))
X <- readRDS(here::here("data", "absence_change.rds"))
chain <- unique(as.data.table(X$series)[, .(URN, cid)])
now <- as.data.table(X$now)[, .(cid, URN_now)]
# each URN -> the school's URN in January 2026, the key of R/65's predictions
urn_now <- merge(chain, now, by = "cid")[, .(URN, URN_now)][!duplicated(URN)]

m <- model_rows(d, "all") |>
  transmute(URN, year = as.character(year_label), region = as.character(gor_name), LANAME = as.character(LANAME),
            att8_all = ATT8SCR, att8_disadvantaged = ATT8SCR_FSM6CLA1A, att8_non_disadvantaged = ATT8SCR_NFSM6CLA1A,
            absence = PERCTOT, fsm = PTFSM6CLA1A, eal = PNUMEAL, ks2_c, l4, sen_support, sen_ehcp, mobile)
va <- V$school_years |> filter(group %in% c("all", "disadvantaged", "non_disadvantaged")) |>
  group_by(URN, year = year_label, group) |> summarise(va = mean(va_nat), .groups = "drop") |>
  tidyr::pivot_wider(names_from = group, values_from = va, names_prefix = "va_")
abs_m <- AY$P |> as_tibble() |> transmute(URN_now = URN, year = sub("/", "-", year), absence_model = model)
out <- m |> left_join(va, by = c("URN", "year")) |> left_join(as_tibble(urn_now), by = "URN") |>
  left_join(abs_m, by = c("URN_now", "year")) |> select(-URN_now)
# Attainment 8 for a group is kept only where the school-year is in that group's model
for (g in c("disadvantaged", "non_disadvantaged")) out[[paste0("att8_", g)]][is.na(out[[paste0("va_", g)]])] <- NA
out <- out |> mutate(region = factor(region, sort(unique(region))), year = factor(year))

VARS <- tribble(
  ~var, ~label, ~kind, ~unit, ~dp,
  "va", "Value added v2.1 (Attainment 8 points, against England)", "outcome", " pts", 1,
  "att8", "Attainment 8", "outcome", "", 1,
  "absence", "Overall absence, recorded (% of sessions, the model input)", "absence", "%", 1,
  "absence_model", "Overall absence, modelled from intake and region (% of sessions)", "absence", "%", 1,
  "fsm", "Disadvantaged pupils (% FSM6)", "input", "%", 1,
  "ks2_c", "Prior attainment (KS2, centred)", "input", "", 2,
  "eal", "English as an additional language (%)", "input", "%", 1,
  "l4", "Neighbourhood education (% level 4+)", "input", "%", 1,
  "sen_support", "SEN support (%)", "input", "%", 1,
  "sen_ehcp", "Education, health and care plans (%)", "input", "%", 1,
  "mobile", "Pupil mobility (%)", "input", "%", 1)

# ---- 2018/19, the last year before the pandemic: absence only ----------------------------------
# Recorded: full-year overall absence from DfE's school-level file (the same file and basis as the
# model input), for state-funded secondaries that are the same school as one in the sample above,
# followed through changes of URN with R/09's GIAS successor chains.
# Modelled: R/65's model for 2018/19, on 2018/19's own intake (January 2019 census; January 2020
# ethnicity and SEN primary need; 2021/22's KS2 and mobility, the nearest published).
num <- function(x) suppressWarnings(as.numeric(x))
raw <- fread(here::here("data", "cache", "absence_api_raw.csv"), colClasses = "character",
             select = c("time_period", "geographic_level", "education_phase", "school_urn", "sess_overall_percent"))
a19 <- raw[time_period == "201819" & geographic_level == "School" & education_phase == "State-funded secondary",
           .(URN = as.integer(school_urn), absence = num(sess_overall_percent))][!is.na(absence) & absence > 0]
a19 <- merge(a19, chain, by = "URN")
samp <- unique(merge(as.data.table(out)[, .(URN, region = as.character(region))], chain, by = "URN")[, .(cid, region)], by = "cid")
a19 <- merge(a19, samp, by = "cid")
a19 <- a19[order(cid, -absence)][!duplicated(cid)]          # a school seen under two URNs in one year: keep one
a19 <- merge(a19, now, by = "cid", all.x = TRUE)

mod19 <- AY$P[year == "2018/19", .(URN_now = URN, absence_model = model)]
pre <- merge(a19, mod19, by = "URN_now", all.x = TRUE)[, .(URN = cid, year = "2018-19", region, absence, absence_model)] |> as_tibble()

# The inputs that come from the January school census (the same CSCP census file as the model's own
# inputs: r > 0.999 against them in 2024/25): EAL, SEN support, EHCP, and whole-school FSM6. The model's
# disadvantage term is the KS4 cohort's (performance tables, not published for 2018/19 by the
# service now); whole-school FSM6 is shown beside it for every year (r = 0.97 with it in 2024/25).
# KS2 (2014 tests, levels not scaled scores) and mobility (performance tables) are not available.
pn <- function(x) suppressWarnings(readr::parse_number(as.character(x)))
census <- function(ay) readr::read_csv(here::here("data", "extracted", ay, "england_census.csv"),
                                       col_types = readr::cols(.default = "c"), progress = FALSE) |>
  transmute(URN = suppressWarnings(as.integer(URN)), eal = pn(PNUMEAL), sen_support = pn(PSENELK),
            sen_ehcp = pn(PSENELSE), fsm_ever = pn(PNUMFSMEVER)) |> filter(!is.na(URN))
c19 <- as.data.table(census("2018-2019"))[chain, on = "URN", nomatch = 0][, !"URN"]
c19 <- c19[!duplicated(cid)]
pre <- pre |> left_join(as_tibble(c19), by = c("URN" = "cid"))
out <- out |> left_join(d |> transmute(URN, year = as.character(year_label), fsm_ever = pn(PNUMFSMEVER)) |>
                          distinct(URN, year, .keep_all = TRUE) |> mutate(year = factor(year, levels(out$year))),
                        by = c("URN", "year"))
VARS <- VARS |> add_row(var = "fsm_ever", label = "Disadvantaged pupils, whole school (% FSM6, census)", kind = "input", unit = "%", dp = 1, .after = 5)
message("2018/19: ", nrow(pre), " schools with recorded absence, ", sum(!is.na(pre$absence_model)), " modelled")

saveRDS(list(d = out, pre = pre, vars = VARS, built = Sys.Date()), here::here("data", "distributions.rds"))
message(nrow(out), " school-years; ", n_distinct(out$URN), " schools")
print(out |> group_by(year) |> summarise(n = n(), va = mean(va_all, na.rm = TRUE), att8 = mean(att8_all), abs = mean(absence),
                                         abs_m = mean(absence_model, na.rm = TRUE), n_abs_m = sum(!is.na(absence_model))))
