# 64_distributions.R - The model's outcomes and inputs, school by school, by year and region
# ---------------------------------------------------------------------------
# For the method page's summary statistics (method.qmd #sec-distributions): one row a school-year
# in the all-pupils model's sample (model_rows(), R/00_config.R), 2021/22 to 2024/25, with
#   outcomes  value added v2.1 (against England, each school-year, R/02) and Attainment 8, for all,
#             disadvantaged and non-disadvantaged pupils (each group's own model sample, so a
#             school-year can have a value for all pupils and not for a group)
#   absence   recorded overall absence (the model input, full year) and modelled absence: what
#             the absence model expects from the school's intake and region (R/59: R/08's
#             specification refitted each year, January 2026 characteristics)
#   inputs    the model's continuous terms on their natural scale: disadvantage (% FSM6), EAL %,
#             KS2 prior attainment (centred), neighbourhood education (% level 4+), SEN support %,
#             EHCP %, pupil mobility %
# Input: data/inputs.rds (R/01, not committed), data/va_v2.rds, data/abie_benchmark.rds.
# Output: data/distributions.rds (committed, so the page renders without R/01).
#                                                              Rscript R/64_distributions.R
# ---------------------------------------------------------------------------
source(here::here("R", "00_config.R"))
d <- readRDS(here::here("data", "inputs.rds"))
V <- readRDS(here::here("data", "va_v2.rds"))
AB <- readRDS(here::here("data", "abie_benchmark.rds"))

m <- model_rows(d, "all") |>
  transmute(URN, year = as.character(year_label), region = as.character(gor_name), LANAME = as.character(LANAME),
            att8_all = ATT8SCR, att8_disadvantaged = ATT8SCR_FSM6CLA1A, att8_non_disadvantaged = ATT8SCR_NFSM6CLA1A,
            absence = PERCTOT, fsm = PTFSM6CLA1A, eal = PNUMEAL, ks2_c, l4, sen_support, sen_ehcp, mobile)
va <- V$school_years |> filter(group %in% c("all", "disadvantaged", "non_disadvantaged")) |>
  group_by(URN, year = year_label, group) |> summarise(va = mean(va_nat), .groups = "drop") |>
  tidyr::pivot_wider(names_from = group, values_from = va, names_prefix = "va_")
abs_m <- AB$B |> as_tibble() |> transmute(URN, year = sub("/", "-", year), absence_model = model)
out <- m |> left_join(va, by = c("URN", "year")) |> left_join(abs_m, by = c("URN", "year"))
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
# Modelled: R/59's yearly model fitted to 2018/19 absence. As in R/59 every year uses the January
# 2026 characteristics, so for 2018/19 it says what today's intake would have predicted then.
suppressPackageStartupMessages({ library(data.table); library(lme4) })
num <- function(x) suppressWarnings(as.numeric(x))
X <- readRDS(here::here("data", "absence_change.rds"))
chain <- unique(as.data.table(X$series)[, .(URN, cid)])
now <- as.data.table(X$now)[, .(cid, URN_now)]
raw <- fread(here::here("data", "cache", "absence_api_raw.csv"), colClasses = "character",
             select = c("time_period", "geographic_level", "education_phase", "school_urn", "sess_overall_percent"))
a19 <- raw[time_period == "201819" & geographic_level == "School" & education_phase == "State-funded secondary",
           .(URN = as.integer(school_urn), absence = num(sess_overall_percent))][!is.na(absence) & absence > 0]
a19 <- merge(a19, chain, by = "URN")
samp <- unique(merge(as.data.table(out)[, .(URN, region = as.character(region))], chain, by = "URN")[, .(cid, region)], by = "cid")
a19 <- merge(a19, samp, by = "cid")
a19 <- a19[order(cid, -absence)][!duplicated(cid)]          # a school seen under two URNs in one year: keep one
a19 <- merge(a19, now, by = "cid", all.x = TRUE)

AC <- readRDS(here::here("data", "absence_causes.rds"))
D <- as.data.table(readRDS(here::here("data", "absence_school_frame.rds")))
CONT <- AC$cont; FACT <- AC$fact
Z <- copy(D)[, (names(CONT)) := lapply(.SD, function(x) (x - mean(x)) / sd(x)), .SDcols = names(CONT)]
dd <- merge(Z[, !c("overall")], a19[!is.na(URN_now), .(URN = URN_now, overall = absence)], by = "URN")
dd[, .y := log(overall + 0.1)]
m19 <- lmer(as.formula(paste(".y ~", paste(c(names(CONT), names(FACT)), collapse = " + "), "+ (1 | region / la)")),
            data = dd, REML = TRUE, control = CTRL)
lp <- predict(m19, re.form = ~ (1 | region))
mod19 <- data.table(URN_now = dd$URN, absence_model = exp(lp) * mean(exp(dd$.y - lp)) - 0.1)
pre <- merge(a19, mod19, by = "URN_now", all.x = TRUE)[, .(URN = cid, year = "2018-19", region, absence, absence_model)] |> as_tibble()
message("2018/19: ", nrow(pre), " schools with recorded absence, ", sum(!is.na(pre$absence_model)), " modelled")

saveRDS(list(d = out, pre = pre, vars = VARS, built = Sys.Date()), here::here("data", "distributions.rds"))
message(nrow(out), " school-years; ", n_distinct(out$URN), " schools")
print(out |> group_by(year) |> summarise(n = n(), va = mean(va_all, na.rm = TRUE), att8 = mean(att8_all), abs = mean(absence),
                                         abs_m = mean(absence_model, na.rm = TRUE), n_abs_m = sum(!is.na(absence_model))))
