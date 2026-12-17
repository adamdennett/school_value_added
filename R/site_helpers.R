# site_helpers.R - Colours, formats, charts and the map for the v2 site
# ---------------------------------------------------------------------------
# The palette is the current UCL one, led by its lighter purples. Charts
# need more contrast than the site's surfaces, so they use the dark, bright
# and mid purples with a deepened heritage blue for the "below" side of
# value added. Sourced by every page; not run on its own.
# ---------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(ggplot2); library(scales); library(knitr); library(kableExtra)
  library(sf)    # so subsetting the district boundaries keeps their geometry
})
source(here::here("R", "00_config.R"))

INK <- "#1a1a2e"; DPURPLE <- "#361a54"; BPURPLE <- "#993bff"; MPURPLE <- "#ba82ff"
LPURPLE <- "#ddbdff"; PPURPLE <- "#eedeff"; HERITAGE <- "#30d6ff"; BLUE <- "#1f7fa0"
GREY <- "#6b6680"; LIGHT <- "#d3cde0"

# Names the review page (carried over from the original project) expects
PURPLE <- DPURPLE; TEAL <- DPURPLE; WARM <- BLUE; BAD <- BLUE
AREA_COL <- c("Brighton and Hove" = DPURPLE, "East Sussex" = BPURPLE, "West Sussex" = BLUE,
              "Mid Sussex" = MPURPLE, "South East" = GREY, "England" = INK, "Sussex" = INK)
GROUP_COL <- c("All pupils" = DPURPLE, "Disadvantaged" = BPURPLE, "Non-disadvantaged" = MPURPLE,
               "Girls" = BLUE, "Boys" = GREY)

theme_note <- function(base = 12) {
  theme_minimal(base_size = base) +
    theme(plot.title = element_text(face = "bold", colour = DPURPLE),
          plot.subtitle = element_text(colour = GREY, size = rel(0.9)),
          plot.title.position = "plot", axis.title = element_text(colour = GREY, size = rel(0.9)),
          panel.grid.minor = element_blank(), legend.position = "bottom",
          strip.text = element_text(face = "bold", colour = DPURPLE))
}

kt <- function(df, ...) knitr::kable(df, format = "html", ...) |>
  kableExtra::kable_styling(bootstrap_options = c("striped", "hover", "condensed"),
                            full_width = FALSE, font_size = 12)

yr  <- function(x) paste0(substr(x, 1, 4), "/", substr(x, 5, 6))
yl  <- function(x) sub("-", "/", x)
ord <- function(n) { n <- round(n); s <- ifelse(n %% 100 %in% 11:13, "th",
  c("th", "st", "nd", "rd", rep("th", 6))[n %% 10 + 1]); paste0(n, s) }
pts <- function(x, d = 1) sprintf(paste0("%.", d, "f"), x)
pp  <- pts
pct <- function(x) 100 * (exp(x) - 1)
sgn <- function(x, d = 1) sprintf(paste0("%+.", d, "f"), x)
and_list <- function(x) { x <- as.character(x)
  if (length(x) <= 1) return(paste(x, collapse = ""))
  paste(paste(head(x, -1), collapse = ", "), "and", tail(x, 1)) }
slug <- function(x) gsub("[^a-z]+", "_", tolower(x))

# ---- Value added ----------------------------------------------------------
load_va <- function() readRDS(here::here("data", "va_v2.rds"))

#' One row a school: its attributes, v2 value added for every group (shrunk,
#' against England, with interval), and v1 for comparison
va_wide <- function(V) {
  w <- V$va |>
    select(URN, group, years, va_shrunk, va_lo, va_hi, va_nat, va_la, sig) |>
    pivot_wider(names_from = group, values_from = c(years, va_shrunk, va_lo, va_hi, va_nat, va_la, sig),
                names_glue = "{.value}_{group}")
  v1 <- V$v1 |> select(URN, group, va_v1) |>
    pivot_wider(names_from = group, values_from = va_v1, names_glue = "v1_{group}")
  out <- V$schools |> inner_join(w, by = "URN") |> left_join(v1, by = "URN")
  # Value added allowing for the kind of absence, published beside the headline
  if (!is.null(V$va_kind)) out <- out |> left_join(
    V$va_kind |> select(URN, group, va_shrunk) |>
      pivot_wider(names_from = group, values_from = va_shrunk, names_glue = "va_kind_{group}"), by = "URN")
  # Provisional 2025/26, predicted from the fitted model (R/05_provisional_2526.R)
  pv <- load_prov()
  if (!is.null(pv)) out <- out |> left_join(
    pv$va |> select(URN, group, va_2526) |>
      pivot_wider(names_from = group, values_from = va_2526, names_glue = "va_2526_{group}"), by = "URN")
  # One Ofsted column with no gaps: the report card where a school has one;
  # otherwise, for an inspection between September 2024 and November 2025
  # that gave no overall grade, the most common of its key judgements;
  # otherwise its last graded inspection. The report card's grade names and
  # the old scale's are disjoint, so one column can carry both and the grade
  # alone says which.
  if (!"ofsted_nog" %in% names(out)) out$ofsted_nog <- NA_character_
  out |> mutate(ofsted_combined = coalesce(ofsted_rc, ofsted_nog, ofsted_model))
}

#' Every school's value added year by year, against England (unshrunk), for
#' every group: the model years, then provisional 2025/26 flagged as such
va_years <- function(V = load_va()) {
  # Two schools that later merged can share a year under one identity: average them
  yrs <- V$school_years |> group_by(URN, group, year_label) |>
    summarise(va = mean(va_nat), .groups = "drop") |> mutate(provisional = FALSE)
  pv <- load_prov()
  if (!is.null(pv)) yrs <- bind_rows(yrs, pv$va |> transmute(URN, group, year_label = pv$year,
                                                             va = va_2526, provisional = TRUE))
  yrs
}

#' A moving average of yearly value added, centred on `centre`, over a
#' window of n years (odd), using whichever years in the window a school has.
#' Returns one row a school and group: the average and how many years it used.
centred_ma <- function(yrs, centre, n = 3) {
  all_years <- sort(unique(yrs$year_label))
  i <- match(centre, all_years); h <- (n - 1) %/% 2
  win <- all_years[max(1, i - h):min(length(all_years), i + h)]
  yrs |> filter(year_label %in% win) |>
    group_by(URN, group) |>
    summarise(ma = mean(va, na.rm = TRUE), years_used = sum(!is.na(va)),
              includes_provisional = any(provisional), .groups = "drop") |>
    mutate(centre = centre, window = n)
}

#' A fixed, national colour scale for each diverging map measure: the
#' 97.5th percentile of |value| across England's schools. Schools beyond it
#' take the end colour (legends read "<=" / ">="), so a single extreme
#' school cannot wash out an area, and a colour means the same everywhere.
colour_caps <- function() {
  V <- load_va()
  w <- va_wide(V)
  f <- here::here("data", "place_absence.rds")
  if (file.exists(f)) {
    pa <- readRDS(f)
    w <- w |> left_join(pa$abs_schools |> select(URN, abs_excess), by = "URN") |>
      left_join(pa$va_m2 |> filter(group == "all") |> select(URN, va_m2), by = "URN")
  }
  vars <- intersect(c(grep("^va_shrunk_|^va_2526_|^va_kind_", names(w), value = TRUE), "v1_all", "abs_excess", "va_m2"), names(w))
  c(sapply(vars, function(v) round(unname(quantile(abs(w[[v]]), 0.975, na.rm = TRUE)), 1)), att_bench_caps())
}

#' Provisional 2025/26 value added, or NULL before it has been built
load_prov <- function() {
  f <- here::here("data", "va_2526_provisional.rds")
  if (file.exists(f)) readRDS(f) else NULL
}

#' The sentence every provisional figure carries
PROV_NOTE <- paste("2025/26 is provisional: predicted from the v2.1 model using DfE's provisional KS4",
                   "results (October 2026), with absence bridged from autumn and spring and the intake",
                   "data not yet published carried forward. It will be updated with the revised KS4",
                   "release in February 2027.")

#' A school's value added as "+2.1 (+0.8 to +3.4)"
va_txt <- function(v, lo, hi) ifelse(is.na(v), "", sprintf("%+.1f (%+.1f to %+.1f)", v, lo, hi))

#' Each school's v2 value added with its interval, for chosen groups
fig_va <- function(w, groups = c("all", "disadvantaged", "non_disadvantaged"), title = NULL) {
  long <- bind_rows(lapply(groups, function(g) tibble(
    SCHNAME = w$SCHNAME, group = GROUP_LABELS[[g]], v = w[[paste0("va_shrunk_", g)]],
    lo = w[[paste0("va_lo_", g)]], hi = w[[paste0("va_hi_", g)]]))) |>
    filter(!is.na(v))
  ord_s <- long |> filter(group == GROUP_LABELS[[groups[1]]]) |> arrange(v) |> pull(SCHNAME)
  long |>
    mutate(SCHNAME = factor(SCHNAME, unique(c(ord_s, setdiff(long$SCHNAME, ord_s)))),
           group = factor(group, GROUP_LABELS[groups])) |>
    ggplot(aes(v, SCHNAME, colour = group)) +
    geom_vline(xintercept = 0, colour = GREY) +
    geom_errorbarh(aes(xmin = lo, xmax = hi), height = 0, alpha = 0.5,
                   position = position_dodge(width = 0.6)) +
    geom_point(size = 2.2, position = position_dodge(width = 0.6)) +
    scale_colour_manual(values = GROUP_COL, name = NULL) +
    labs(x = "Value added against England (Attainment 8 points, shrunk, 95% interval)", y = NULL,
         title = title) +
    theme_note(12) + theme(axis.text.y = element_text(size = 10.5, colour = INK))
}

# ---- Decomposition: why an area's average differs from England's ---------
COMP_ORDER <- c("Absence", "Prior attainment (KS2)", "Disadvantage", "English as an additional language",
                "Special educational needs", "Pupil mobility", "Neighbourhood education",
                "Single-sex school", "School stops at 16", "Admissions (selection)", "Region", "Local authority",
                "Year", "Unexplained (school)")

#' Each component's mean contribution in the area minus England's, in
#' approximate Attainment 8 points. Exact on the log scale; the pieces sum
#' to the gap in mean log Attainment 8.
decompose <- function(V, urns, area, groups = c("all", "disadvantaged", "non_disadvantaged")) {
  bind_rows(lapply(groups, function(g) {
    cg <- V$contrib |> filter(group == g)
    in_a <- cg$URN %in% urns
    cols <- intersect(COMP_ORDER, names(cg))
    gm <- exp(mean(cg$log_obs))
    tibble(area = area, group = GROUP_LABELS[[g]], component = cols,
           log_gap = sapply(cols, function(k) mean(cg[[k]][in_a], na.rm = TRUE) - mean(cg[[k]], na.rm = TRUE)),
           area_att8 = exp(mean(cg$log_obs[in_a])), nat_att8 = gm) |>
      mutate(points = log_gap * nat_att8, rows = sum(in_a))
  }))
}

fig_decomp <- function(dec, title = "What separates the area's results from England's") {
  lab <- dec |> distinct(area, group, area_att8, nat_att8) |>
    mutate(txt = sprintf("%.1f vs England %.1f", area_att8, nat_att8))
  dec |>
    mutate(component = factor(component, rev(COMP_ORDER)),
           dir = ifelse(points < 0, "Pulls below England", "Lifts above England")) |>
    ggplot(aes(points, component, fill = dir)) +
    geom_col(width = 0.7) +
    geom_vline(xintercept = 0, colour = GREY) +
    geom_label(data = lab, aes(x = Inf, y = 2, label = txt), inherit.aes = FALSE, hjust = 1.02,
               size = 2.8, colour = INK, fill = "white", label.size = 0) +
    facet_grid(area ~ group) +
    scale_fill_manual(values = c("Pulls below England" = BLUE, "Lifts above England" = DPURPLE), name = NULL) +
    labs(x = "Approximate Attainment 8 points", y = NULL, title = title,
         subtitle = "Each bar is one factor's contribution; they sum to the gap") +
    theme_note(10)
}

# ---- The map --------------------------------------------------------------
source(here::here("R", "map_js.R"))

MAP_VARS <- tribble(
  ~var,              ~label,                                                     ~group,           ~scale, ~good,  ~dp, ~unit,
  "va_shrunk_all",   "Value added v2.1, all pupils",                               "Value added",    "div",  "high", 1,   " pts",
  "va_shrunk_disadvantaged", "Value added v2.1, disadvantaged pupils",             "Value added",    "div",  "high", 1,   " pts",
  "va_shrunk_non_disadvantaged", "Value added v2.1, non-disadvantaged pupils",     "Value added",    "div",  "high", 1,   " pts",
  "va_shrunk_girls", "Value added v2.1, girls",                                    "Value added",    "div",  "high", 1,   " pts",
  "va_shrunk_boys",  "Value added v2.1, boys",                                     "Value added",    "div",  "high", 1,   " pts",
  "va_kind_all",     "Value added allowing for the kind of absence, all pupils", "Value added",  "div",  "high", 1,   " pts",
  "va_kind_disadvantaged", "Value added allowing for the kind of absence, disadvantaged pupils", "Value added", "div", "high", 1, " pts",
  "va_kind_non_disadvantaged", "Value added allowing for the kind of absence, non-disadvantaged pupils", "Value added", "div", "high", 1, " pts",
  "va_m2",           "Value added with no allowance for absence, all pupils",    "Value added",    "div",  "high", 1,   " pts",
  "va_2526_all",     "Value added 2025/26 PROVISIONAL, all pupils",              "Value added",    "div",  "high", 1,   " pts",
  "v1_all",          "Value added v1 (published, within the LA), all pupils",    "Value added",    "div",  "high", 1,   " pts",
  "abs_excess",      "Absence above or below what the intake predicts, 2021/22 to 2024/25", "Attendance", "div", "low", 1, " pp",
  "absence",         "Overall absence, 2024/25",                                 "Attendance",     "seq",  "low",     1,   "%",
  "persistent",      "Persistent absence, 2024/25",                              "Attendance",     "seq",  "low",     1,   "%",
  "illness",         "Illness absence, autumn and spring 2025/26",               "Attendance",     "seq",  "low",     1,   "%",
  "unauth",          "Unauthorised absence, autumn and spring 2025/26",          "Attendance",     "seq",  "low",     1,   "%",
  "reduced",         "Reduced timetables, autumn and spring 2025/26",            "Attendance",     "seq",  "low",     2,   "%",
  "susp_rate",       "Suspensions per 100 pupils, 2024/25",                      "Attendance",     "seq",  "low",     1,   "",
  "att8",            "Attainment 8, all pupils, 2024/25",                        "Results",        "seq",  "high",     1,   "",
  "att8_dis",        "Attainment 8, disadvantaged pupils, 2024/25",              "Results",        "seq",  "high",     1,   "",
  "att8_non",        "Attainment 8, other pupils, 2024/25",                      "Results",        "seq",  "high",     1,   "",
  "fsm",             "Disadvantaged pupils (FSM6) %",                            "Intake",         "seq",  "",     1,   "%",
  "ks2_c",           "Prior attainment at KS2 (centred)",                        "Intake",         "seq",  "",     1,   "",
  "eal",             "English as an additional language, 2024/25",               "Intake",         "seq",  "",     1,   "%",
  "sen_support",     "SEN support, 2024/25",                                     "Intake",         "seq",  "",     1,   "%",
  "sen_ehcp",        "Education, health and care plans, 2024/25",               "Intake",         "seq",  "",     1,   "%",
  "mobile",          "Pupil mobility %",                                         "Intake",         "seq",  "",     1,   "%",
  "l4",              "Neighbourhood education (% level 4+)",                     "Intake",         "seq",  "",     1,   "%",
  "pupils_roll",     "Pupils on roll, 2024/25",                                  "Intake",         "seq",  "",     0,   "",
  "gov",             "Who runs it, 2024/25",                                     "The school",     "cat",  "",     0,   "",
  "ofsted_rc",       "Ofsted report card, achievement (since November 2025)",    "The school",     "cat",  "",     0,   "",
  "ofsted",          "Ofsted rating, last graded inspection before September 2024", "The school",  "cat",  "",     0,   "",
  "ofsted_combined", "Ofsted, report card where there is one, else the latest graded judgements", "The school", "cat", "", 0, "",
  "religion",        "Religious character",                                      "The school",     "cat",  "",     0,   "")

# Ofsted grades run good to bad, so they take the reader's chosen colour
# scheme (the Colours menu): good in its good colour, bad in its bad one.
# The report card and the old graded inspection are two regimes on one map,
# so each grade has a sibling shade in the other: two greens, two yellows,
# two reds under red, amber and green, and likewise in the other schemes.
#   Exceptional ~ Outstanding, Strong ~ Good, Needs attention ~ Requires
#   Improvement, Urgent improvement ~ Inadequate; Expected has no twin.
OFSTED_PALS <- list(
  prgn = list(rc = c("Exceptional" = "#00441b", "Strong standard" = "#1b7837",
                     "Expected standard" = "#a6dba0", "Needs attention" = "#c2a5cf",
                     "Urgent improvement" = "#762a83"),
              graded = c("Outstanding" = "#01665e", "Good" = "#35978f",
                         "Requires Improvement" = "#f1b6da", "Inadequate" = "#c51b7d")),
  rag = list(rc = c("Exceptional" = "#006837", "Strong standard" = "#1a9850",
                    "Expected standard" = "#c7e9a0", "Needs attention" = "#fdae61",
                    "Urgent improvement" = "#e8432d"),
             graded = c("Outstanding" = "#00695c", "Good" = "#4db6ac",
                        "Requires Improvement" = "#fee34d", "Inadequate" = "#99001c")),
  rdylbu = list(rc = c("Exceptional" = "#313695", "Strong standard" = "#4575b4",
                       "Expected standard" = "#d1e5f0", "Needs attention" = "#fdae61",
                       "Urgent improvement" = "#e8432d"),
                graded = c("Outstanding" = "#00727f", "Good" = "#41b6c4",
                           "Requires Improvement" = "#fee34d", "Inadequate" = "#99001c")))
ofsted_cats <- function(p) list(ofsted_rc = p$rc, ofsted = p$graded,
                                ofsted_combined = c(p$rc, p$graded))
# The scheme-dependent category colours, for the maps' scripts to swap in
MAP_CATS_BY_SCHEME <- lapply(OFSTED_PALS, ofsted_cats)

MAP_CATS <- c(list(
  gov = c("Maintained" = DPURPLE, "Multi-academy trust, converter or free school" = BPURPLE,
          "Multi-academy trust, sponsored" = BLUE, "Single-academy trust or not recorded" = GREY),
  religion = c("None" = GREY, "Church of England" = BPURPLE, "Roman Catholic" = DPURPLE,
               "Christian" = HERITAGE, "Other faith" = BLUE)),
  ofsted_cats(OFSTED_PALS$prgn))

#' The category colours as JSON for a map's payload: the defaults, and the
#' Ofsted sets for each colour scheme
cats_json <- function(cats = MAP_CATS) {
  list(cats = jsonlite::toJSON(lapply(cats, as.list), auto_unbox = TRUE),
       cats_s = jsonlite::toJSON(lapply(MAP_CATS_BY_SCHEME, function(s) lapply(s, as.list)),
                                 auto_unbox = TRUE))
}

# Which regime each grade belongs to, for the legend. Defined for every
# grade, not just the first of each block, so a regime whose top grade has
# no schools on this map still gets its heading.
MAP_CAT_HEADS <- list(ofsted_combined = c(
  "Exceptional" = "Report card, since November 2025",
  "Strong standard" = "Report card, since November 2025",
  "Expected standard" = "Report card, since November 2025",
  "Needs attention" = "Report card, since November 2025",
  "Urgent improvement" = "Report card, since November 2025",
  "Outstanding" = "No report card yet: most common key judgement of a Sep 2024 to Nov 2025 inspection, else the last graded inspection",
  "Good" = "No report card yet: most common key judgement of a Sep 2024 to Nov 2025 inspection, else the last graded inspection",
  "Requires Improvement" = "No report card yet: most common key judgement of a Sep 2024 to Nov 2025 inspection, else the last graded inspection",
  "Inadequate" = "No report card yet: most common key judgement of a Sep 2024 to Nov 2025 inspection, else the last graded inspection"))

MAP_NONE <- c(ofsted_rc = "no report card yet", gov = "not recorded",
              ofsted_combined = "never inspected, or not recorded")

#' The attendance, results and intake measures of the original area
#' documents (load_area_v1()), added to the area's schools for the map. The
#' original project keys schools by their published URN, so a school that
#' has since merged is matched on that.
map_extra <- function(w, X) {
  key <- function(src) {
    u <- as.integer(src$URN)
    i <- match(w$URN, u)
    if ("urn_published" %in% names(w)) i <- ifelse(is.na(i), match(w$urn_published, u), i)
    i
  }
  s <- X$schools |> transmute(URN, persistent, att8_dis, att8_non, eal, sen_support, sen_ehcp,
                              ofsted, religion = case_when(religion %in% c("Does not apply", "None") | is.na(religion) ~ "None",
                                                          religion %in% c("Church of England", "Roman Catholic", "Christian") ~ religion,
                                                          TRUE ~ "Other faith"),
                              pupils_roll = pupils)
  r <- X$sch_reasons |> transmute(URN = urn, illness, unauth = unauth_other, reduced)
  e <- X$excl_schools |> filter(time_period == max(time_period)) |> transmute(URN = urn, susp_rate)
  for (src in list(s, r, e)) {
    i <- key(src)
    for (v in setdiff(names(src), c("URN", names(w)))) w[[v]] <- src[[v]][i]
  }
  w
}

#' The area's schools within its district boundaries, coloured by a measure
#' chosen from a menu above the map (value added v2 by default)
map_schools <- function(w, lads, height = 520, X = NULL) {
  COLOUR_CAPS <- colour_caps()
  if (!is.null(X)) w <- map_extra(w, X)
  AB <- att_bench_cols()
  if (!is.null(AB)) w <- w |> select(-any_of(setdiff(names(AB), "URN"))) |> left_join(AB, by = "URN")
  MV <- map_vars_all()
  lad_c <- suppressWarnings(sf::st_coordinates(sf::st_point_on_surface(lads)))
  bb <- sf::st_bbox(lads)
  dat <- w |>
    mutate(pupils = coalesce(pupils, 900),
           tip = sprintf(paste0("<b>%s</b> (%s)<br>Value added v2.1: all %s, disadvantaged %s, girls %s, boys %s",
                                "<br>Value added v1 (published): %s<br>Attainment 8 %.1f, FSM %.0f%%, absence %.1f%%%s",
                                "<br>Ofsted latest: %s%s"),
                         SCHNAME, coalesce(lad, LANAME),
                         ifelse(is.na(va_shrunk_all), "n/a", sgn(va_shrunk_all)),
                         ifelse(is.na(va_shrunk_disadvantaged), "n/a", sgn(va_shrunk_disadvantaged)),
                         ifelse(is.na(va_shrunk_girls), "n/a", sgn(va_shrunk_girls)),
                         ifelse(is.na(va_shrunk_boys), "n/a", sgn(va_shrunk_boys)),
                         ifelse(is.na(v1_all), "n/a", sgn(v1_all)), att8, fsm, absence,
                         if ("abs_excess" %in% names(w)) ifelse(is.na(abs_excess), "",
                           sprintf(" (%s pp against intake)", sgn(abs_excess))) else "",
                         coalesce(ofsted_latest, "not known"),
                         ifelse(is.na(run_by), "", paste0("<br>Run by (2024/25): ", run_by)))) |>
    select(SCHNAME, lon, lat, pupils, tip, any_of(MV$var))
  payload <- list(
    schools = jsonlite::toJSON(dat, dataframe = "rows", na = "null", digits = 4),
    vars = jsonlite::toJSON(MV |> filter(var %in% names(dat)) |>
                              mutate(cap = unname(COLOUR_CAPS[var])), dataframe = "rows", na = "null"),
    cats = cats_json()$cats, cats_s = cats_json()$cats_s,
    heads = jsonlite::toJSON(lapply(MAP_CAT_HEADS, as.list), auto_unbox = TRUE),
    none = jsonlite::toJSON(as.list(MAP_NONE), auto_unbox = TRUE))
  leaflet::leaflet(height = height, options = leaflet::leafletOptions(scrollWheelZoom = FALSE)) |>
    leaflet::addProviderTiles("Esri.WorldGrayCanvas") |>
    leaflet::addPolygons(data = lads, color = DPURPLE, weight = 1.5, fill = TRUE,
                         fillOpacity = 0.03, fillColor = DPURPLE, label = ~lad) |>
    leaflet::addLabelOnlyMarkers(lng = lad_c[, 1], lat = lad_c[, 2], label = lads$lad,
      labelOptions = leaflet::labelOptions(noHide = TRUE, textOnly = TRUE,
        style = list(color = DPURPLE, "font-weight" = "bold", "font-size" = "12px"))) |>
    leaflet::fitBounds(bb[["xmin"]], bb[["ymin"]], bb[["xmax"]], bb[["ymax"]]) |>
    htmlwidgets::onRender(MAP_JS, data = payload)
}

# ---- Estimates with intervals, against zero --------------------------------------------------
# For the tables that report an estimate with its 95% interval: one dot and line per estimate,
# a zero line, groups side by side within a row in the site's group colours. Solid dots have
# intervals clear of zero; hollow dots include it. d needs row (top to bottom in the order
# given), b and se; group and panel are optional. Rows are shared across panels.
CI_NOTE <- "Dots are estimates and lines their 95% intervals; solid dots have intervals clear of zero."
ci_plot <- function(d, xlab, ncol = 2, free_x = FALSE, wrap = 46) {
  d <- as.data.frame(d); d <- d[is.finite(d$b) & is.finite(d$se), , drop = FALSE]
  if (is.null(d$group)) d$group <- "All pupils"
  rows <- unique(d$row); d$row <- factor(d$row, rev(rows))
  gl <- unique(as.character(d$group)); gl <- c(intersect(names(GROUP_COL), gl), setdiff(gl, names(GROUP_COL))); k <- length(gl)
  cols <- if (all(gl %in% names(GROUP_COL))) GROUP_COL[gl] else setNames(c(DPURPLE, BPURPLE, MPURPLE, BLUE, GREY)[seq_len(k)], gl)
  d$group <- factor(d$group, gl)
  d$y <- as.numeric(d$row) + if (k > 1) (as.numeric(d$group) - (k + 1) / 2) * min(0.22, 0.7 / k) else 0
  d$lo <- d$b - 1.96 * d$se; d$hi <- d$b + 1.96 * d$se; d$fillk <- ifelse(abs(d$b / d$se) >= 1.96, as.character(d$group), "none")
  p <- ggplot(d, aes(y = y, colour = group)) + geom_vline(xintercept = 0, colour = GREY, linewidth = 0.45) +
    geom_linerange(aes(xmin = lo, xmax = hi), linewidth = 0.8) +
    geom_point(aes(x = b, fill = fillk), shape = 21, size = 2.3, stroke = 0.9) +
    scale_fill_manual(values = c(cols, none = "white"), guide = "none") + scale_colour_manual(values = cols, name = NULL) +
    scale_y_continuous(breaks = seq_along(levels(d$row)), labels = stringr::str_wrap(levels(d$row), wrap), expand = expansion(add = 0.5)) +
    labs(x = xlab, y = NULL) + theme_note() + theme(panel.grid.major.y = element_blank(), panel.grid.minor.y = element_blank(), legend.position = if (k > 1) "top" else "none")
  if (!is.null(d$panel)) { p$data$panel <- factor(p$data$panel, if (is.factor(d$panel)) levels(d$panel) else unique(as.character(d$panel))); p <- p + facet_wrap(~panel, ncol = ncol, scales = if (free_x) "free_x" else "fixed") }
  p
}

# ---- where each absence-model characteristic comes from -----------------------------
# One row per characteristic in the absence models (R/08_absence_causes.R), with
# what it measures and its published source; used by absence_causes.qmd and the
# area pages (templates/area.qmd).
EES <- "https://explore-education-statistics.service.gov.uk/find-statistics/"
SRC_SPC <- sprintf("[DfE, *Schools, pupils and their characteristics*](%sschool-pupils-and-their-characteristics), January 2026, school level", EES)
SRC_SEN <- sprintf("[DfE, *Special educational needs in England*](%sspecial-educational-needs-in-england), January 2026, school level", EES)
SRC_KS4 <- sprintf("[DfE, *Key stage 4 performance*](%skey-stage-4-performance), school level, latest year", EES)
ABS_VAR_SOURCES <- tibble::tribble(
  ~var,        ~measures,                                                                                   ~source,
  "fsm",       "Pupils known to be eligible for free school meals (%)",                                     SRC_SPC,
  "sen_sup",   "Pupils on SEN support (%)",                                                                 SRC_SEN,
  "ehcp",      "Pupils with an education, health and care plan (%)",                                       SRC_SEN,
  "semh",      "Pupils whose primary need is social, emotional and mental health, EHC plans and SEN support together (%)", SRC_SEN,
  "asd",       "Pupils whose primary need is autistic spectrum disorder, EHC plans and SEN support together (%)", SRC_SEN,
  "learning",  "Pupils whose primary need is a moderate or specific learning difficulty (%)",               SRC_SEN,
  "carer",     "Pupils recorded as young carers (%)",                                                       SRC_SPC,
  "eal",       "Pupils whose first language is known or believed to be other than English (%)",            SRC_SPC,
  "wbri",      "Pupils of White British ethnic origin (%)",                                                 SRC_SPC,
  "grt",       "Pupils of Gypsy/Roma or Traveller of Irish heritage ethnic origin (%)",                     SRC_SPC,
  "girls",     "Girls (%)",                                                                                 SRC_SPC,
  "mobile",    "Pupils in the KS4 cohort who joined the school mid-phase (100 minus the % not mobile)",     SRC_KS4,
  "ks2_c",     "Average KS2 prior attainment of the KS4 cohort (centred)",                                  SRC_KS4,
  "z_l4",      "Share of adults with Level 4+ qualifications in the 150 Output Areas nearest the school (standardised)",
               "[ONS, Census 2021, TS067](https://www.nomisweb.co.uk/datasets/c2021ts067), Output Areas",
  "size",      "Pupils on roll (log headcount)",                                                            SRC_SPC,
  "sixth",     "Whether the school has a sixth form",                                                       SRC_KS4,
  "ADMPOL_PT", "Admissions policy: selective, or non-selective in or outside a selective area",            SRC_KS4,
  "mat",       "Governance: maintained, multi-academy trust, or single-academy trust",                      "[DfE, *Get Information about Schools*](https://get-information-schools.service.gov.uk/)",
  "faith",     "Religious character",                                                                       SRC_SPC,
  "place",     "Rural-urban classification of the school's location (three bands)",                         SRC_SPC,
  "region",    "Region",                                                                                    SRC_SPC)
ABS_OUTCOME_SOURCE <- sprintf("[DfE, *Pupil absence in schools in England: autumn and spring terms*](%spupil-absence-in-schools-in-england-autumn-and-spring-terms), 2025/26, school level", EES)
# Markdown links and italics to HTML, for sources shown inside kable tables
md2html <- function(x) {
  x <- gsub("[[]([^]]+)[]][(]([^)]+)[)]", "<a href=\"\\2\">\\1</a>", x)
  gsub("[*]([^*]+)[*]", "<i>\\1</i>", x)
}
#' The source table for the absence characteristics, as an HTML kable
abs_sources_table <- function(labels) {
  ABS_VAR_SOURCES |> dplyr::mutate(Characteristic = unname(labels[var]), Measures = measures, Source = md2html(source)) |>
    dplyr::filter(!is.na(Characteristic)) |> dplyr::select(Characteristic, Measures, Source) |>
    kt(escape = FALSE, align = "lll")
}

# ---- Expected absence, two ways (R/62), for every map ------------------------------------------
# Each school's recorded absence in autumn and spring 2025/26, what our model expects from its
# intake and region, and the median and top quarter of its 20 rebuilt DfE-style similar schools,
# for the seven measures; and the differences between them. Columns are prefixed ab_ on the maps.
# A note template may replace a diverging measure's legend note: {bad} and {good} become the
# colour scheme's words.
ATT_BENCH_OUT <- c(overall = "Overall absence", illness = "Illness absence", appointments = "Medical appointments",
                   auth_other = "Other authorised absence", unauth = "Unauthorised absence",
                   persistent = "Persistent absence", severe = "Severe absence")
ATT_BENCH_SHORT <- c(overall = "Overall", illness = "Illness", appointments = "Appointments", auth_other = "Other auth.",
                     unauth = "Unauth.", persistent = "Persistent", severe = "Severe")
att_bench_vars <- function() {
  G1 <- "Expected absence, autumn and spring 2025/26"; G2 <- "Absence against expectation, 2025/26"
  dp <- function(o) if (o == "appointments") 2 else 1
  a <- bind_rows(lapply(names(ATT_BENCH_OUT), function(o) {
    L <- ATT_BENCH_OUT[[o]]; S <- ATT_BENCH_SHORT[[o]]; q <- o %in% c("overall", "persistent")
    tibble(var = paste0("ab_", o, c("_actual", "_model", "_similar_median", if (q) c("_model_q1", "_similar_q1", "_1819_actual", "_1819_similar_median"))),
           label = paste0(L, c(": recorded", ": expected from the intake (our model)", ": similar schools' median (DfE-style, rebuilt)",
                               if (q) c(": top quarter for this intake (our model's target)", ": similar schools' top quarter (DfE-style target, rebuilt)", ": recorded before the pandemic (autumn and spring 2018/19)", ": similar schools' median before the pandemic (2018/19)"))),
           short = paste0(S, c(" recorded", " expected (model)", " similar median", if (q) c(" target (model)", " target (similar)", " 2018/19", " similar median 2018/19"))),
           group = G1, scale = "seq", good = "low", dp = dp(o), unit = "%", note = NA_character_)
  }))
  hard <- "{bad}: the similar schools ask for less absence than the intake predicts (harder); {good}: more (easier)"
  b <- bind_rows(lapply(names(ATT_BENCH_OUT), function(o) {
    L <- ATT_BENCH_OUT[[o]]; S <- ATT_BENCH_SHORT[[o]]
    tibble(var = paste0("ab_", o, c("_actual_vs_model", "_actual_vs_similar", "_similar_vs_model")),
           label = paste0(L, c(": recorded against our model's expectation", ": recorded against similar schools' median",
                               ": DfE-style benchmark against our model's expectation")),
           short = paste0(S, c(" vs model", " vs similar", " similar vs model")),
           group = G2, scale = "div", good = c("low", "low", "high"), dp = dp(o), unit = " pp",
           note = c(NA, "{bad} above the similar schools' median, {good} below", hard))
  }))
  b <- bind_rows(b, tibble(var = "ab_overall_similar_q1_vs_model_q1", label = "Overall absence: DfE-style target against our model's target",
                           short = "Overall target, similar vs model", group = G2, scale = "div", good = "high", dp = 1, unit = " pp",
                           note = "{bad}: the similar schools' top quarter asks for less absence than this intake's top quarter (harder); {good}: more (easier)"))
  b <- bind_rows(b, tibble(var = paste0("ab_", c("overall", "persistent"), "_similar_q1_vs_1819"),
                           label = paste0(c("Overall absence", "Persistent absence"), ": DfE-style target (2025/26) above the same schools' median before the pandemic (2018/19)"),
                           short = paste0(c("Overall", "Persistent"), " target above 2018/19"), group = G2, scale = "seq", good = "", dp = 1, unit = " pp",
                           note = NA_character_))
  # short keys on the maps (each is repeated for every school in the page's data): src is the
  # R/62 column, var the key, e.g. overall_similar_median -> b_ov_s
  OC <- c(overall = "ov", illness = "il", appointments = "ap", auth_other = "ao", unauth = "ua", persistent = "pa", severe = "sa")
  SC <- c(actual = "a", model = "m", similar_median = "s", model_q1 = "mq", similar_q1 = "sq", actual_vs_model = "am",
          actual_vs_similar = "as", similar_vs_model = "sm", similar_q1_vs_model_q1 = "tg", "1819_actual" = "pa", "1819_similar_median" = "ps", similar_q1_vs_1819 = "tp")
  bind_rows(a, b) |>
    mutate(src = sub("^ab_", "", var),
           o = sapply(src, function(s) names(OC)[startsWith(s, paste0(names(OC), "_"))][1]),
           var = paste0("b_", OC[o], "_", SC[substring(src, nchar(o) + 2)])) |>
    select(-o)
}
#' The R/62 columns under their short map keys, by URN (NULL before R/62 has run)
att_bench_cols <- function() {
  f <- here::here("data", "attendance_benchmarks.rds")
  if (!file.exists(f)) return(NULL)
  V <- att_bench_vars(); W <- readRDS(f)$W
  W <- as.data.frame(W)[, c("URN", V$src)]; names(W) <- c("URN", V$var); tibble::as_tibble(W)
}
#' Colour caps for the diverging R/62 measures: the 97.5th percentile of |difference| nationally
att_bench_caps <- function() {
  W <- att_bench_cols(); if (is.null(W)) return(numeric(0))
  v <- att_bench_vars() |> filter(scale == "div") |> pull(var)
  sapply(setNames(v, v), function(x) { q <- unname(quantile(abs(W[[x]]), 0.975, na.rm = TRUE)); if (q < 1) round(q, 2) else round(q, 1) })
}
#' MAP_VARS with the R/62 measures after the attendance ones
map_vars_all <- function() {
  i <- max(which(MAP_VARS$group == "Attendance"))
  bind_rows(MAP_VARS[seq_len(i), ], att_bench_vars() |> select(-short, -src), MAP_VARS[-seq_len(i), ])
}

# ---- Who makes a disadvantage gap (R/68_three_gaps.R) ---------------------------------
# Each pupil group against the same group in England, by year, one panel per measure and a row
# per area: right of zero is better than England's (lower absence counts as better). The line
# joins disadvantaged and non-disadvantaged pupils; the gap is wider than England's by however
# far the non-disadvantaged dot sits right of the disadvantaged one. lev is three_gaps.rds$lev.
GAP_M_ORD <- c("absence", "a8", "arrive", "p8")
GAP_M_SHORT <- c(absence = "Absence", a8 = "Attainment 8", arrive = "Arrival (from KS2)", p8 = "Progress 8")
gap_split_plot <- function(lev, areas) {
  d <- as.data.frame(lev)[lev$area %in% areas, ]
  yl_ <- function(y) paste0(substr(y, 1, 4), "/", substr(y, 5, 6))
  d$m <- factor(GAP_M_SHORT[d$measure], GAP_M_SHORT[GAP_M_ORD]); d$area <- factor(d$area, areas)
  d$yrf <- factor(yl_(d$year), rev(yl_(sort(unique(d$year)))))
  d$group <- factor(d$group, c("All pupils", "Disadvantaged", "Non-disadvantaged"))
  k <- c("area", "m", "yrf")
  s <- merge(setNames(d[d$group == "Disadvantaged", c(k, "better")], c(k, "x")),
             setNames(d[d$group == "Non-disadvantaged", c(k, "better")], c(k, "xend")), by = k)
  ggplot(d, aes(better, yrf)) + geom_vline(xintercept = 0, colour = GREY, linewidth = 0.45) +
    geom_segment(data = s, aes(x = x, xend = xend, y = yrf, yend = yrf), colour = LIGHT, linewidth = 1.6) +
    geom_point(aes(colour = group), size = 2.4) +
    facet_grid(area ~ m, scales = "free_x", labeller = labeller(area = label_wrap_gen(12))) +
    scale_x_continuous(breaks = scales::breaks_pretty(3)) +
    scale_colour_manual(values = GROUP_COL, name = NULL) + labs(x = "Better than the same group in England (+) or worse (-)", y = NULL) +
    theme_note() + theme(panel.grid.major.y = element_blank(), legend.position = "top", panel.spacing.x = unit(1.1, "lines"))
}
