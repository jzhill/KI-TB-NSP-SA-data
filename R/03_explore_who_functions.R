# Title and Description --------------------------------------------
# 03_explore_who_functions.R
# Purpose: Build and plot functions for the exploratory WHO gallery: candidate
#          figures from the full WHO Global TB database (variables reported by
#          Kiribati that rarely appear in WHO reports), to surface gaps,
#          reporting artefacts and strengths. Candidates, not final SA figures
# Drafted with Claude Code for the Kiribati TB NSP situation analysis
# Last modified: 2026-12-13
#
# Design:
# - Functions only (no file I/O); input is the list from load_who_explore()
# - build_x_*() returns the tidy table behind a figure; plot_x_*() the ggplot
# - Uses theme_sa(), pal_sa and geom_acf_period() from 03_output_functions.R

# Packages --------------------------------------------------------
library(here)
library(tidyverse)
library(scales)
library(patchwork)
library(ggrepel)
library(ggiraph)

# Helpers ------------------------------------------------------------

# Kiribati rows of one WHO table
kir <- function(w, dataset) filter(w[[dataset]], iso3 == "KIR")

# Standard caption naming the WHO round and datasets
caption_who <- function(datasets, extra = NULL) {
  paste0(c(extra, paste0("Source: WHO Global TB database, ", who_report_year, " release (", datasets, ").")),
         collapse = "\n")
}

# Colour for flagged points (artefact or signal to check)
col_flag <- "#D55E00"


# X01 Xpert testing volume and positivity ----------------------------------

build_x_xpert <- function(w) {
  kir(w, "labs") %>%
    select(year, tests = m_wrd_tests_performed, positive = m_wrd_tests_positive) %>%
    filter(!is.na(tests)) %>%
    left_join(kir(w, "notifications") %>%
                transmute(year, pulm_bc = coalesce(new_labconf, pulm_labconf_new) + coalesce(ret_rel_labconf, pulm_labconf_rec, 0),
                          notified = c_newinc),
              by = "year") %>%
    mutate(positivity = positive / tests, tests_per_case = tests / notified,
           flag = year == 2023)
}

plot_x_xpert <- function(d) {
  p1 <- ggplot(d, aes(factor(year), tests, fill = flag)) +
    geom_col_interactive(aes(tooltip = tip(paste0("<b>", year, "</b>"), paste0(comma(tests), " Xpert tests"), paste0(positive, " positive (", percent(positivity, 1), ")"), paste0(number(tests_per_case, 0.1), " tests per notified case")), data_id = year), width = 0.6) +
    geom_text(aes(label = comma(tests)), vjust = -0.4, size = 3) +
    scale_fill_manual(values = c(`FALSE` = pal_sa[["who"]], `TRUE` = col_flag), guide = "none") +
    scale_y_continuous(labels = label_comma(), expand = expansion(mult = c(0, 0.12))) +
    labs(title = "Xpert (WRD) tests performed", x = NULL, y = "Tests") +
    theme_sa(9)
  p2 <- d %>%
    select(year, `Xpert positive` = positive, `Bact-confirmed pulmonary\n(new + relapse)` = pulm_bc, flag) %>%
    pivot_longer(-c(year, flag)) %>%
    ggplot(aes(year, value, colour = name)) +
    geom_line(linewidth = 0.7) + geom_point_interactive(aes(tooltip = tip(paste0("<b>", year, "</b>"), paste0(str_replace_all(name, "\n", " "), ": ", value)), data_id = paste(name, year)), size = 2) +
    scale_colour_manual(values = c(pal_sa[["who"]], pal_sa[["grey"]])) +
    scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.1))) +
    labs(title = "Positives vs confirmed cases", x = NULL, y = "Number") +
    theme_sa(9) + theme(legend.position = "bottom")
  p3 <- ggplot(d, aes(year, positivity)) +
    geom_line(colour = pal_sa[["grey"]], linewidth = 0.7) +
    geom_point_interactive(aes(colour = flag, tooltip = tip(paste0("<b>", year, "</b>"), paste0(percent(positivity, 0.1), " positive"), paste0(positive, " of ", comma(tests), " tests")), data_id = year), size = 2.5) +
    geom_text(aes(label = percent(positivity, 1)), vjust = -1, size = 3) +
    scale_colour_manual(values = c(`FALSE` = pal_sa[["who"]], `TRUE` = col_flag), guide = "none") +
    scale_y_continuous(labels = label_percent(), limits = c(0, 0.75)) +
    labs(title = "Test positivity", x = NULL, y = NULL) +
    theme_sa(9)
  (p1 | p2 | p3) +
    plot_annotation(
      title = "Xpert testing: the 2023 count does not fit the other years",
      subtitle = paste("2023 reports 395 tests (64% positive) against about 1,700-2,200 tests (9-12% positive) in other years,",
                       "\nwhile positives track confirmed cases throughout. Most likely an under-count of tests in 2023, not a testing collapse."),
      caption = caption_who("laboratories, notifications; laboratory data from the WHO TB data download service"),
      theme = theme_sa())
}


# X02 Rifampicin resistance testing coverage -----------------------------------

build_x_rr_testing <- function(w) {
  kir(w, "dr_surveillance") %>%
    transmute(year, rr_tested = r_rlt_dst_new + coalesce(r_rlt_dst_ret, 0),
              pulm_bc = pulm_labconf_new + coalesce(pulm_labconf_ret, pulm_labconf_rec, 0),
              rr_found = rr_dst_new + coalesce(rr_dst_ret, 0)) %>%
    filter(!is.na(rr_tested), year >= 2017) %>%
    mutate(coverage = rr_tested / pulm_bc, flag = coverage < 0.5)
}

plot_x_rr_testing <- function(d) {
  ggplot(d, aes(year, coverage)) +
    annotate("rect", xmin = -Inf, xmax = Inf, ymin = 0.9, ymax = 1.05, fill = "grey92") +
    geom_line(colour = pal_sa[["grey"]], linewidth = 0.7) +
    geom_point_interactive(aes(colour = flag, tooltip = tip(paste0("<b>", year, "</b>"), paste0(rr_tested, " of ", pulm_bc, " tested (", percent(coverage, 1), ")"), paste0(rr_found, " rifampicin resistant")), data_id = year), size = 3) +
    geom_text(aes(label = paste0(rr_tested, "/", pulm_bc)), vjust = -1.1, size = 2.8, colour = "grey25") +
    scale_colour_manual(values = c(`FALSE` = pal_sa[["who"]], `TRUE` = col_flag), guide = "none") +
    scale_x_continuous(breaks = d$year) +
    scale_y_continuous(labels = label_percent(), limits = c(0, 1.15), breaks = seq(0, 1, 0.25)) +
    labs(title = "Rifampicin resistance testing among bacteriologically confirmed pulmonary TB",
         subtitle = paste("Near-complete in 2018-2023, then 2 of 246 in 2024 and 137 of 237 in 2025, although Xpert tests (which give a rifampicin",
                          "\nresult) stayed at about 2,000 in 2024. Probably a gap in the DR surveillance form, as in 2017 (before Xpert was routine)."),
         x = NULL, y = "Tested for rifampicin resistance",
         caption = caption_who("drug resistance surveillance", "Labels: tested / bact-confirmed pulmonary, new and previously treated. Grey band: 90% or more.")) +
    theme_sa()
}


# X03 Household contact cascade -------------------------------------------------

build_x_contacts <- function(w) {
  kir(w, "contact_tpt") %>%
    transmute(year,
              `Contacts identified` = coalesce(newinc_con, rev_newinc_con),
              `Contacts screened` = coalesce(newinc_con_screen, rev_newinc_con_screen),
              `TB found` = coalesce(newinc_con_tb, rev_newinc_con_tb),
              `Started TPT` = newinc_con_prevtx,
              `Completed TPT (cohort)` = newinc_con_prevtx_cmplt,
              source = if_else(is.na(newinc_con) & !is.na(rev_newinc_con), "record review", "routine")) %>%
    filter(year >= 2019) %>%
    pivot_longer(-c(year, source), names_to = "step", values_to = "n") %>%
    mutate(step = fct_inorder(step)) %>%
    group_by(year) %>%
    filter(any(!is.na(n))) %>%
    mutate(pct = n / n[step == "Contacts identified"]) %>%
    ungroup()
}

plot_x_contacts <- function(d) {
  d %>%
    mutate(year_lab = if_else(source == "record review", paste0(year, "*"), as.character(year)),
           flag = step == "Contacts screened" & pct < 0.5) %>%
    ggplot(aes(n, fct_rev(step))) +
    geom_col_interactive(aes(fill = flag, tooltip = tip(paste0("<b>", year_lab, ": ", step, "</b>"), if_else(is.na(n), "not reported", paste0(comma(n), " (", percent(pct, 1), " of contacts identified)")), if_else(source == "record review", "WHO record review value", "")), data_id = paste(year, step)), width = 0.65, na.rm = TRUE) +
    geom_text(aes(x = coalesce(n, 0),
                  label = if_else(is.na(n), "not reported",
                                  if_else(step == "Contacts identified", comma(n), paste0(comma(n), " (", percent(pct, 1), ")")))),
              hjust = -0.08, size = 2.5, colour = "grey25") +
    facet_wrap(~ year_lab, nrow = 2) +
    scale_fill_manual(values = c(`FALSE` = pal_sa[["who"]], `TRUE` = col_flag), guide = "none") +
    scale_x_continuous(labels = label_comma(), expand = expansion(mult = c(0, 0.6))) +
    labs(title = "Household contact cascade: identified, screened, TB found, TPT",
         subtitle = paste("Screening coverage jumps from 1-2% (2019-2021) to 91-100% (2023-2024): the early years look like a definition problem,",
                          "\n2024's 100% looks like 'screened' set equal to 'identified'. Only 16-24 contacts with TB a year; TPT reaches 14-30% of contacts."),
         x = NULL, y = NULL,
         caption = caption_who("contacts and TPT", "* 2022: values from the WHO record review only (not routinely reported). Percentages are of contacts identified.")) +
    theme_sa(9) +
    theme(panel.grid.major.y = element_blank())
}


# X04 How cases were found: screening yield -------------------------------------

build_x_screen_yield <- function(w) {
  kir(w, "contact_tpt") %>%
    select(year, from_screen = newinc_from_screen, from_contacts = newinc_con_tb) %>%
    filter(!is.na(from_screen)) %>%
    left_join(kir(w, "notifications") %>% select(year, notified = c_newinc), by = "year") %>%
    transmute(year, notified,
              `Household contact screening` = from_contacts,
              `Other screening (incl. ACF)` = from_screen - from_contacts,
              `Not from screening` = notified - from_screen) %>%
    pivot_longer(-c(year, notified), names_to = "route", values_to = "n") %>%
    mutate(route = factor(route, c("Not from screening", "Other screening (incl. ACF)", "Household contact screening")),
           pct = n / notified)
}

plot_x_screen_yield <- function(d) {
  ggplot(d, aes(factor(year), n, fill = route)) +
    geom_col_interactive(aes(tooltip = tip(paste0("<b>", year, ": ", route, "</b>"), paste0(n, " cases (", percent(pct, 0.1), " of ", notified, " notified)")), data_id = paste(year, route)), width = 0.55, colour = "white", linewidth = 0.6) +
    geom_text(aes(label = if_else(n >= 60, paste0(comma(n), " (", percent(pct, 1), ")"), "")),
              position = position_stack(vjust = 0.5), size = 3,
              colour = if_else(d$route == "Not from screening", "grey20", "white")) +
    geom_text(data = d %>% filter(route != "Not from screening") %>% group_by(year, notified) %>%
                summarise(label = paste0("Screening: ", sum(n), " (", percent(sum(n) / first(notified), 1), "), of which contacts ",
                                         n[route == "Household contact screening"]), .groups = "drop"),
              aes(x = factor(year), y = notified, label = label), inherit.aes = FALSE,
              hjust = 0, nudge_y = 10, size = 2.8, colour = "grey25") +
    scale_fill_manual(values = c("Not from screening" = "grey85", "Other screening (incl. ACF)" = pal_sa[["who"]],
                                 "Household contact screening" = pal_sa[["st"]])) +
    scale_y_continuous(labels = label_comma(), expand = expansion(mult = c(0, 0.55))) +
    coord_flip() +
    labs(title = "Notified TB found through screening, 2023 and 2024",
         subtitle = paste("WHO data credit screening with 120 cases (21%) in 2023 but only 37 (6%) in 2024, a year of continuous PEARL ACF",
                          "\nand record child notifications. Either the 2024 count misses ACF-detected cases or the definition changed."),
         x = NULL, y = "Notified new and relapse TB",
         caption = caption_who("contacts and TPT; notifications", "Variable first collected for 2023.")) +
    theme_sa() + guides(fill = guide_legend(reverse = TRUE))
}


# X05 TPT: who receives it ----------------------------------------------------

build_x_tpt <- function(w) {
  kir(w, "contact_tpt") %>%
    select(year, `Household contacts (all ages)` = newinc_con_prevtx,
           `Household contacts aged 0-4` = newinc_con04_prevtx,
           `Short rifamycin TPT, all groups` = prevtx_short_rifamycin) %>%
    left_join(kir(w, "budget") %>% select(year, `Budgeted TPT target` = tx_tpt), by = "year") %>%
    filter(year >= 2015) %>%
    pivot_longer(-year, values_to = "n") %>%
    filter(!is.na(n))
}

plot_x_tpt <- function(d) {
  cols <- c("Household contacts (all ages)" = pal_sa[["who"]], "Household contacts aged 0-4" = pal_sa[["st"]],
            "Short rifamycin TPT, all groups" = pal_sa[["gbd"]], "Budgeted TPT target" = "grey50")
  ggplot(d, aes(year, n, colour = name)) +
    geom_line(data = ~ filter(.x, name != "Budgeted TPT target"), linewidth = 0.7) +
    geom_point_interactive(aes(shape = name == "Budgeted TPT target", tooltip = tip(paste0("<b>", year, "</b>"), paste0(name, ": ", comma(n))), data_id = paste(name, year)), size = 2.2) +
    geom_text_repel(data = ~ group_by(.x, name) %>% slice_max(year, n = 1), aes(label = name),
                    hjust = 0, nudge_x = 0.3, direction = "y", size = 2.8, segment.colour = NA, seed = 1) +
    scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 4), guide = "none") +
    scale_colour_manual(values = cols, guide = "none") +
    scale_x_continuous(breaks = 2015:2025, limits = c(2015, 2028.5)) +
    scale_y_continuous(labels = label_comma(), limits = c(0, NA)) +
    labs(title = "TPT: household contacts versus all people started on TPT",
         subtitle = paste("In 2024, 1,337 people started short rifamycin TPT but only 338 were household contacts: most TPT now goes",
                          "\nto other groups (PEARL screening). Under-5 contact TPT is flat at about 60-150 a year. TPT completion is reported for contacts only."),
         x = NULL, y = "People started on TPT",
         caption = caption_who("contacts and TPT; budget", "x: target in the national TB budget (people to be treated).")) +
    theme_sa()
}


# X06 Child TB notifications by age band ------------------------------------

build_x_child <- function(w) {
  est_share <- kir(w, "estimates_age") %>%
    filter(risk_factor == "all", sex == "a", measure == "inc", unit == "num", age_group %in% c("0-14", "all")) %>%
    select(age_group, best) %>% deframe()
  kir(w, "notifications") %>%
    filter(year >= 2013) %>%
    transmute(year, notified = c_newinc,
              `0-4` = newrel_m04 + newrel_f04, `5-14` = newrel_m514 + newrel_f514,
              `0-14` = coalesce(newrel_m014 + newrel_f014, `0-4` + `5-14`)) %>%
    mutate(share = `0-14` / notified, est_share = est_share[["0-14"]] / est_share[["all"]])
}

plot_x_child <- function(d) {
  x_max <- max(d$year)
  bars <- d %>% select(year, `0-4`, `5-14`, `0-14`) %>%
    mutate(`0-14 (no split)` = if_else(is.na(`0-4`), `0-14`, NA_real_)) %>%
    select(-`0-14`) %>%
    pivot_longer(-year, names_to = "age", values_to = "n") %>%
    mutate(age = factor(age, c("0-14 (no split)", "5-14", "0-4")))
  p1 <- ggplot(bars, aes(year, n, fill = age)) +
    geom_acf_period(x_max, max(d$`0-14`) * 1.3) +
    geom_col_interactive(aes(tooltip = tip(paste0("<b>", year, "</b>"), paste0("Aged ", age, ": ", n)), data_id = paste(age, year)), width = 0.7, colour = "white", linewidth = 0.4, na.rm = TRUE) +
    scale_fill_manual(values = c("0-4" = pal_sa[["st"]], "5-14" = pal_sa[["who"]], "0-14 (no split)" = "grey60")) +
    scale_x_continuous(breaks = seq(2013, x_max, 2)) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.05))) +
    labs(title = "Children notified, by age band", x = NULL, y = "New and relapse TB") +
    theme_sa(9) + guides(fill = guide_legend(reverse = TRUE))
  p2 <- ggplot(d, aes(year, share)) +
    geom_acf_period(x_max, 0.4) +
    geom_hline(aes(yintercept = est_share), linetype = "22", colour = pal_sa[["who"]]) +
    annotate("text", x = 2016.5, y = d$est_share[1], vjust = 1.6, hjust = 0, size = 2.6, colour = pal_sa[["who"]],
             label = paste0("WHO estimated child share, ", who_report_year - 1, ": ", percent(d$est_share[1], 1), "\n(mirrors notifications)")) +
    geom_line(linewidth = 0.7) + geom_point_interactive(aes(tooltip = tip(paste0("<b>", year, "</b>"), paste0("Children 0-14: ", `0-14`, " of ", notified, " (", percent(share, 0.1), ")")), data_id = year), size = 1.8) +
    scale_x_continuous(breaks = seq(2013, x_max, 2)) +
    scale_y_continuous(labels = label_percent(), limits = c(0, 0.4)) +
    labs(title = "Children (0-14) as share of notifications", x = NULL, y = NULL) +
    theme_sa(9)
  (p1 | p2) + plot_annotation(
    title = "Child TB: a step up with ACF, and the 0-4 / 5-14 split lost for 2024",
    subtitle = paste("Children were 23-34% of notifications in 2013-2016, then 14-19% in 2017-2022, and 30-32% in 2023-2024 with ACF (25% in 2025). The 2017 drop",
                     "\nis unexplained (diagnostic practice? Xpert roll-out?). 2024 was reported only as 0-14, so the under-5 group cannot be tracked that year."),
    caption = caption_who("notifications; age-sex estimates"), theme = theme_sa())
}


# X07 Notified vs estimated by age and sex -----------------------------------------

build_x_age_gap <- function(w) {
  yr <- max(kir(w, "estimates_age")$year)
  bands <- c("0-4", "5-14", "15-24", "25-34", "35-44", "45-54", "55-64", "65plus")
  est <- kir(w, "estimates_age") %>%
    filter(risk_factor == "all", measure == "inc", unit == "num", sex %in% c("m", "f"), age_group %in% bands) %>%
    select(sex, age_group, est = best, lo, hi)
  notif <- kir(w, "notifications") %>%
    filter(year == yr) %>%
    select(matches("^newrel_[mf](04|514|1524|2534|3544|4554|5564|65)$")) %>%
    pivot_longer(everything(), values_to = "notified") %>%
    mutate(sex = str_sub(name, 8, 8), code = str_sub(name, 9),
           age_group = recode(code, `04` = "0-4", `514` = "5-14", `1524` = "15-24", `2534` = "25-34",
                              `3544` = "35-44", `4554` = "45-54", `5564` = "55-64", `65` = "65plus"))
  est %>% left_join(select(notif, sex, age_group, notified), by = c("sex", "age_group")) %>%
    mutate(year = yr, age_group = factor(age_group, bands), ratio = notified / est,
           sex = recode(sex, m = "Male", f = "Female"))
}

plot_x_age_gap <- function(d) {
  d2 <- d %>% mutate(sgn = if_else(sex == "Male", -1, 1))
  ggplot(d2, aes(y = age_group)) +
    geom_col(aes(x = sgn * est), fill = NA, colour = "grey40", width = 0.75, linewidth = 0.4) +
    geom_col_interactive(aes(x = sgn * notified, fill = sex, tooltip = tip(paste0("<b>", sex, " ", age_group, "</b>"), paste0("Notified: ", notified), paste0("WHO estimate: ", est, " (", lo, "-", hi, ")")), data_id = paste(sex, age_group)), width = 0.5) +
    geom_text(aes(x = sgn * pmax(est, notified) + sgn * 12, label = percent(ratio, 1),
                  colour = ratio > 1), size = 2.7, hjust = if_else(d2$sgn < 0, 1, 0)) +
    geom_vline(xintercept = 0, colour = "grey40") +
    scale_fill_manual(values = c(Male = pal_sa[["who"]], Female = pal_sa[["oi"]])) +
    scale_colour_manual(values = c(`TRUE` = col_flag, `FALSE` = "grey25"), guide = "none") +
    scale_x_continuous(labels = ~ comma(abs(.x)), expand = expansion(mult = 0.15)) +
    annotate("text", x = -Inf, y = Inf, label = "Male", hjust = -0.2, vjust = 1.2, size = 3.2, fontface = "bold") +
    annotate("text", x = Inf, y = Inf, label = "Female", hjust = 1.2, vjust = 1.2, size = 3.2, fontface = "bold") +
    labs(title = paste0("Notified (bars) versus WHO-estimated incidence (outline) by age and sex, ", d$year[1]),
         subtitle = paste("Labels: notified as % of estimated. Every age-sex band is 50%: WHO splits the Kiribati incidence estimate in proportion to",
                          "\nnotifications, so the age-sex estimates cannot show where cases are missed (children, older men). Local data are needed for that."),
         x = "New and relapse TB", y = NULL,
         caption = caption_who("notifications; age-sex estimates", "Read with X11: national incidence is itself about twice notifications.")) +
    theme_sa() + theme(legend.position = "none", panel.grid.major.x = element_line(colour = "grey92"))
}


# X08 Diagnostic basis of new cases, long run -------------------------------------

build_x_dx_basis <- function(w) {
  kir(w, "notifications") %>%
    filter(year >= 2000) %>%
    transmute(year,
              `Pulmonary, bact-confirmed` = coalesce(new_labconf, pulm_labconf_new, new_sp),
              `Pulmonary, clinically diagnosed` = coalesce(new_clindx, pulm_clindx_new, new_sn + coalesce(new_su, 0)),
              `Extrapulmonary` = coalesce(new_ep, ep_newinc)) %>%
    pivot_longer(-year, names_to = "basis", values_to = "n") %>%
    filter(!is.na(n)) %>%
    group_by(year) %>% filter(n() == 3) %>% mutate(pct = n / sum(n)) %>% ungroup() %>%
    mutate(basis = factor(basis, c("Extrapulmonary", "Pulmonary, clinically diagnosed", "Pulmonary, bact-confirmed")))
}

plot_x_dx_basis <- function(d) {
  x_max <- max(d$year)
  ends <- d %>% filter(year == x_max) %>% arrange(basis) %>%
    mutate(y = 1 - (cumsum(pct) - pct / 2))
  ggplot(d, aes(year, pct, fill = basis)) +
    geom_area(colour = "white", linewidth = 0.4) +
    geom_point_interactive(aes(y = 1 - (cum - pct / 2), tooltip = tip(paste0("<b>", year, "</b>"), paste0(basis, ": ", n, " (", percent(pct, 1), ")")), data_id = paste(basis, year)), data = ~ arrange(.x, year, basis) %>% group_by(year) %>% mutate(cum = cumsum(pct)) %>% ungroup(), size = 3, alpha = 0.01, show.legend = FALSE) +
    geom_vline(xintercept = 2012.5, colour = "grey30", linetype = "22") +
    annotate("text", x = 2012.3, y = 0.98, hjust = 1, vjust = 1, size = 2.6, label = "Smear-based\ndefinitions") +
    annotate("text", x = 2012.7, y = 0.98, hjust = 0, vjust = 1, size = 2.6, label = "2013 definitions\n(lab-confirmed)") +
    geom_text(data = ends, aes(x = x_max + 0.4, y = y, label = paste0(basis, " ", percent(pct, 1))),
              hjust = 0, size = 2.7, colour = "grey20") +
    scale_fill_manual(values = c("Pulmonary, bact-confirmed" = pal_sa[["who"]],
                                 "Pulmonary, clinically diagnosed" = pal_sa[["who_prev"]],
                                 "Extrapulmonary" = pal_sa[["oi"]]), guide = "none") +
    scale_x_continuous(breaks = seq(2000, x_max, 5), limits = c(2000, x_max + 7.5)) +
    scale_y_continuous(labels = label_percent(), expand = expansion(0)) +
    labs(title = "New TB cases by diagnostic basis, 2000 onwards",
         subtitle = paste("Extrapulmonary TB has been a large share for 25 years (about 15-50%, high for a low-HIV setting). Bacteriological",
                          "\nconfirmation of pulmonary TB fell from about 80% (2020-2021) to 58% (2024) and 55% (2025) as ACF and child cases grew."),
         x = NULL, y = "Share of new cases",
         caption = caption_who("notifications", "New cases only (relapses excluded) for comparability across definitions.")) +
    theme_sa()
}


# X09 Relapses by diagnostic basis -------------------------------------------

build_x_relapse <- function(w) {
  kir(w, "notifications") %>%
    filter(year >= 2013) %>%
    transmute(year, notified = c_newinc,
              `Bact-confirmed` = coalesce(ret_rel_labconf, pulm_labconf_rec),
              `Clinically diagnosed` = coalesce(ret_rel_clindx, pulm_clindx_rec),
              `Extrapulmonary` = ret_rel_ep) %>%
    pivot_longer(-c(year, notified), names_to = "basis", values_to = "n") %>%
    filter(!is.na(n))
}

plot_x_relapse <- function(d) {
  x_max <- max(d$year)
  ggplot(d, aes(year, n, colour = basis)) +
    geom_acf_period(x_max, max(d$n) * 1.1) +
    geom_line(linewidth = 0.7) + geom_point_interactive(aes(tooltip = tip(paste0("<b>", year, "</b>"), paste0(basis, " relapses: ", n), paste0("of ", notified, " notified")), data_id = paste(basis, year)), size = 1.8) +
    geom_text(data = ~ group_by(.x, basis) %>% slice_max(year, n = 1), aes(label = basis), hjust = 0, nudge_x = 0.3, size = 2.8) +
    scale_colour_manual(values = c("Bact-confirmed" = pal_sa[["who"]], "Clinically diagnosed" = col_flag,
                                   "Extrapulmonary" = pal_sa[["oi"]]), guide = "none") +
    scale_x_continuous(breaks = seq(2013, x_max, 2), limits = c(2013, x_max + 3)) +
    scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.1))) +
    labs(title = "Relapse notifications by diagnostic basis",
         subtitle = paste("Bact-confirmed relapses: about 4-14 a year since 2014. Clinically diagnosed relapses: 0-3 a year (2014-2022), then 12 (2023)",
                          "\nand 20 (2024). With CXR-led screening, post-TB lung changes may be recorded as relapse.",
                          "\n2025 (new variables) is back to 3: worth a register check."),
         x = NULL, y = "Relapse cases",
         caption = caption_who("notifications", "2025 values from the new registration-group variables.")) +
    theme_sa()
}


# X10 Treatment outcomes and deaths --------------------------------------------

build_x_outcomes <- function(w) {
  o <- kir(w, "outcomes") %>%
    filter(year >= 2012) %>%
    transmute(year, coh = coalesce(newrel_coh, nrr_tx_coh), succ = coalesce(newrel_succ, nrr_tx_succ),
              fail = coalesce(newrel_fail, nrr_tx_fail), died = coalesce(newrel_died, nrr_tx_died_after_tx),
              lost = coalesce(newrel_lost, nrr_tx_lost_after_tx), neval = coalesce(newrel_neval, nrr_tx_neval)) %>%
    filter(!is.na(coh))
  o %>% left_join(kir(w, "estimates") %>% select(year, e_mort_num, e_mort_num_lo, e_mort_num_hi), by = "year")
}

plot_x_outcomes <- function(d) {
  long <- d %>% select(year, coh, Success = succ, Died = died, `Lost to follow-up` = lost,
                       `Not evaluated` = neval, Failed = fail) %>%
    pivot_longer(-c(year, coh), names_to = "outcome", values_to = "n") %>%
    mutate(pct = n / coh, outcome = factor(outcome, c("Success", "Failed", "Not evaluated", "Lost to follow-up", "Died")))
  p1 <- long %>% filter(outcome != "Success") %>%
    ggplot(aes(factor(year), pct, fill = outcome)) +
    geom_col_interactive(aes(tooltip = tip(paste0("<b>", year, " cohort: ", outcome, "</b>"), paste0(n, " of ", coh, " (", percent(pct, 0.1), ")")), data_id = paste(outcome, year)), width = 0.7, colour = "white", linewidth = 0.3) +
    scale_fill_manual(values = c(Died = "grey20", `Lost to follow-up` = col_flag, `Not evaluated` = pal_sa[["oi"]],
                                 Failed = pal_sa[["who_prev"]])) +
    scale_y_continuous(labels = label_percent(), expand = expansion(mult = c(0, 0.05))) +
    labs(title = "Unsuccessful outcomes, % of cohort", x = "Cohort year", y = NULL) +
    theme_sa(9) + guides(fill = guide_legend(nrow = 2, reverse = TRUE))
  p2 <- ggplot(d, aes(year)) +
    geom_ribbon(aes(ymin = e_mort_num_lo, ymax = e_mort_num_hi), fill = pal_sa[["who"]], alpha = 0.15) +
    geom_line(aes(y = e_mort_num, colour = "WHO estimated TB deaths"), linewidth = 0.7) +
    geom_line(aes(y = died, colour = "Deaths during treatment (cohort)"), linewidth = 0.7) +
    geom_point_interactive(aes(y = died, colour = "Deaths during treatment (cohort)", tooltip = tip(paste0("<b>", year, "</b>"), paste0("Died on treatment: ", died, " of ", coh), paste0("WHO estimated TB deaths: ", e_mort_num, " (", e_mort_num_lo, "-", e_mort_num_hi, ")")), data_id = year), size = 1.8) +
    scale_colour_manual(values = c("WHO estimated TB deaths" = pal_sa[["who"]], "Deaths during treatment (cohort)" = "grey20")) +
    scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.1))) +
    scale_x_continuous(breaks = seq(2012, max(d$year), 2)) +
    labs(title = "Deaths on treatment vs WHO estimated deaths", x = NULL, y = "Deaths") +
    theme_sa(9) + guides(colour = guide_legend(nrow = 2))
  (p1 | p2) + plot_annotation(
    title = "Treatment outcomes: deaths on treatment swing between about 4% and 9% of the cohort",
    subtitle = paste("Deaths were 7-8% in 2012-2014, 3-5% in 2015-2019, 7-9% in 2020-2023 and 4% in 2024 (new variable). In 2020-2023, 28-40 deaths on",
                     "\ntreatment sat close to WHO's estimate of all TB deaths (46-51), leaving few for undiagnosed TB. Deaths may include non-TB causes."),
    caption = caption_who("outcomes; estimates", "New and relapse cohorts; 2024 from the new 'treated' cohort variables. Deaths on treatment include deaths from any cause."),
    theme = theme_sa())
}


# X11 How WHO estimates incidence for Kiribati ---------------------------------

build_x_cdr <- function(w) {
  kir(w, "estimates") %>%
    filter(year >= 2010) %>%
    select(year, c_cdr, c_cdr_lo, c_cdr_hi, e_inc_num) %>%
    left_join(kir(w, "notifications") %>% select(year, c_newinc), by = "year") %>%
    mutate(notified_x2 = 2 * c_newinc)
}

plot_x_cdr <- function(d) {
  p1 <- ggplot(d, aes(year)) +
    geom_ribbon(aes(ymin = c_cdr_lo / 100, ymax = c_cdr_hi / 100), fill = pal_sa[["who"]], alpha = 0.15) +
    geom_line(aes(y = c_cdr / 100), colour = pal_sa[["who"]], linewidth = 0.8) +
    geom_point_interactive(aes(y = c_cdr / 100, tooltip = tip(paste0("<b>", year, "</b>"), paste0("CDR ", c_cdr, "% (", c_cdr_lo, "-", c_cdr_hi, ")"), paste0("Notified ", c_newinc, ", estimated ", comma(e_inc_num))), data_id = year), colour = pal_sa[["who"]], size = 1.8) +
    scale_y_continuous(labels = label_percent(), limits = c(0, 1)) +
    labs(title = "WHO treatment coverage (CDR) estimate", x = NULL, y = NULL) +
    theme_sa(9)
  p2 <- d %>% select(year, `WHO estimated incidence` = e_inc_num, `Notified x 2` = notified_x2) %>%
    pivot_longer(-year) %>%
    ggplot(aes(year, value, colour = name, linetype = name)) +
    geom_line(linewidth = 0.8) +
    scale_colour_manual(values = c("WHO estimated incidence" = pal_sa[["who"]], "Notified x 2" = "grey20")) +
    scale_linetype_manual(values = c("WHO estimated incidence" = "solid", "Notified x 2" = "22")) +
    scale_y_continuous(labels = label_comma(), limits = c(0, NA)) +
    labs(title = "Estimated incidence vs twice the notifications", x = NULL, y = "Cases") +
    theme_sa(9)
  (p1 | p2) + plot_annotation(
    title = "WHO's Kiribati incidence estimate is anchored to notifications",
    subtitle = paste("Treatment coverage is held at about 50% in almost every year (lower only for the COVID-19 years), so estimated incidence moves",
                     "\nwith notifications: the ACF-driven rise in notifications reappears as a rise in 'incidence'. Estimates cannot show whether ACF closed the gap."),
    caption = caption_who("estimates; notifications"), theme = theme_sa())
}


# X12 HIV testing coverage --------------------------------------------------

build_x_hiv <- function(w) {
  kir(w, "notifications") %>%
    filter(year >= 2005) %>%
    transmute(year, tested = coalesce(newrel_hivtest, hivtest), positive = coalesce(newrel_hivpos, hivtest_pos),
              notified = c_newinc, coverage = tested / notified) %>%
    filter(!is.na(tested))
}

plot_x_hiv <- function(d) {
  ggplot(d, aes(year, coverage)) +
    annotate("rect", xmin = -Inf, xmax = Inf, ymin = 0.9, ymax = 1, fill = "grey92") +
    geom_col_interactive(aes(tooltip = tip(paste0("<b>", year, "</b>"), paste0(tested, " of ", notified, " with HIV result (", percent(coverage, 1), ")"), paste0(positive, " HIV positive")), data_id = year), fill = pal_sa[["who"]], width = 0.6) +
    geom_text(aes(label = percent(coverage, 1)), vjust = -0.4, size = 2.7) +
    scale_x_continuous(breaks = d$year) +
    scale_y_continuous(labels = label_percent(), limits = c(0, 1.05), expand = expansion(0)) +
    labs(title = "Notified TB patients with a known HIV test result",
         subtitle = paste("Coverage has stayed between about 35% and 80% since 2009, with no gain from ACF. HIV positivity is near zero",
                          "\n(0-1 a year), so this is mainly a gap in a routine standard and in the data behind it, not an epidemic signal."),
         x = NULL, y = NULL,
         caption = caption_who("notifications", "Grey band: 90% or more. 2015 onwards new and relapse; earlier years all notified.")) +
    theme_sa() + theme(axis.text.x = element_text(angle = 90, vjust = 0.5))
}


# X13 Reporting quality grid ------------------------------------------------

build_x_reporting <- function(w) {
  vars <- read_csv(here("data-raw", "lookup", "who_explore_reporting_vars.csv"), show_col_types = FALSE)
  map_dfr(unique(vars$dataset), function(ds) {
    kir(w, ds) %>%
      select(year, any_of(vars$variable[vars$dataset == ds])) %>%
      mutate(across(-year, as.numeric)) %>%
      pivot_longer(-year, names_to = "variable")
  }) %>%
    filter(year >= 2015, year <= who_report_year - 1) %>%
    complete(variable, year = 2015:(who_report_year - 1)) %>%
    left_join(vars, by = "variable") %>%
    arrange(variable, year) %>%
    group_by(variable) %>%
    mutate(status = case_when(is.na(value) ~ "Not reported",
                              value == 0 ~ "Zero",
                              value == lag(value) ~ "Same as previous year",
                              TRUE ~ "Reported")) %>%
    ungroup()
}

plot_x_reporting <- function(d) {
  ggplot(d, aes(year, fct_rev(fct_inorder(label)), fill = status)) +
    geom_tile_interactive(aes(tooltip = tip(paste0("<b>", label, ", ", year, "</b>"), status, if_else(is.na(value), "", paste0("Value: ", comma(value)))), data_id = paste(variable, year)), colour = "white", linewidth = 0.8) +
    facet_grid(area ~ ., scales = "free_y", space = "free_y", switch = "y") +
    scale_fill_manual(values = c(Reported = pal_sa[["who_prev"]], `Same as previous year` = col_flag,
                                 Zero = "grey70", `Not reported` = "grey94")) +
    scale_x_continuous(breaks = 2015:(who_report_year - 1), expand = expansion(0)) +
    labs(title = "What Kiribati reports to WHO each year, and how",
         subtitle = paste("Orange cells repeat the previous year's value exactly: drug costs per patient, hospital stay and many budget lines",
                          "\nare carried forward unchanged, so they say little about actual practice. Budget and expenditure have gap years."),
         x = NULL, y = NULL, caption = caption_who("budget, expenditure and utilisation, laboratories, contacts and TPT")) +
    theme_sa(8) +
    theme(strip.placement = "outside", strip.text.y.left = element_text(angle = 0, face = "bold", hjust = 1),
          panel.grid = element_blank(), axis.line = element_blank(), axis.ticks = element_blank(),
          axis.text.x = element_text(angle = 90, vjust = 0.5))
}


# X14 Funding: budget, received, spent ----------------------------------------

build_x_funding <- function(w) {
  b <- kir(w, "budget") %>% select(year, budget = budget_tot, cf_domestic = cf_tot_domestic, cf_gf = cf_tot_gf, cf_grnt = cf_tot_grnt)
  e <- kir(w, "expenditure") %>% select(year, spent = exp_tot, rcvd_domestic = rcvd_tot_domestic, rcvd_gf = rcvd_tot_gf, rcvd_grnt = rcvd_tot_grnt)
  full_join(b, e, by = "year") %>%
    filter(year >= 2017) %>%
    complete(year = 2017:(who_report_year)) %>%
    arrange(year)
}

plot_x_funding <- function(d) {
  long <- d %>%
    transmute(year,
              Domestic = rcvd_domestic, `Global Fund` = rcvd_gf,
              `Other grants` = rcvd_grnt) %>%
    pivot_longer(-year, names_to = "source", values_to = "usd") %>%
    mutate(source = factor(source, c("Other grants", "Global Fund", "Domestic")))
  ggplot(long, aes(year, usd / 1000)) +
    geom_col_interactive(aes(fill = source, tooltip = tip(paste0("<b>", year, ": ", source, "</b>"), paste0("US$", comma(usd))), data_id = paste(source, year)), width = 0.6, colour = "white", linewidth = 0.3, na.rm = TRUE) +
    geom_point_interactive(data = d, aes(y = budget / 1000, shape = "Budget (planned)", tooltip = tip(paste0("<b>", year, "</b>"), paste0("Budget US$", comma(budget)), paste0("Spent US$", comma(spent))), data_id = paste("budget", year)), size = 3, colour = "grey20", na.rm = TRUE) +
    geom_text(data = filter(d, coalesce(budget, 0) == 0 | (is.na(spent) & year < who_report_year)), aes(y = 30, label = "gap"),
              size = 2.6, colour = col_flag) +
    scale_fill_manual(values = c(Domestic = pal_sa[["st"]], `Global Fund` = pal_sa[["who"]], `Other grants` = pal_sa[["oi"]])) +
    scale_shape_manual(values = c("Budget (planned)" = 18)) +
    scale_x_continuous(breaks = 2017:who_report_year) +
    scale_y_continuous(labels = label_dollar(suffix = "k"), expand = expansion(mult = c(0, 0.05))) +
    labs(title = "TB funding received, by source, and budget (US$ thousands)",
         subtitle = paste("Domestic funding appears only from 2021 (US$108-129k, 17-28% of funds received), while other external sources rose to US$437k",
                          "\nin 2024. Budget is missing or zero for 2017, 2023 and 2026; expenditure is missing for 2019, 2022 and 2025."),
         x = NULL, y = NULL, caption = caption_who("budget; expenditure and utilisation", "Bars: funds received; 'gap' marks a year with zero or missing budget or expenditure.")) +
    theme_sa()
}


# X15 Pacific peers -----------------------------------------------------------

build_x_peers <- function(w, years = 2022:2024) {
  n <- w$notifications %>% filter(year %in% years) %>%
    group_by(iso3) %>%
    summarise(
      notified = sum(c_newinc, na.rm = TRUE),
      child = sum(coalesce(newrel_m014, newrel_m04 + newrel_m514) + coalesce(newrel_f014, newrel_f04 + newrel_f514), na.rm = TRUE),
      child_n = sum(!is.na(coalesce(newrel_m014, newrel_m04 + newrel_m514))),
      pulm_bc = sum(new_labconf, na.rm = TRUE), pulm_cd = sum(new_clindx, na.rm = TRUE), ep = sum(new_ep, na.rm = TRUE),
      hivtest = sum(newrel_hivtest, na.rm = TRUE), hiv_n = sum(!is.na(newrel_hivtest)),
      .groups = "drop")
  o <- w$outcomes %>% filter(year %in% (years - 1)) %>% group_by(iso3) %>%
    summarise(coh = sum(newrel_coh, na.rm = TRUE), succ = sum(newrel_succ, na.rm = TRUE), died = sum(newrel_died, na.rm = TRUE), .groups = "drop")
  ct <- w$contact_tpt %>% filter(year %in% years) %>% group_by(iso3) %>%
    summarise(con04_tpt = sum(newinc_con04_prevtx, na.rm = TRUE), con04_n = sum(!is.na(newinc_con04_prevtx)), .groups = "drop")
  l <- w$labs %>% filter(year %in% years) %>% group_by(iso3) %>%
    summarise(wrd_tests = sum(m_wrd_tests_performed, na.rm = TRUE), wrd_n = sum(!is.na(m_wrd_tests_performed)), .groups = "drop")
  n %>% left_join(o, by = "iso3") %>% left_join(ct, by = "iso3") %>% left_join(l, by = "iso3") %>%
    transmute(iso3, country = pacific_peers[iso3],
              `Children (0-14), % of notified` = if_else(child_n > 0, child / notified, NA_real_),
              `Pulmonary bact-confirmed, %` = pulm_bc / (pulm_bc + pulm_cd),
              `Extrapulmonary, % of new` = ep / (pulm_bc + pulm_cd + ep),
              `Known HIV status, %` = if_else(hiv_n > 0, hivtest / notified, NA_real_),
              `Treatment success, %` = succ / coh,
              `Died on treatment, %` = died / coh,
              `Xpert tests per notified case` = if_else(wrd_n > 0, wrd_tests / notified, NA_real_),
              `Under-5 contacts on TPT per bact-conf. pulmonary case` = if_else(con04_n > 0, con04_tpt / pulm_bc, NA_real_)) %>%
    pivot_longer(-c(iso3, country), names_to = "indicator") %>%
    filter(!is.na(value)) %>%
    mutate(is_pct = str_detect(indicator, "%"), value = if_else(is_pct, value * 100, value),
           label = if_else(is_pct, paste0(round(value), "%"), number(value, 0.1)),
           indicator = fct_inorder(indicator), kir = iso3 == "KIR")
}

plot_x_peers <- function(d, years = 2022:2024) {
  ggplot(d, aes(value, 0)) +
    geom_hline(yintercept = 0, colour = "grey85") +
    geom_point_interactive(data = ~ filter(.x, !kir), aes(tooltip = paste0("<b>", country, "</b><br>", label), data_id = paste(iso3, indicator)), colour = "grey55", size = 2.6) +
    geom_text_repel(data = ~ filter(.x, !kir), aes(label = iso3), size = 2.3, colour = "grey45",
                    direction = "x", nudge_y = -0.5, segment.colour = NA, seed = 1) +
    geom_point_interactive(data = ~ filter(.x, kir), aes(tooltip = paste0("<b>", country, "</b><br>", label), data_id = paste(iso3, indicator)), colour = col_flag, size = 4) +
    geom_text(data = ~ filter(.x, kir), aes(label = label),
              nudge_y = 0.6, size = 2.8, colour = col_flag, fontface = "bold") +
    facet_wrap(~ indicator, ncol = 2, scales = "free_x") +
    scale_y_continuous(limits = c(-1, 1)) +
    labs(title = paste0("Kiribati (orange) among Pacific programmes, pooled ", min(years), "-", max(years)),
         subtitle = paste("Child share second only to Marshall Islands; Xpert use and under-5 contact TPT high, second to Vanuatu. HIV status known for about",
                          "\nhalf of patients against 90-100% in Fiji, FSM and Marshall Islands. Deaths on treatment (8%) are among the highest."),
         x = NULL, y = NULL,
         caption = caption_who("notifications, outcomes, contacts and TPT, laboratories",
                               paste0("Outcomes: cohorts ", min(years) - 1, "-", max(years) - 1, ". Countries shown only where they report the variable.\n",
                                      "FJI Fiji, FSM Micronesia, MHL Marshall Islands, PNG Papua New Guinea, SLB Solomon Islands, VUT Vanuatu."))) +
    theme_sa(9) +
    theme(axis.text.y = element_blank(), axis.line.y = element_blank(), axis.ticks.y = element_blank(),
          panel.grid.major.y = element_blank(), panel.grid.major.x = element_line(colour = "grey94"),
          strip.text = element_text(face = "bold", hjust = 0))
}


# X16 Laboratory capacity reported to WHO -------------------------------------

build_x_lab_capacity <- function(w) {
  kir_lab <- kir(w, "labs") %>%
    filter(year >= 2015) %>%
    transmute(year,
              `Smear microscopy sites` = smear,
              `Xpert (WRD) sites` = coalesce(m_wrd, xpert),
              `Culture sites` = culture,
              `Phenotypic DST in country` = dst,
              `Xpert sites passing EQA` = coalesce(xpert_eqa, m_wrd_eqa_pass),
              `Xpert results sent electronically` = coalesce(xpert_etrans, m_wrd_etrans),
              `Lab information system (LMIS)` = lmis,
              `Tests for isoniazid / FQ resistance` = m_inh)
  kir_lab %>%
    pivot_longer(-year, names_to = "indicator") %>%
    mutate(indicator = factor(indicator, setdiff(names(kir_lab), "year")))
}

plot_x_lab_capacity <- function(d) {
  ggplot(d, aes(year, fct_rev(indicator))) +
    geom_point_interactive(data = ~ filter(.x, value > 0), aes(size = value, tooltip = paste0("<b>", indicator, ", ", year, "</b><br>", value), data_id = paste(indicator, year)), colour = pal_sa[["who"]]) +
    geom_point(data = ~ filter(.x, value == 0), colour = "grey75", size = 2) +
    geom_text(aes(label = value), size = 2.5, colour = "white", data = ~ filter(.x, value > 0)) +
    geom_point(data = ~ filter(.x, is.na(value)), shape = 4, colour = "grey75", size = 1.5) +
    scale_size_area(max_size = 7, guide = "none") +
    scale_y_discrete(limits = rev(levels(d$indicator))) +
    scale_x_continuous(breaks = 2015:max(d$year)) +
    labs(title = "Laboratory capacity as reported to WHO",
         subtitle = paste("Three Xpert sites since 2021 and smear microscopy reduced to one site in 2023-2024. No culture; phenotypic DST reported only for 2019; no Xpert",
                          "\nsite passing EQA since 2019, no electronic result transmission since 2017, no LMIS. Isoniazid / fluoroquinolone testing first reported in 2024."),
         x = NULL, y = NULL,
         caption = caption_who("laboratories, from the WHO TB data download service", "Number = sites, or 1 = yes; grey dot = 0 / no; x = not reported (question not asked that year).")) +
    theme_sa() + theme(panel.grid.major.y = element_line(colour = "grey94"))
}
