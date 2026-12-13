# Title and Description --------------------------------------------
# 03_output_functions.R
# Purpose: Plot and table functions for the SA integrated figures (F-a to F-d)
#          and Annex C. Each takes tidy tables from 02_tidy_data.R
# Drafted with Claude Code for the Kiribati TB NSP situation analysis
# Last modified: 2026-12-12
#
# Design:
# - Functions only (no file I/O)
# - Safe to source from Quarto or scripts
# - Tidyverse-first

# Packages --------------------------------------------------------
library(here)
library(tidyverse)
library(scales)
library(patchwork)
library(ggrepel)
library(ggiraph)
library(knitr)

# Themes and Styling ---------------------------------------------------

# Okabe-Ito based palette: colour-blind safe, prints in greyscale
pal_sa <- c(
  notified = "#000000",
  who      = "#0072B2",
  who_prev = "#56B4E9",
  gbd      = "#D55E00",
  st       = "#009E73",
  oi       = "#E69F00",
  grey     = "#999999"
)

# Standard ggplot theme for SA figures
theme_sa <- function(base_size = 10) {
  theme_minimal(base_size = base_size) %+replace%
    theme(
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_blank(),
      axis.line = element_line(colour = "grey40", linewidth = 0.3),
      axis.ticks = element_line(colour = "grey40", linewidth = 0.3),
      legend.position = "bottom",
      legend.title = element_blank(),
      plot.title = element_text(face = "bold", hjust = 0),
      plot.subtitle = element_text(size = rel(0.9), colour = "grey30", hjust = 0),
      plot.title.position = "plot",
      plot.caption.position = "plot",
      plot.caption = element_text(hjust = 0, colour = "grey30", size = rel(0.8))
    )
}

# Interactive tooltips: the *_interactive geoms (ggiraph) draw exactly like the
# plain ggplot geoms in PNG/PDF, and add hover tooltips in the HTML package.
# tip() joins tooltip lines
tip <- function(...) paste(..., sep = "<br>")

# PEARL ACF marking for annual time series: pilot year line, then shading
# from the first full ACF year to the end of the axis
geom_acf_period <- function(x_max, label_y) {
  list(
    annotate("rect", xmin = acf_start_year - 0.5, xmax = x_max + 0.5,
             ymin = -Inf, ymax = Inf, fill = "grey88", alpha = 0.7),
    annotate("segment", x = acf_pilot_year, xend = acf_pilot_year, y = -Inf, yend = Inf,
             linetype = "dotted", colour = "grey40", linewidth = 0.4),
    annotate("text", x = acf_start_year - 0.4, y = label_y, hjust = 0, vjust = 1, size = 2.5,
             colour = "grey25", label = "PEARL ACF\nfrom Apr 2023"),
    annotate("text", x = acf_pilot_year - 0.15, y = label_y, hjust = 1, vjust = 1, size = 2.5,
             colour = "grey25", label = "Nanikai\npilot Q4 2022")
  )
}


# F-a Notified vs estimated incidence ------------------------------------

plot_incidence_compare <- function(incidence_compare) {
  cols <- set_names(c(pal_sa[["notified"]], pal_sa[["who"]], pal_sa[["who_prev"]], pal_sa[["gbd"]]),
                    levels(incidence_compare$source))
  ltys <- set_names(c("solid", "solid", "22", "solid"), levels(incidence_compare$source))
  y_max <- max(c(incidence_compare$inc_100k_hi, incidence_compare$inc_100k), na.rm = TRUE) * 1.05
  x_max <- max(incidence_compare$year)

  ggplot(incidence_compare, aes(year, inc_100k, colour = source, fill = source)) +
    geom_acf_period(x_max, y_max) +
    geom_ribbon(data = filter(incidence_compare, !is.na(inc_100k_lo)),
                aes(ymin = inc_100k_lo, ymax = inc_100k_hi), alpha = 0.15, colour = NA) +
    geom_line(aes(linetype = source), linewidth = 0.7) +
    geom_point(data = filter(incidence_compare, source == "Notified (new and relapse)"), size = 1.4) +
    geom_point_interactive(aes(tooltip = tip(paste0("<b>", source, ", ", year, "</b>"),
                                             if_else(is.na(inc_100k_lo), sprintf("%.0f per 100,000", inc_100k),
                                                     sprintf("%.0f (%.0f-%.0f) per 100,000", inc_100k, inc_100k_lo, inc_100k_hi)),
                                             if_else(is.na(inc_num), "", paste0(comma(inc_num), " cases"))),
                               data_id = paste(source, year)),
                           size = 3, alpha = 0.01, show.legend = FALSE) +
    scale_colour_manual(values = cols) +
    scale_fill_manual(values = cols, guide = "none") +
    scale_linetype_manual(values = ltys) +
    scale_x_continuous(breaks = seq(2000, x_max, 5), expand = expansion(add = 0.5)) +
    scale_y_continuous(limits = c(0, y_max), labels = label_comma(),
                       expand = expansion(mult = c(0, 0.02))) +
    labs(
      title = "Notified TB and estimated TB incidence, Kiribati",
      x = NULL, y = "Rate per 100,000 population",
      caption = paste0(
        "Shaded bands: 95% uncertainty intervals. WHO re-estimates the whole series each round.\n",
        "Notification rate uses the WHO population estimate.\n",
        "Sources: WHO Global TB database (", who_report_year, " release, snapshot ", who_snapshot_date,
        "; 2025 release from the WHO extranet);\nIHME GBD 2023 Results tool."
      )
    ) +
    theme_sa() +
    theme(legend.key.width = unit(1.2, "cm")) +
    guides(colour = guide_legend(nrow = 2), linetype = guide_legend(nrow = 2))
}

# Key years table for the text
build_incidence_key_years <- function(incidence_compare, years = c(2015, 2019, 2022, 2023, 2024, 2025)) {
  incidence_compare %>%
    filter(year %in% years) %>%
    mutate(
      rate = if_else(is.na(inc_100k_lo), sprintf("%.0f", inc_100k),
                     sprintf("%.0f (%.0f-%.0f)", inc_100k, inc_100k_lo, inc_100k_hi)),
      number = if_else(is.na(inc_num_lo), sprintf("%.0f", inc_num),
                       sprintf("%.0f (%.0f-%.0f)", inc_num, inc_num_lo, inc_num_hi))
    ) %>%
    select(source, year, rate, number) %>%
    arrange(year, source)
}


# F-b Subnational CNR, crowding and expenditure ----------------------------

plot_subnational <- function(island_cnr, division_cnr, cnr_years, min_island_pop, caption_register) {
  yr_lab <- paste0(min(cnr_years), "-", max(cnr_years))

  p_island <- ggplot(island_cnr, aes(persons_per_household, cnr)) +
    geom_point_interactive(aes(size = population, colour = oi_st, shape = census_flag, data_id = island,
                               tooltip = tip(paste0("<b>", island, "</b> (", division_hies, ")"),
                                             paste0("CNR ", round(cnr), " per 100,000"),
                                             paste0(notifications, " notifications, ", yr_lab),
                                             paste0(round(persons_per_household, 1), " persons per household"),
                                             paste0("Population 2020: ", comma(population)),
                                             census_flag)),
                           stroke = 0.8, alpha = 0.85) +
    geom_text_repel(aes(label = island), size = 2.4, colour = "grey25", seed = 1,
                    min.segment.length = 0.2, segment.colour = "grey70", max.overlaps = Inf) +
    scale_colour_manual(values = c("South Tarawa" = pal_sa[["st"]], "Outer Islands" = pal_sa[["oi"]])) +
    scale_shape_manual(values = c("Census value" = 16, "Census value to check" = 1)) +
    scale_size_area(max_size = 9, labels = label_comma(), breaks = c(2000, 10000, 40000)) +
    scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.1))) +
    labs(title = "Islands: CNR and household crowding",
         x = "Persons per private household (census 2020)",
         y = paste0("CNR per 100,000, ", yr_lab), size = "Population 2020") +
    theme_sa(9) +
    theme(panel.grid.major.x = element_line(colour = "grey92")) +
    guides(colour = guide_legend(order = 1, ncol = 1), shape = guide_legend(order = 2, ncol = 1),
           size = guide_legend(order = 3, title.position = "top"))

  p_division <- ggplot(division_cnr, aes(median_monthly_pc_expenditure_aud, cnr)) +
    geom_point_interactive(aes(size = population_2019_est, data_id = division_hies,
                               tooltip = tip(paste0("<b>", division_hies, "</b>"),
                                             paste0("CNR ", round(cnr), " per 100,000"),
                                             paste0("Median expenditure A$", round(median_monthly_pc_expenditure_aud), " per person per month"))),
                           colour = pal_sa[["who"]], alpha = 0.85) +
    geom_text_repel(aes(label = division_hies), size = 2.6, colour = "grey25", seed = 1,
                    nudge_y = 30, point.padding = 0.8, min.segment.length = Inf) +
    scale_size_area(max_size = 9, guide = "none") +
    scale_x_continuous(labels = label_dollar(prefix = "A$"), expand = expansion(mult = 0.15)) +
    scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.15))) +
    labs(title = "Divisions: CNR and household expenditure",
         x = "Median monthly expenditure per person (HIES 2019-20)",
         y = paste0("CNR per 100,000, ", yr_lab)) +
    theme_sa(9) +
    theme(panel.grid.major.x = element_line(colour = "grey92"))

  wrap_plots(p_island, p_division, nrow = 1, widths = c(1.2, 1)) +
    plot_annotation(
      title = "Notified TB by island and division, with crowding and household expenditure",
      caption = paste0(
        caption_register, "\nCNR pooled over ", yr_lab,
        "; island populations are modelled, so CNRs are indicative. Islands under ",
        min_island_pop, " people omitted.\n",
        "Hollow points: census persons-per-household values that look implausible and need checking. ",
        "The HIES report has no poverty measure, so median expenditure is used.\n",
        "Sources: NTP TB register (aggregate tables); KNSO 2020 census island profile; Kiribati HIES 2019-20 (Table 63)."
      ),
      theme = theme_sa() + theme(plot.title = element_text(face = "bold", size = 12))
    )
}


# F-c Risk factors and attributable fractions ------------------------------------

plot_risk_factors <- function(risk_prevalence, risk_attributable) {
  prev_labels <- c(
    current_smoking         = "Current smoking",
    raised_glucose          = "Diabetes (raised fasting glucose\nor on medication)",
    obese                   = "Obesity (BMI 30 or more)",
    current_drinking        = "Alcohol in past 30 days",
    heavy_episodic_drinking = "Heavy episodic drinking"
  )
  prev <- risk_prevalence %>%
    mutate(label = factor(prev_labels[indicator], levels = rev(prev_labels)),
           # reversed so "Both" is drawn on top within each group
           sex = factor(str_to_sentence(sex), levels = c("Female", "Male", "Both")))

  att <- risk_attributable %>%
    mutate(risk = factor(risk, levels = rev(c("Smoking", "Diabetes", "High BMI",
                                              "Alcohol use", "Undernutrition"))))
  att_cols <- set_names(c(pal_sa[["who"]], pal_sa[["gbd"]]),
                        c(str_subset(unique(att$source), "^WHO"), str_subset(unique(att$source), "^GBD")))

  p_prev <- ggplot(prev, aes(value, label, fill = sex)) +
    geom_col_interactive(aes(tooltip = tip(paste0("<b>", str_replace_all(label, "\n", " "), "</b>"),
                                           paste0(sex, ": ", round(value, 1), "%",
                                                  if_else(is.na(lower), "", sprintf(" (%.1f-%.1f)", lower, upper)))),
                             data_id = paste(label, sex)),
                         position = position_dodge(width = 0.8), width = 0.75) +
    geom_errorbar(aes(xmin = lower, xmax = upper), orientation = "y",
                  position = position_dodge(width = 0.8), width = 0.25,
                  colour = "grey25", linewidth = 0.3, na.rm = TRUE) +
    scale_fill_manual(values = c(Both = "grey35", Male = pal_sa[["who"]], Female = pal_sa[["oi"]]),
                      breaks = c("Both", "Male", "Female")) +
    scale_x_continuous(limits = c(0, 80), expand = expansion(mult = c(0, 0.02)),
                       labels = function(x) paste0(x, "%")) +
    labs(title = "Risk factor prevalence, adults 18-69",
         subtitle = "STEPS survey 2015-16", x = NULL, y = NULL) +
    theme_sa(9) +
    theme(panel.grid.major.x = element_line(colour = "grey92"))

  p_att <- ggplot(att, aes(pct, risk, colour = source)) +
    geom_pointrange_interactive(aes(xmin = pct_lo, xmax = pct_hi, data_id = paste(risk, source),
                                    tooltip = tip(paste0("<b>", risk, "</b>"), source,
                                                  sprintf("%.1f%% (%.1f-%.1f)", pct, pct_lo, pct_hi))),
                    position = position_dodge(width = 0.6), size = 0.3, linewidth = 0.5) +
    scale_colour_manual(values = att_cols) +
    scale_x_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.05)),
                       labels = function(x) paste0(x, "%")) +
    labs(title = "Share of TB attributable to each risk factor",
         subtitle = "Point estimate and 95% uncertainty interval", x = NULL, y = NULL) +
    theme_sa(9) +
    theme(panel.grid.major.x = element_line(colour = "grey92")) +
    guides(colour = guide_legend(ncol = 1))

  wrap_plots(p_prev, p_att, nrow = 1) +
    plot_annotation(
      title = "TB risk factors and comorbidities, Kiribati",
      caption = paste0(
        "WHO and GBD measure different things (incident cases vs deaths) with different risk definitions; ",
        "GBD 2023 attributes no TB burden to undernutrition.\n",
        "WHO shares = attributable cases / estimated incident cases, same year. ",
        "Attributable fractions overlap and do not add up.\n",
        "Sources: Kiribati STEPS 2015-16 fact sheet (MHMS/WHO); WHO Global TB database (",
        who_report_year, " release); IHME GBD 2023 Results tool."
      ),
      theme = theme_sa() + theme(plot.title = element_text(face = "bold", size = 12))
    )
}


# F-d Child TB and bacteriological confirmation -------------------------------------

plot_child_bact <- function(child_share, bact_share, who_child_share, caption_register) {
  cols <- c("South Tarawa" = pal_sa[["st"]], "Outer Islands" = pal_sa[["oi"]],
            "National" = pal_sa[["notified"]])
  # shade to the year after the last register year: ACF is ongoing
  x_max <- max(child_share$year) + 1
  x_min <- min(child_share$year)

  p_child <- ggplot(child_share, aes(year, pct, colour = geo, linetype = age)) +
    geom_acf_period(x_max, max(child_share$pct, who_child_share$pct) * 1.25) +
    geom_hline(yintercept = who_child_share$pct, linetype = "22", colour = pal_sa[["who"]]) +
    annotate("text", x = x_min, y = 1, vjust = 0, hjust = 0, size = 2.5, colour = pal_sa[["who"]],
             label = sprintf("Blue line: WHO estimated child share of incidence, %d (%.0f%%)",
                             who_child_share$year, who_child_share$pct)) +
    geom_line(linewidth = 0.7) +
    geom_point_interactive(aes(tooltip = tip(paste0("<b>", geo, ", ", year, "</b>"),
                                             paste0("Aged ", age, ": ", round(pct, 1), "%"),
                                             paste0(numerator, " of ", denominator, " notifications")),
                               data_id = paste(geo, age, year)), size = 1.1) +
    scale_colour_manual(values = cols) +
    scale_linetype_manual(values = c("0-9" = "solid", "0-14" = "42"), guide = "none") +
    geom_text(data = child_share %>% filter(age == "0-14", year == max(year)),
              aes(label = "National\n0-14"), hjust = -0.15, size = 2.5, lineheight = 0.9,
              show.legend = FALSE) +
    scale_y_continuous(limits = c(0, NA), labels = function(x) paste0(x, "%"),
                       expand = expansion(mult = c(0, 0.02))) +
    labs(title = "Children, % of notifications",
         subtitle = "Solid lines: aged 0-9 by area. Dashed line: national, aged 0-14",
         x = NULL, y = NULL, colour = NULL) +
    theme_sa(9)

  p_bact <- ggplot(bact_share, aes(year, pct, colour = geo)) +
    geom_acf_period(x_max, 100) +
    geom_line(linewidth = 0.7) +
    geom_point_interactive(aes(tooltip = tip(paste0("<b>", geo, ", ", year, "</b>"),
                                             paste0(round(pct, 1), "% bacteriologically confirmed")),
                               data_id = paste(geo, year)), size = 1.1) +
    scale_colour_manual(values = cols) +
    scale_y_continuous(limits = c(0, 100), labels = function(x) paste0(x, "%"),
                       expand = expansion(mult = c(0, 0.02))) +
    labs(title = "Bacteriologically confirmed, % of notifications", x = NULL, y = NULL, colour = NULL) +
    theme_sa(9)

  wrap_plots(p_child, p_bact, nrow = 1, guides = "collect") +
    plot_annotation(
      title = "Child TB and bacteriological confirmation, South Tarawa and outer islands",
      caption = paste0(
        caption_register, "\n",
        "Denominators are all notifications that year (South Tarawa and outer islands: those with classified geography); ",
        "not recorded counted as not confirmed.\n",
        "Children 0-9 by area; national 0-14 (dashed) is comparable with the WHO estimated child share of incidence (0-14 / all ages).\n",
        "Sources: NTP TB register (aggregate tables); WHO Global TB database (", who_report_year, " release)."
      ),
      theme = theme_sa() + theme(plot.title = element_text(face = "bold", size = 12))
    ) &
    theme(legend.position = "bottom")
}


# Annex C Data landscape -------------------------------------------------------------

build_landscape_table <- function(landscape) {
  landscape %>%
    transmute(
      Source = source,
      Years = years,
      `Geographic level` = geographic_level,
      `Key variables` = key_variables,
      `Access status` = access_status,
      `What it answers for the NSP` = what_it_answers_for_the_nsp
    )
}


# Captions -------------------------------------------------------------------------------

caption_for_register <- function(register_ref) {
  if (register_ref == "dummy-register") "DUMMY REGISTER DATA: made-up values for testing only. Do not use."
  else paste0("NTP TB register, aggregate tables (KI-TB-epirev run ", register_ref, ").")
}
