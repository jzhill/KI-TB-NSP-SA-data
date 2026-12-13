# Title and Description --------------------------------------------
# 03_output_functions.R
# Purpose: Plot and table functions for every output: main figures, figures that
#          combine sources, WHO data figures (build_x_*/plot_x_*) and Annex C.
#          Each takes tidy tables from 02_tidy_data.R
# Drafted with Claude Code for the Kiribati TB NSP situation analysis
# Last modified: 2026-12-13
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

# Colour for flagged points (artefacts or signals to check)
col_flag_sa <- "#D55E00"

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

  island_panel <- function(d, x, x_text, title, x_lab, log_x = FALSE) {
    p <- ggplot(d, aes(.data[[x]], cnr)) +
      geom_point_interactive(aes(size = population, colour = oi_st, shape = census_flag, data_id = island,
                                 tooltip = tip(paste0("<b>", island, "</b> (", division_hies, ")"),
                                               paste0("CNR ", round(cnr), " per 100,000"),
                                               paste0(notifications, " notifications, ", yr_lab),
                                               x_text,
                                               paste0("Population 2020: ", comma(population)),
                                               census_flag)),
                             stroke = 0.8, alpha = 0.85) +
      geom_text_repel(aes(label = island), size = 2.4, colour = "grey25", seed = 1,
                      min.segment.length = 0.2, segment.colour = "grey70", max.overlaps = Inf) +
      scale_colour_manual(values = c("South Tarawa" = pal_sa[["st"]], "Outer Islands" = pal_sa[["oi"]])) +
      scale_shape_manual(values = c("Census value" = 16, "Census value to check" = 1)) +
      scale_size_area(max_size = 9, labels = label_comma(), breaks = c(2000, 10000, 40000)) +
      scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.1))) +
      labs(title = title, x = x_lab, y = paste0("CNR per 100,000, ", yr_lab), size = "Population 2020") +
      theme_sa(9) +
      theme(panel.grid.major.x = element_line(colour = "grey92")) +
      guides(colour = guide_legend(order = 1, ncol = 1), shape = guide_legend(order = 2, ncol = 1),
             size = guide_legend(order = 3, title.position = "top"))
    if (log_x) p + scale_x_log10(labels = label_comma()) else p
  }
  # Census household sizes above 10 (Aranuka) would stretch the axis: shown as an edge marker instead
  crowd_main <- filter(island_cnr, persons_per_household <= 10)
  crowd_out  <- filter(island_cnr, persons_per_household > 10)
  x_edge <- max(crowd_main$persons_per_household) + 0.6
  p_island <- island_panel(crowd_main, "persons_per_household",
                           paste0(round(crowd_main$persons_per_household, 1), " persons per household"),
                           "Islands: CNR and household crowding", "Persons per private household (census 2020)") +
    geom_point_interactive(data = crowd_out, aes(x = x_edge, y = cnr, data_id = island,
                                                 tooltip = tip(paste0("<b>", island, "</b> (outlier, off scale)"),
                                                               paste0("CNR ", round(cnr), " per 100,000"),
                                                               paste0(round(persons_per_household, 1), " persons per household: census value to check"))),
                           shape = 62, size = 5, colour = pal_sa[["oi"]], inherit.aes = FALSE) +
    geom_text(data = crowd_out, aes(x = x_edge, y = cnr, label = paste0(island, "\n", round(persons_per_household, 1), " per household")),
              hjust = 1.15, size = 2.3, colour = "grey25", lineheight = 0.9, inherit.aes = FALSE)
  p_density <- island_panel(island_cnr, "density_per_km2",
                            paste0(comma(round(island_cnr$density_per_km2)), " people per km2"),
                            "Islands: CNR and population density", "People per km2, census 2020 (log scale)",
                            log_x = TRUE)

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

  wrap_plots(p_island, p_density, p_division, nrow = 1, widths = c(1.1, 1.1, 0.9), guides = "collect") +
    plot_annotation(
      title = "Notified TB by island and division, with crowding, density and household expenditure",
      caption = paste0(
        caption_register, "\nCNR pooled over ", yr_lab,
        "; island populations are modelled, so CNRs are indicative. Islands under ",
        min_island_pop, " people omitted.\n",
        "Hollow points: census persons-per-household values that look implausible and need checking; > marks an island off the crowding scale.\nSouth Tarawa includes Betio. ",
        "The HIES report has no poverty measure, so median expenditure is used.\n",
        "Sources: NTP TB register (aggregate tables); KNSO 2020 census island profile; Kiribati HIES 2019-20 (Table 63)."
      ),
      theme = theme_sa() + theme(plot.title = element_text(face = "bold", size = 12))
    )
}


# F-c Risk factors and attributable fractions ------------------------------------

plot_risk_factors <- function(risk_prevalence, risk_attributable, undernourishment_year) {
  prev_labels <- c(
    current_smoking         = "Current smoking",
    raised_glucose          = "Diabetes (raised fasting glucose\nor on medication)",
    obese                   = "Obesity (BMI 30 or more)",
    current_drinking        = "Alcohol in past 30 days",
    undernourishment        = "Undernourishment\n(FAO, whole population)"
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

  p_prev <- ggplot(prev, aes(value, label, fill = sex, group = sex)) +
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
    labs(title = "Risk factor prevalence",
         subtitle = paste0("Adults 18-69, STEPS survey 2015-16; undernourishment ", undernourishment_year),
         x = NULL, y = NULL) +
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
        "The STEPS fact sheet has no underweight measure, so FAO's prevalence of undernourishment (the exposure WHO uses for its undernutrition estimate) is shown.\n",
        "GBD's high-BMI attribution runs against evidence that TB risk falls as BMI rises (Saunders et al., Int J Epidemiol 2025).\n",
        "Sources: Kiribati STEPS 2015-16 fact sheet (MHMS/WHO); FAO via World Bank (SN.ITK.DEFC.ZS); WHO Global TB database (",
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


# Register vs WHO: the same quantities from two sources ------------------------

plot_reg_who <- function(reg_who_compare, caption_register) {
  d <- reg_who_compare %>%
    pivot_longer(c(register, who), names_to = "source", values_to = "n") %>%
    mutate(source = recode(source, register = "NTP register", who = "Reported to WHO"),
           flag = abs(diff_pct) >= 10,
           tt = tip(paste0("<b>", indicator, ", ", year, "</b>"),
                    paste0("Register: ", reg_who_compare$register[match(paste(year, indicator), paste(reg_who_compare$year, reg_who_compare$indicator))]),
                    paste0("WHO: ", reg_who_compare$who[match(paste(year, indicator), paste(reg_who_compare$year, reg_who_compare$indicator))]),
                    paste0("Difference: ", sprintf("%+.0f%%", diff_pct))))
  ggplot(d, aes(year, n, colour = source)) +
    geom_line(aes(linetype = source), linewidth = 0.7, na.rm = TRUE) +
    geom_point_interactive(aes(tooltip = tt, data_id = paste(indicator, year)), size = 1.5, na.rm = TRUE) +
    geom_point(data = ~ filter(.x, flag, source == "Reported to WHO"), shape = 21, size = 4, colour = col_flag_sa,
               stroke = 0.9, na.rm = TRUE) +
    facet_wrap(~ indicator, scales = "free_y", nrow = 1) +
    scale_colour_manual(values = c("NTP register" = "grey20", "Reported to WHO" = pal_sa[["who"]])) +
    scale_linetype_manual(values = c("NTP register" = "solid", "Reported to WHO" = "22")) +
    scale_x_continuous(breaks = seq(2014, 2024, 4)) +
    scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.08))) +
    labs(title = "The same counts from the NTP register and from WHO reports",
         subtitle = "Orange rings: years where the two differ by 10% or more",
         x = NULL, y = "Cases",
         caption = paste0(caption_register, "\nRegister counts other than 'new and relapse' include all registered case types; ",
                          "WHO counts are new and relapse. Source: WHO Global TB database (", who_report_year, " release).")) +
    theme_sa(9) + theme(strip.text = element_text(face = "bold"), legend.key.width = unit(1, "cm"))
}


# Monthly registrations and seasonality ---------------------------------------------

plot_monthly_register <- function(reg_monthly, caption_register) {
  x_lim <- c(min(reg_monthly$month_date) - 20, max(reg_monthly$month_date) + 20)
  p_month <- ggplot(reg_monthly, aes(month_date)) +
    annotate("rect", xmin = as.Date("2023-04-01"), xmax = x_lim[2], ymin = -Inf, ymax = Inf, fill = "grey90") +
    annotate("rect", xmin = as.Date("2022-10-01"), xmax = as.Date("2022-12-31"), ymin = -Inf, ymax = Inf, fill = "grey82") +
    annotate("text", x = as.Date("2023-05-01"), y = Inf, vjust = 1.4, hjust = 0, size = 2.5, label = "PEARL ACF from Apr 2023") +
    annotate("text", x = as.Date("2022-09-15"), y = Inf, vjust = 1.4, hjust = 1, size = 2.5, label = "Nanikai pilot") +
    geom_col_interactive(aes(y = n, tooltip = tip(paste0("<b>", format(month_date, "%b %Y"), "</b>"), paste0(n, " registered")),
                             data_id = as.character(month_date)), fill = "grey55", width = 25) +
    geom_line(aes(y = roll12), colour = pal_sa[["gbd"]], linewidth = 0.9, na.rm = TRUE) +
    scale_x_date(limits = x_lim, date_breaks = "1 year", date_labels = "%Y", expand = expansion(0)) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
    labs(title = "Registered per month (bars) and 12-month average (line)", x = NULL, y = "Cases") +
    theme_sa(9)
  p_season <- ggplot(reg_monthly, aes(month, factor(year, levels = rev(sort(unique(year)))), fill = n)) +
    geom_tile_interactive(aes(tooltip = tip(paste0("<b>", month, " ", year, "</b>"), paste0(n, " registered")),
                              data_id = as.character(month_date)), colour = "white", linewidth = 0.6) +
    geom_text(aes(label = n, colour = n > quantile(n, 0.7)), size = 2.3, show.legend = FALSE) +
    scale_fill_gradient(low = "#f1eef6", high = "#54278f", name = "Cases") +
    scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = "grey20")) +
    labs(title = "Seasonality: registrations by month and year", x = NULL, y = NULL) +
    theme_sa(9) + theme(panel.grid = element_blank(), legend.position = "right")
  (p_month / p_season) + plot_layout(heights = c(1, 1.3)) +
    plot_annotation(
      title = "TB registrations by month, NTP register",
      caption = paste0(caption_register, "\nBy date registered, all case types; months after the last register entry are left out."),
      theme = theme_sa() + theme(plot.title = element_text(face = "bold", size = 12))
    )
}


# WHO programme counts, with reporting status ---------------------------------------

plot_who_programme <- function(who_programme) {
  d <- who_programme %>%
    mutate(panel = factor(paste0(indicator, " (WHO collects from ", first_year_collected, ")"),
                          paste0(levels(indicator), " (WHO collects from ",
                                 distinct(who_programme, indicator, first_year_collected) %>% arrange(indicator) %>% pull(first_year_collected), ")")))
  y_top <- d %>% group_by(panel) %>% summarise(top = max(value, na.rm = TRUE))
  d <- left_join(d, y_top, by = "panel")
  ggplot(d, aes(year)) +
    geom_tile(data = ~ filter(.x, status == "Not collected by WHO"), aes(y = top / 2, height = Inf),
              width = 1, fill = "grey93") +
    geom_col_interactive(data = ~ filter(.x, status == "Reported"),
                         aes(y = value, tooltip = tip(paste0("<b>", indicator, ", ", year, "</b>"), comma(value)),
                             data_id = paste(indicator, year)), fill = pal_sa[["who"]], width = 0.7) +
    geom_text(data = ~ filter(.x, status == "Reported"), aes(y = value, label = comma(value)), vjust = -0.3, size = 2.4) +
    geom_text(data = ~ filter(.x, status == "Not reported"), aes(y = 0, label = "not\nreported"),
              vjust = -0.2, size = 2.1, colour = col_flag_sa, lineheight = 0.85) +
    geom_text(data = ~ filter(.x, status == "Not collected by WHO"), aes(y = top * 0.5, label = "not\ncollected"),
              size = 2.1, colour = "grey55", lineheight = 0.85) +
    facet_wrap(~ panel, ncol = 2, scales = "free_y") +
    scale_x_continuous(breaks = seq(min(d$year), max(d$year)), expand = expansion(add = 0.5)) +
    scale_y_continuous(labels = label_comma(), limits = c(0, NA), expand = expansion(mult = c(0, 0.2))) +
    labs(title = "Case finding, contact and TPT counts reported to WHO, Kiribati",
         subtitle = "Each count is new to WHO data collection since 2018; grey years were not collected, orange marks years Kiribati did not report",
         x = NULL, y = NULL,
         caption = paste0("Collection start = first year any country reported the variable. Xpert tests: laboratory data, to 2024.\n",
                          "Source: WHO Global TB database (", who_report_year, " release; laboratory data from the WHO TB data download service).")) +
    theme_sa(9) + theme(strip.text = element_text(face = "bold", hjust = 0), panel.grid.major.x = element_blank())
}


# Notified vs estimated incidence by age: GBD and WHO -------------------------------

plot_age_estimates <- function(age_gbd_compare, age_who_compare, caption_register) {
  cols_age <- c("0-14" = pal_sa[["st"]], "15-54" = pal_sa[["who"]], "55+" = pal_sa[["gbd"]])
  x_max <- max(age_who_compare$year)
  x_scale <- scale_x_continuous(breaks = seq(2000, x_max, 5), limits = c(2000, x_max + 1.5))
  y_max <- max(age_gbd_compare$ratio, 2) * 1.1
  p_gbd <- ggplot(age_gbd_compare, aes(year, ratio, colour = age_broad)) +
    geom_hline(yintercept = 1, colour = "grey40") +
    geom_line(linewidth = 0.7) +
    geom_point_interactive(aes(tooltip = tip(paste0("<b>Aged ", age_broad, ", ", year, "</b>"),
                                             paste0("Notified: ", notified),
                                             paste0("GBD incidence: ", round(gbd), " (", round(gbd_lo), "-", round(gbd_hi), ")"),
                                             paste0("Ratio: ", number(ratio, 0.01))),
                               data_id = paste("gbd", age_broad, year)), size = 1.6) +
    geom_text(data = ~ filter(.x, year == max(year)), aes(label = age_broad), hjust = -0.3, size = 2.8, show.legend = FALSE) +
    scale_colour_manual(values = cols_age, guide = "none") +
    scale_y_continuous(limits = c(0, y_max), expand = expansion(0)) + x_scale +
    labs(title = "Notified / GBD 2023 estimated incidence", x = NULL, y = "Ratio (1 = notified equals estimate)") +
    theme_sa(9)
  p_who <- ggplot(age_who_compare, aes(year, ratio, colour = age_broad)) +
    geom_hline(yintercept = 1, colour = "grey40") +
    geom_line(data = ~ filter(.x, round == "WHO 2025 report"), linewidth = 0.7) +
    geom_point_interactive(aes(shape = round,
                               tooltip = tip(paste0("<b>Aged ", age_broad, ", ", year, "</b> (", round, ")"),
                                             paste0("Notified: ", notified, " (", notified_source, ")"),
                                             paste0("WHO incidence: ", round(who), " (", round(who_lo), "-", round(who_hi), ")"),
                                             paste0("Ratio: ", number(ratio, 0.01))),
                               data_id = paste("who", round, age_broad, year)), size = 1.8) +
    scale_colour_manual(values = cols_age, name = "Age") +
    scale_shape_manual(values = c(16, 17), name = NULL) +
    scale_y_continuous(limits = c(0, y_max), expand = expansion(0)) + x_scale +
    labs(title = "Notified / WHO estimated incidence", x = NULL, y = "Ratio (1 = notified equals estimate)") +
    theme_sa(9) + theme(legend.title = element_text())
  (p_gbd / p_who) +
    plot_annotation(
      title = "Notified TB against estimated incidence, by age: GBD and WHO",
      caption = paste0(caption_register, "\nNotified: all registered cases by age (register); for years it does not cover,\nnew and relapse cases by age as reported to WHO.\n",
                       "GBD 2023 incidence (new and relapse episodes) summed to the same broad age groups; ends 2023.\n",
                       "WHO 2025 round: age split for 2000-2024 (github.com/GTB-TME/gtbreport2025); ", who_report_year, " round: ", who_report_year - 1, " only.\n",
                       "Sources: NTP TB register (aggregate tables); IHME GBD 2023 Results tool; WHO Global TB database."),
      theme = theme_sa() + theme(plot.title = element_text(face = "bold", size = 12))
    )
}


# Diabetes and TB by age: GBD and WHO ---------------------------------------------

plot_diabetes_age <- function(diabetes_gbd, diabetes_who) {
  cols_age <- c("20-54" = pal_sa[["who"]], "55+" = pal_sa[["gbd"]])
  y_max <- max(diabetes_gbd$upper * 100, diabetes_who$pct_hi) * 1.05
  p_gbd <- ggplot(diabetes_gbd, aes(year, val * 100, colour = age, fill = age)) +
    geom_ribbon(aes(ymin = lower * 100, ymax = upper * 100), alpha = 0.12, colour = NA) +
    geom_line(linewidth = 0.7) +
    geom_point_interactive(aes(tooltip = tip(paste0("<b>Aged ", age, ", ", year, "</b>"),
                                             sprintf("%.0f%% (%.0f-%.0f) of TB deaths", val * 100, lower * 100, upper * 100)),
                               data_id = paste(age, year)), size = 0.7) +
    geom_text(data = ~ filter(.x, year == max(year)), aes(label = age), hjust = -0.3, size = 2.8, show.legend = FALSE) +
    scale_colour_manual(values = cols_age, guide = "none") + scale_fill_manual(values = cols_age, guide = "none") +
    scale_x_continuous(limits = c(2000, max(diabetes_gbd$year) + 2.5)) +
    scale_y_continuous(limits = c(0, y_max), labels = function(x) paste0(x, "%"), expand = expansion(0)) +
    labs(title = "GBD 2023: % of TB deaths attributable to high fasting glucose, by age",
         x = NULL, y = NULL) +
    theme_sa(9)
  p_who <- ggplot(diabetes_who, aes(paste0(str_remove(round, "WHO "), "\n(", year, ")"), pct)) +
    geom_pointrange_interactive(aes(ymin = pct_lo, ymax = pct_hi, data_id = round,
                                    tooltip = tip(paste0("<b>", round, " (", year, ")</b>"),
                                                  sprintf("%.0f (%.0f-%.0f) cases in adults 18+ attributable to diabetes", attributable, att_lo, att_hi),
                                                  sprintf("%.0f%% (%.0f-%.0f) of incident TB aged 15+", pct, pct_lo, pct_hi))),
                                colour = pal_sa[["who"]], size = 0.5, linewidth = 0.7) +
    scale_y_continuous(limits = c(0, y_max), labels = function(x) paste0(x, "%"), expand = expansion(0)) +
    labs(title = "WHO: % of adult incident TB\nattributable to diabetes", x = NULL, y = NULL) +
    theme_sa(9)
  (p_gbd | p_who) + plot_layout(widths = c(2.2, 1)) +
    plot_annotation(
      title = "Diabetes and TB by age: GBD and WHO estimates",
      caption = paste0("GBD and WHO measure different things: GBD attributes TB deaths, WHO attributes incident cases. GBD reports only two adult age groups.\n",
                       "WHO gives diabetes-attributable cases for ages 18+ only; the share uses estimated incidence aged 15+ (the nearest published denominator).\n",
                       "Sources: IHME GBD 2023 Results tool; WHO Global TB database (2025 and ", who_report_year, " rounds)."),
      theme = theme_sa() + theme(plot.title = element_text(face = "bold", size = 12))
    )
}


# WHO data figures (package section 2) ----------------------------------------------
# Candidate figures from the full WHO Global TB database (variables Kiribati reports
# that rarely appear in WHO reports). Input is the list from load_who_explore()
# (sa_tidy$who_explore); build_x_*() returns the table behind a figure, plot_x_*()
# the ggplot. They read raw WHO tables directly, so the data step stays here

## Helpers ------------------------------------------------------------

# Kiribati rows of one WHO table
kir <- function(w, dataset) filter(w[[dataset]], iso3 == "KIR")

# Standard caption naming the WHO round and datasets
caption_who <- function(datasets, extra = NULL) {
  paste0(c(extra, paste0("Source: WHO Global TB database, ", who_report_year, " release (", datasets, ").")),
         collapse = "\n")
}

# Colour for flagged points (artefact or signal to check)
col_flag <- "#D55E00"


## X01 Xpert testing volume and positivity ----------------------------------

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


## X02 Rifampicin resistance testing coverage -----------------------------------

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


## X03 Household contact cascade -------------------------------------------------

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


## X04 How cases were found: screening yield -------------------------------------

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


## X05 TPT: who receives it ----------------------------------------------------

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


## X06 Child TB notifications by age band ------------------------------------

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


## X07 Notified vs estimated by age and sex -----------------------------------------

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
         caption = caption_who("notifications; age-sex estimates", "Read with figure 2.1: national incidence is itself about twice notifications.")) +
    theme_sa() + theme(legend.position = "none", panel.grid.major.x = element_line(colour = "grey92"))
}


## X08 Diagnostic basis of new cases, long run -------------------------------------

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


## X09 Relapses by diagnostic basis -------------------------------------------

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


## X10 Treatment outcomes and deaths --------------------------------------------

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


## X11 How WHO estimates incidence for Kiribati ---------------------------------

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


## X12 HIV testing coverage --------------------------------------------------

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


## X13 Reporting quality grid ------------------------------------------------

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


## X14 Funding: budget, received, spent ----------------------------------------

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


## X15 Pacific peers -----------------------------------------------------------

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
  # one bar per country within each indicator, sorted by value
  d <- d %>%
    arrange(indicator, value) %>%
    mutate(row = factor(paste(indicator, iso3, sep = "__"), levels = unique(paste(indicator, iso3, sep = "__"))))
  ggplot(d, aes(value, row, fill = kir)) +
    geom_col_interactive(aes(tooltip = paste0("<b>", country, "</b><br>", label), data_id = paste(iso3, indicator)),
                         width = 0.7) +
    geom_text(aes(label = label, colour = kir), hjust = -0.15, size = 2.4) +
    facet_wrap(~ indicator, ncol = 2, scales = "free") +
    scale_fill_manual(values = c(`TRUE` = col_flag, `FALSE` = "grey65"), guide = "none") +
    scale_colour_manual(values = c(`TRUE` = col_flag, `FALSE` = "grey35"), guide = "none") +
    scale_y_discrete(labels = function(x) sub(".*__", "", x)) +
    scale_x_continuous(expand = expansion(mult = c(0, 0.25))) +
    labs(title = paste0("Kiribati (orange) among Pacific programmes, pooled ", min(years), "-", max(years)),
         subtitle = paste("Child share second only to Marshall Islands; Xpert use and under-5 contact TPT high, second to Vanuatu. HIV status known for about",
                          "\nhalf of patients against 90-100% in Fiji, FSM and Marshall Islands. Deaths on treatment (8%) are among the highest."),
         x = NULL, y = NULL,
         caption = caption_who("notifications, outcomes, contacts and TPT, laboratories",
                               paste0("Outcomes: cohorts ", min(years) - 1, "-", max(years) - 1, ". Countries shown only where they report the variable.\n",
                                      "FJI Fiji, FSM Micronesia, KIR Kiribati, MHL Marshall Islands, PNG Papua New Guinea, SLB Solomon Islands, VUT Vanuatu."))) +
    theme_sa(9) +
    theme(axis.text.x = element_blank(), axis.ticks.x = element_blank(), axis.line.x = element_blank(),
          panel.grid.major = element_blank(), strip.text = element_text(face = "bold", hjust = 0))
}


## X16 Laboratory capacity reported to WHO -------------------------------------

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


# Outputs folder: data inputs note --------------------------------------------------

# Lines for outputs/README.md: which inputs the current outputs were built from,
# and when each output folder was last written. Each runner writes it at the end
build_outputs_note <- function(outputs_root = here("outputs")) {
  sa_inputs_path <- here("data-processed", "sa_inputs.qs2")
  register_ref <- if (file.exists(sa_inputs_path)) qs2::qs_read(sa_inputs_path)$register_ref else "not loaded yet"
  labs_path <- file.path(cache_dir, "who-download-service", "labs.csv")
  fao_path <- file.path(cache_dir, "world-bank", "SN.ITK.DEFC.ZS_KIR.json")
  file_date <- function(path) if (file.exists(path)) format(file.mtime(path), "%Y-%m-%d") else "not downloaded yet"
  folders <- list.dirs(outputs_root, recursive = FALSE)
  folder_dates <- map_chr(folders, function(f) {
    files <- list.files(f, recursive = TRUE, full.names = TRUE)
    if (length(files) == 0) "empty" else format(max(file.mtime(files)), "%Y-%m-%d %H:%M")
  })
  c(
    "# Outputs",
    "",
    "Generated by R/03_run_outputs.R; each run overwrites every folder. Never commit or share publicly:",
    "figures built from the register are for the team covered by MHMS data access agreements only.",
    "",
    "## Data inputs",
    "",
    paste0("- **NTP register tables:** ", register_ref,
           if (register_ref == "dummy-register") " (made-up values; set KI_TB_REGISTER_TABLES in .Renviron to use the real tables)" else " (KI-TB-epirev run)"),
    paste0("- **WHO Global TB database:** ", who_report_year, " release, GitHub snapshot ", who_snapshot_date,
           "; 2025 round estimates (committed copy in data-raw/who-gtb-2025round/)"),
    paste0("- **WHO laboratory data:** WHO TB data download service, downloaded ", file_date(labs_path)),
    "- **IHME GBD 2023:** Results tool extracts in data-raw/ihme-gbd/",
    "- **KNSO 2020 census island profile; HIES 2019-20 Table 63; STEPS 2015-16 fact sheet:** data-raw/",
    paste0("- **FAO prevalence of undernourishment (World Bank API):** downloaded ", file_date(fao_path)),
    "",
    "## Output folders (last written)",
    "",
    if (length(folders) == 0) "- none yet" else paste0("- `", basename(folders), "/`: ", folder_dates)
  )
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
