# Title and Description --------------------------------------------
# 03_output_functions.R
# Purpose: Plot and table functions for the SA integrated figures, figures that
#          combine sources, and Annex C. Each takes tidy tables from 02_tidy_data.R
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
    "Generated by the R/03_run_*.R runners; each run overwrites its own folder. Never commit or share publicly:",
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
