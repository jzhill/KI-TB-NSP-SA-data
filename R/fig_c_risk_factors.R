# fig_c_risk_factors.R
# SA figure F-c (section 5): TB risk factors and comorbidities, Kiribati.
#   Panel A: prevalence among adults 18-69, STEPS 2015-16 (fact sheet, D114)
#   Panel B: share of TB attributable to each risk factor
#            - WHO 2025 report: % of incident TB cases, 2024
#            - GBD 2023: % of TB deaths, 2023
# The two panel B sources measure different things (incidence vs deaths) and
# use different risk definitions; the caption says so. GBD 2023 has no
# undernutrition-TB attribution, so undernutrition comes from WHO only.
# Public data only -> outputs/public/.

source(here::here("R", "00_setup.R"))

# ---- Panel A: STEPS prevalence --------------------------------------------------
steps <- read_csv(file.path(path_raw, "steps", "steps_2015_16_factsheet_D114.csv"),
                  show_col_types = FALSE)
steps_keep <- c(
  current_smoking  = "Current smoking",
  raised_glucose   = "Diabetes (raised fasting glucose\nor on medication)",
  obese            = "Obesity (BMI 30 or more)",
  current_drinking = "Alcohol in past 30 days",
  heavy_episodic_drinking = "Heavy episodic drinking"
)
panel_a <- steps |>
  filter(indicator %in% names(steps_keep), sex %in% c("male", "female", "both")) |>
  mutate(
    label = factor(steps_keep[indicator], levels = rev(steps_keep)),
    sex = factor(str_to_sentence(sex), levels = c("Female", "Male", "Both")),  # reversed so Both is drawn on top
    # Suppress error bars where the printed CI is implausible (see PROVENANCE)
    lower = if_else(!is.na(source_note) & source_note != "", NA_real_, lower),
    upper = if_else(is.na(lower), NA_real_, upper)
  )

# ---- Panel B: attributable shares ------------------------------------------------
who_att <- who_attributable()
who_inc_2024 <- who_estimates_2025round() |> filter(year == unique(who_att$year))
stopifnot(nrow(who_inc_2024) == 1)

who_b <- who_att |>
  filter(risk_factor %in% c("diabetes", "smoking", "alcohol", "undernutrition")) |>
  transmute(
    risk = recode(risk_factor,
                  diabetes = "Diabetes", smoking = "Smoking",
                  alcohol = "Alcohol use", undernutrition = "Undernutrition"),
    source = sprintf("WHO 2025 report: %% of incident TB, %d", year),
    pct = best / who_inc_2024$inc_num * 100,
    pct_lo = lo / who_inc_2024$inc_num * 100,
    pct_hi = hi / who_inc_2024$inc_num * 100,
    best, lo, hi
  )

gbd_b <- gbd_read("risks_individual") |>
  filter(year == 2023, sex == "Both", age == "All ages",
         metric == "Percent", measure == "Deaths", rei != "All risk factors") |>
  transmute(
    risk = recode(rei,
                  "High fasting plasma glucose" = "Diabetes",
                  "Smoking" = "Smoking",
                  "High alcohol use" = "Alcohol use",
                  "High body-mass index" = "High BMI"),
    source = "GBD 2023: % of TB deaths, 2023",
    pct = val * 100, pct_lo = lower * 100, pct_hi = upper * 100
  )

panel_b <- bind_rows(who_b, gbd_b) |>
  mutate(risk = factor(risk, levels = rev(c("Smoking", "Diabetes", "High BMI",
                                            "Alcohol use", "Undernutrition"))))

# ---- Plot -------------------------------------------------------------------------
pa <- ggplot(panel_a, aes(value, label, fill = sex)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.75) +
  geom_errorbar(aes(xmin = lower, xmax = upper), orientation = "y",
                 position = position_dodge(width = 0.8), width = 0.25,
                 colour = "grey25", linewidth = 0.3, na.rm = TRUE) +
  scale_fill_manual(values = c(Both = "grey35", Male = pal[["who_2026"]], Female = pal[["oi"]]),
                    breaks = c("Both", "Male", "Female")) +
  scale_x_continuous(limits = c(0, 80), expand = expansion(mult = c(0, 0.02)),
                     labels = function(x) paste0(x, "%")) +
  labs(title = "A. Risk factor prevalence, adults 18-69",
       subtitle = "STEPS survey 2015-16", x = NULL, y = NULL) +
  theme_sa(9) +
  theme(panel.grid.major.y = element_blank(), panel.grid.major.x = element_line(colour = "grey92"))

pb <- ggplot(panel_b, aes(pct, risk, colour = source)) +
  geom_pointrange(aes(xmin = pct_lo, xmax = pct_hi),
                  position = position_dodge(width = 0.6), size = 0.3, linewidth = 0.5) +
  scale_colour_manual(values = setNames(c(pal[["who_2025"]], pal[["gbd"]]),
                                        c(unique(who_b$source), unique(gbd_b$source)))) +
  scale_x_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.05)),
                     labels = function(x) paste0(x, "%")) +
  labs(title = "B. Share of TB attributable to each risk factor",
       subtitle = "Point estimate and 95% uncertainty interval", x = NULL, y = NULL) +
  theme_sa(9) +
  theme(panel.grid.major.y = element_blank(), panel.grid.major.x = element_line(colour = "grey92")) +
  guides(colour = guide_legend(ncol = 1))

caption <- paste0(
  "WHO and GBD measure different things (incident cases vs deaths) with different risk definitions; ",
  "GBD 2023 attributes no TB burden to undernutrition.\n",
  "WHO shares = attributable cases / estimated incident cases (WHO 2025 report, 2024). ",
  "Attributable fractions overlap and do not add up.\n",
  "Sources: Kiribati STEPS 2015-16 fact sheet (MHMS/WHO); WHO Global TB Programme (gtbreport2025, rf); ",
  "IHME GBD 2023 Results tool."
)

if (requireNamespace("patchwork", quietly = TRUE)) {
  p <- patchwork::wrap_plots(pa, pb, nrow = 1, widths = c(1, 1)) +
    patchwork::plot_annotation(
      title = "TB risk factors and comorbidities, Kiribati",
      caption = caption,
      theme = theme_sa() + theme(plot.title = element_text(face = "bold", size = 12))
    )
  save_figure(p,
              bind_rows(mutate(panel_a, panel = "A", label = as.character(label), sex = as.character(sex)),
                        mutate(panel_b, panel = "B", risk = as.character(risk))),
              "fig_c_risk_factors", out_dir(uses_register = FALSE), width = 24, height = 11)
} else {
  message("Install 'patchwork' to combine panels; saving them separately.")
  save_figure(pa + labs(caption = caption), panel_a, "fig_c_risk_factors_a", out_dir(FALSE))
  save_figure(pb + labs(caption = caption), panel_b, "fig_c_risk_factors_b", out_dir(FALSE))
}

write_csv(panel_b |> mutate(across(starts_with("pct"), ~ round(.x, 1))),
          file.path(path_out_pub, "tables", "fig_c_attributable_shares.csv"), na = "")
message("Saved outputs/public/tables/fig_c_attributable_shares.csv")
