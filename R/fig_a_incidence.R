# fig_a_incidence.R
# SA figure F-a (section 5): notified TB vs estimated incidence, Kiribati.
#   - WHO estimates, 2026 report (headline, D-012) and 2025 report, with 95% UI
#   - GBD 2023 estimates with 95% UI
#   - Notified new and relapse cases (c_newinc, as reported to WHO)
#   - PEARL active case finding period shaded
# Public data only, so outputs go to outputs/public/ (committed).
#
# Rates per 100,000. Notification rate uses the WHO 2026 population.

source(here::here("R", "00_setup.R"))

year_min <- 2000

est <- bind_rows(
  who_estimates(),
  who_estimates_2025round(),
  gbd_incidence()
) |>
  filter(year >= year_min) |>
  select(source, year, inc_100k, inc_100k_lo, inc_100k_hi, inc_num, inc_num_lo, inc_num_hi)

pop <- who_estimates() |> select(year, pop)
notif <- who_notified() |>
  left_join(pop, by = "year") |>
  filter(year >= year_min, !is.na(c_newinc)) |>
  transmute(source = "Notified (new and relapse)", year,
            inc_100k = c_newinc / pop * 1e5, inc_num = c_newinc)

fig_data <- bind_rows(est, notif) |>
  mutate(source = factor(source, levels = c(
    "Notified (new and relapse)",
    sprintf("WHO %d report", who_report_year),
    "WHO 2025 report",
    "GBD 2023"
  )))

cols <- setNames(
  c(pal[["notified"]], pal[["who_2026"]], pal[["who_2025"]], pal[["gbd"]]),
  levels(fig_data$source)
)
ltys <- setNames(c("solid", "solid", "22", "solid"), levels(fig_data$source))

y_max <- max(fig_data$inc_100k_hi, fig_data$inc_100k, na.rm = TRUE) * 1.05
bands <- filter(fig_data, !is.na(inc_100k_lo))

p <- ggplot(fig_data, aes(year, inc_100k, colour = source, fill = source)) +
  annotate("rect",
           xmin = acf_period[["start"]] - 0.5, xmax = acf_period[["end"]] + 0.5,
           ymin = -Inf, ymax = Inf, fill = "grey85", alpha = 0.6) +
  annotate("text", x = acf_period[["start"]] - 0.4, y = y_max, label = acf_label,
           hjust = 1, vjust = 1, size = 2.8, colour = "grey30") +
  geom_ribbon(data = bands, aes(ymin = inc_100k_lo, ymax = inc_100k_hi),
              alpha = 0.15, colour = NA) +
  geom_line(aes(linetype = source), linewidth = 0.7) +
  geom_point(data = filter(fig_data, source == "Notified (new and relapse)"),
             size = 1.4) +
  scale_colour_manual(values = cols) +
  scale_fill_manual(values = cols) +
  scale_linetype_manual(values = ltys) +
  scale_x_continuous(breaks = seq(year_min, 2025, 5), expand = expansion(add = 0.5)) +
  scale_y_continuous(limits = c(0, y_max), labels = scales::label_comma(),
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
  theme(legend.key.width = unit(1.2, "cm"), legend.margin = margin(0, 0, 0, 0)) +
  guides(colour = guide_legend(nrow = 1), fill = "none", linetype = guide_legend(nrow = 1))

save_figure(p, fig_data, "fig_a_incidence_notified_vs_estimates", out_dir(uses_register = FALSE),
            width = 17, height = 11)

# Companion table: key years, for the text
key_years <- c(2015, 2019, 2022, 2023, 2024, 2025)
tab <- fig_data |>
  filter(year %in% key_years) |>
  mutate(
    rate = if_else(is.na(inc_100k_lo), sprintf("%.0f", inc_100k),
                   sprintf("%.0f (%.0f-%.0f)", inc_100k, inc_100k_lo, inc_100k_hi)),
    number = if_else(is.na(inc_num_lo), sprintf("%.0f", inc_num),
                     sprintf("%.0f (%.0f-%.0f)", inc_num, inc_num_lo, inc_num_hi))
  ) |>
  select(source, year, rate, number) |>
  arrange(year, source)
write_csv(tab, file.path(path_out_pub, "tables", "fig_a_key_years.csv"))
message("Saved outputs/public/tables/fig_a_key_years.csv")
