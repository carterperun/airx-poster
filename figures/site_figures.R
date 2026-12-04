# site_figures.R: extra ggplot figures for the AirX poster site.
# Run from the root of the AirX repo (github.com/rpn26/AirX, branch main):
#   Rscript /path/to/site_figures.R <output folder>
# It sources prelim_analysis.R unchanged (same data, same rush-hour rules, same I-MR limits)
# and reads output/final/table_financial_respiratory.csv from final_analysis.R.
suppressMessages(source("prelim_analysis.R"))
library(scales)
out = commandArgs(TRUE)[1]
red = "#B31B1B"; grey = "grey55"
theme_poster = theme_minimal(base_size = 15) +
  theme(panel.grid.minor = element_blank(), plot.title = element_blank(),
        legend.position = "top", legend.title = element_blank())
lab_monitor = function(d) d %>% mutate(label = paste0(monitor, " (", borough, ")"))
by_mean = function(d) d %>% mutate(label = reorder(label, -ave(pm, monitor)))

# ---- Fig 3: daily rush-hour PM2.5 per monitor over the window ----
d3 = lab_monitor(pm_daily) %>% mutate(is_mid = monitor == "Midtown-DOT")
f3 = ggplot(d3, aes(date, pm, group = monitor)) +
  geom_hline(yintercept = threshold, linetype = "dashed") +
  geom_line(data = filter(d3, !is_mid), colour = grey, linewidth = 0.5, alpha = 0.8) +
  geom_line(data = filter(d3, is_mid), colour = red, linewidth = 1.1) +
  annotate("text", x = max(d3$date), y = threshold, label = "EPA 9", vjust = 1.4, hjust = 1, size = 4.2) +
  labs(x = NULL, y = expression(PM[2.5]~(mu*g/m^3)*", rush-hour mean")) +
  scale_x_date(date_breaks = "2 weeks", date_labels = "%b %d") + theme_poster
ggsave(file.path(out, "fig3_daily_pm.png"), f3, width = 9, height = 3.6, dpi = 200, bg = "white")

# ---- Fig 4: I charts per monitor (limits from the I-MR table in prelim_analysis.R) ----
lim = table_pm %>% select(monitor, mean_pm, ucl)
d4 = lab_monitor(pm_daily) %>% by_mean() %>% left_join(lim, by = "monitor") %>% mutate(out = pm > ucl)
f4 = ggplot(d4, aes(date, pm)) +
  geom_line(colour = grey, linewidth = 0.4) +
  geom_hline(aes(yintercept = mean_pm), colour = "grey30", linewidth = 0.4) +
  geom_hline(aes(yintercept = ucl), colour = red, linetype = "dashed", linewidth = 0.5) +
  geom_point(aes(colour = out), size = 1.4) +
  scale_colour_manual(values = c(`FALSE` = "grey40", `TRUE` = red),
                      labels = c("Within limits", "Above UCL")) +
  facet_wrap(~ label, nrow = 1) +
  labs(x = NULL, y = expression(PM[2.5]~(mu*g/m^3))) +
  scale_x_date(date_breaks = "1 month", date_labels = "%b") + theme_poster
ggsave(file.path(out, "fig4_ichart.png"), f4, width = 12, height = 3.4, dpi = 200, bg = "white")
above = d4 %>% filter(out)
cat("Points above UCL:", nrow(above), "on", n_distinct(above$date), "dates:",
    paste(sort(unique(format(above$date, "%b %d"))), collapse = ", "), "\n")

# ---- Fig 5: respiratory ER cost, Scenario A vs B, base cost ($1,079) ----
fin = read_csv("output/final/table_financial_respiratory.csv", show_col_types = FALSE) %>%
  filter(cost_case == "base ($1,079)", quantity %in% c("cost_a", "cost_b", "savings")) %>%
  mutate(what = factor(quantity, levels = c("cost_a", "cost_b", "savings"),
                       labels = c("Scenario A\n(as observed)", "Scenario B\n(Midtown -15%)", "Savings\n(A - B)")))
f5 = ggplot(fin, aes(what, point, fill = quantity == "savings")) +
  geom_col(width = 0.6) +
  geom_errorbar(aes(ymin = lower, ymax = upper), width = 0.18) +
  geom_label(aes(y = upper, label = ifelse(point >= 1e6, dollar(point, scale = 1e-6, suffix = "M", accuracy = 0.01),
                                       dollar(point, scale = 1e-3, suffix = "K", accuracy = 1))),
             fill = "white", label.size = 0, size = 5, fontface = "bold", vjust = -0.3) +
  scale_fill_manual(values = c(`FALSE` = grey, `TRUE` = red), guide = "none") +
  scale_y_continuous(labels = dollar_format(scale = 1e-6, suffix = "M", accuracy = 0.5),
                     expand = expansion(mult = c(0, 0.14))) +
  labs(x = NULL, y = "ER cost, 60 weekdays") + theme_poster +
  theme(plot.margin = margin(10, 10, 6, 6))
ggsave(file.path(out, "fig5_cost.png"), f5, width = 6.5, height = 3.6, dpi = 200, bg = "white")
print(fin %>% select(quantity, point, lower, upper))
