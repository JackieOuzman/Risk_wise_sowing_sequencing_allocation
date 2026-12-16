# ---- Slide plot: Ed's zone ratios, simplified (Amber line = amber, Red line = red) ----
# ---- Slide plot: Ed's zone ratios, simplified, cut at 30 Jun, one row per season type ----
library(tidyverse)

data_dir <- "A:/work/RiskWise/early_sowing/Tool/Jackie_working/yield inputs proposed workflow"  # same folder as before

ratios <- read_csv(file.path(data_dir, "Zone_ratios_from_Ed.csv"), show_col_types = FALSE) %>%
  filter(crop %in% c("Barley", "Wheat", "Mowhawk", "Canola", "Beans", "Lentils")) %>%   # Lupins = Beans, Peas = Lentils
  mutate(date = as.Date(ed_date),
         crop = factor(crop, levels = c("Barley", "Wheat", "Mowhawk", "Canola", "Beans", "Lentils"))) %>%
  filter(date <= as.Date("2026-06-30")) %>%                                              # NEW: cut at 30 Jun
  select(crop, season_type, date, `Amber / Green` = amber_green, `Red / Green` = red_green) %>%
  pivot_longer(c(`Amber / Green`, `Red / Green`), names_to = "ratio", values_to = "value")

p <- ggplot(ratios, aes(date, value, colour = ratio, group = ratio)) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 1.3) +
  facet_grid(season_type ~ crop) +                                                       # NEW: rows = season type, columns = crop
  scale_colour_manual(values = c("Amber / Green" = "#f0a30a", "Red / Green" = "#c62828"), name = NULL) +
  scale_x_date(date_breaks = "1 month", date_labels = "%b") +
  scale_y_continuous(limits = c(0.2, 1)) +
  labs(title = "Zone ratios from Ed's seed data (after the cap), emergence 8 Apr to 27 Jun",
       x = "Emergence date", y = "Ratio to Green",
       caption = "Lupins have the same ratios as Beans, and Peas the same as Lentils. The program reads emergence up to 30 Jun.") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top", strip.text = element_text(face = "bold"),
        plot.caption = element_text(hjust = 0))

p
ggsave(file.path(data_dir, "Slide_zone_ratios_simple.png"), p, width = 12, height = 6, dpi = 200)

# Quick check: 18 panels (3 rows x 6 columns), 9 dates per line, last date 27 Jun
ratios %>% filter(crop == "Wheat", season_type == "D4-6") %>% count(ratio)
max(ratios$date)