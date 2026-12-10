# ---- Wheat vs Mowhawk yield by sowing window, fixed 15 mm (slide chart) ----
library(readxl)
library(dplyr)
library(ggplot2)


# ---- Paths (NEW) ----
yield_file <- "A:/work/RiskWise/early_sowing/Tool/sowing_planner_v1/EP_yld_long_format_weekly.xlsx"
out_dir    <- "A:/work/RiskWise/early_sowing/Tool/Jackie_working/For EP_ws_model_runs_etc_v2Dec/charts_v2"

wm <- read_excel(yield_file) %>%
  filter(sowing_rule == "Fixed 15 mm",
         crop %in% c("Wheat", "Mowhawk")) %>%
  mutate(date        = as.Date(sowing_window),
         frost_zone  = factor(frost_zone, levels = c("Green", "Amber", "Red")),
         decile_band = factor(decile_band, levels = c("D1-3", "D4-6", "D7-9")))

stopifnot(nrow(wm) == 2 * 3 * 3 * 17)       # 2 crops x 3 deciles x 3 zones x 17 windows = 306

p_wm <- ggplot(wm, aes(date, yield_t_per_ha, colour = crop)) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 1.8) +
  facet_grid(frost_zone ~ decile_band) +
  scale_colour_manual(values = c("Wheat" = "#3B8FE0", "Mowhawk" = "#0B2A3F"), name = "Crop") +
  scale_x_date(breaks = sort(unique(wm$date))[c(TRUE, FALSE)], date_labels = "%d %b") +
  labs(x = "Sowing window start", y = "Yield (t/ha)") +
  theme_minimal(base_size = 14) +
  theme(legend.position = "bottom",
        strip.text = element_text(face = "bold"),
        axis.text.x = element_text(angle = 45, hjust = 1),
        panel.grid.minor = element_blank())
p_wm

ggsave(file.path(out_dir, "wheat_vs_mowhawk_by_zone_decile.png"),
       p_wm, width = 11, height = 7.5, dpi = 200)
