# ---- Slide plot: yield by sowing date for each season type (Green zone, Light soil) ----
library(tidyverse)

data_dir <- "A:/work/RiskWise/early_sowing/Tool/Jackie_working/yield inputs proposed workflow"  # same folder as before

crop_key <- tribble(
  ~crop,     ~label,
  "Barley",  "Barley (Bigfoot)",
  "Wheat",   "Wheat (Shotgun)",
  "Mowhawk", "Mowhawk wheat",
  "Canola",  "Canola",
  "Lentils", "Lentils"
)

zone_pick <- "Red"     # NEW: "Green", "Amber" or "Red"
zone_file <- if (zone_pick == "Green") "Yield_lookup_table_Light_soil.csv" else
  paste0("Yield_lookup_table_Light_soil_", zone_pick, ".csv")   # NEW

sow <- read_csv(file.path(data_dir, zone_file), show_col_types = FALSE) %>%
  filter(zone == zone_pick, crop %in% crop_key$crop) %>%        # NEW
  mutate(md = format(as.Date(sow_date), "%m-%d")) %>%
  filter(md >= "04-01", md <= "06-15") %>%
  group_by(crop, year_season_type, md) %>%
  summarise(yield = mean(yield_t_ha, na.rm = TRUE), .groups = "drop") %>%
  mutate(date = as.Date(paste0("2026-", md))) %>%
  left_join(crop_key, by = "crop") %>%
  mutate(label = factor(label, levels = crop_key$label))

p <- ggplot(sow, aes(date, yield, colour = year_season_type)) +
  geom_line(linewidth = 1) +
  facet_wrap(~label, nrow = 1) +                        # NEW: one row of 5 panels
  scale_colour_manual(values = c("D1-3" = "#9ecae1", "D4-6" = "#4292c6", "D7-9" = "#08519c")) +
  scale_x_date(date_breaks = "1 month", date_labels = "%b") +
  scale_y_continuous(limits = c(0, 6)) +   # NEW: same y scale for Green, Amber and Red
  labs(title = paste0("Yield by sowing date for each season type, ", zone_pick, " zone, Light soil"),
       x = NULL, y = "Yield (t/ha)", colour = "Season type",
       caption = "Average of the 9 years of each season type, sowing program 1 Apr to 15 Jun.") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top",
        strip.text = element_text(face = "bold"), plot.caption = element_text(hjust = 0))

p
ggsave(file.path(data_dir, paste0("Slide_shape_by_season_type_", zone_pick, ".png")), p, width = 12, height = 4, dpi = 200)

# Quick check: 5 panels, 3 lines each, 76 points per line (should print 15 rows of 76)
sow %>% count(label, year_season_type)
