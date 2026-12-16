# ---- Slide plot: yield by emergence date (input) next to yield by sowing date (output) ----
library(tidyverse)

data_dir <- "A:/work/RiskWise/early_sowing/Tool/Jackie_working/yield inputs proposed workflow"  # use the folder your slide 3 code reads from
season_pick <- "D4-6"     # NEW: change to "D1-3" or "D4-6" "D7-9" for the other two slides

crop_key <- tribble(
  ~cultivar, ~crop,     ~label,
  "Bigfoot", "Barley",  "Barley (Bigfoot)",
  "Shotgun", "Wheat",   "Wheat (Shotgun)",
  "Mowhawk", "Mowhawk", "Mowhawk wheat",
  "Canola",  "Canola",  "Canola",
  "Lentils", "Lentils", "Lentils"
)

# Left panel: the input curves (Kenton's revised cereals, Ed's non-cereals)
emerg <- read_csv(file.path(data_dir, "Yield_by_emergence_date_extended_all_crops.csv"),
                  show_col_types = FALSE) %>%
  filter(crop_or_cultivar %in% crop_key$cultivar, season_type == season_pick) %>%
  transmute(cultivar = crop_or_cultivar, date = as.Date(emergence_date),
            yield = yield_t_ha, panel = "Input: yield by emergence date") %>%
  left_join(crop_key, by = "cultivar")

# Right panel: the output, average of the 9 years of this season type, Light soil, 1 Apr to 15 Jun
sow <- read_csv(file.path(data_dir, "Yield_lookup_table_Light_soil.csv"),
                show_col_types = FALSE) %>%
  filter(zone == "Green", year_season_type == season_pick, crop %in% crop_key$crop) %>%
  mutate(md = format(as.Date(sow_date), "%m-%d")) %>%
  filter(md >= "04-01", md <= "06-15") %>%
  group_by(crop, md) %>%
  summarise(yield = mean(yield_t_ha, na.rm = TRUE), .groups = "drop") %>%
  mutate(date = as.Date(paste0("2026-", md)),
         panel = "Output: yield by sowing date (Light soil)") %>%
  left_join(crop_key, by = "crop")

plot_df <- bind_rows(select(emerg, label, date, yield, panel),
                     select(sow,   label, date, yield, panel)) %>%
  mutate(label = factor(label, levels = crop_key$label),
         panel = factor(panel, levels = c("Input: yield by emergence date",
                                          "Output: yield by sowing date (Light soil)")))

cols <- c("Barley (Bigfoot)" = "#1b6e2d", "Wheat (Shotgun)" = "#1f3a52",
          "Mowhawk wheat" = "#4a90d9", "Canola" = "#c77d0a", "Lentils" = "#7b4fb0")
lts  <- c("Barley (Bigfoot)" = "solid", "Wheat (Shotgun)" = "solid",
          "Mowhawk wheat" = "solid", "Canola" = "dashed", "Lentils" = "dashed")

p <- ggplot(plot_df, aes(date, yield, colour = label, linetype = label)) +
  geom_line(linewidth = 1) +
  facet_wrap(~panel, scales = "free_x") +
  scale_colour_manual(values = cols) +
  scale_linetype_manual(values = lts) +
  scale_x_date(date_breaks = "1 month", date_labels = "%b") +
  scale_y_continuous(limits = c(0, 6)) +   # NEW: same y scale on every slide
  labs(title = paste0("Yield by emergence date and by sowing date, Green zone, ", season_pick),
       x = NULL, y = "Yield (t/ha)", colour = NULL, linetype = NULL,
       caption = paste0("Cereals: Kenton's revised yields, no uplift. Non-cereals: Ed's seed data, no frost. ",
                        "Beans and lupins equal canola; peas equal lentils.\n",
                        "Sowing panel: average of the 9 ", season_pick,
                        " years, Light soil, sowing program 1 Apr to 15 Jun.")) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top", plot.caption = element_text(hjust = 0),
        strip.text = element_text(face = "bold"))

p
ggsave(file.path(data_dir, paste0("Slide_yield_emergence_vs_sowing_", season_pick, ".png")),
       p, width = 11, height = 4.8, dpi = 200)

# Quick check: expect 31 points per crop on the left and 76 per crop on the right
plot_df %>% count(panel, label)
