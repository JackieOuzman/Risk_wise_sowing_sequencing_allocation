# =============================================================================
# 2016 worked example: yield potential curves by emergence date and by sowing date
# Wheat (Shotgun), Green zone, D4-6, fixed 15 mm   (square plots for side-by-side slides)
# =============================================================================
library(tidyverse)
library(readxl)

# ---- 1. Settings ----
in_dir     <- "A:/work/RiskWise/early_sowing/Tool/Jackie_working/yield inputs proposed workflow"
dummy_file <- file.path(in_dir, "EP_yld_long_format_weekly_2016_DUMMY.xlsx")
curve_file <- file.path(in_dir, "Yield_by_emergence_date_extended_all_crops.csv")    # script 02b, Green zone
out_dir    <- "A:/work/RiskWise/early_sowing/Tool/Jackie_working/For EP_ws_model_runs_etc_v2Dec/charts_v2"

plot_w <- 7; plot_h <- 7      # NEW: square plots

to2026 <- function(d) as.Date(paste0("2026-", format(as.Date(d), "%m-%d")))   # put 2016 dates on the 2026 calendar

# ---- 2. Read the data ----
curve <- read_csv(curve_file, show_col_types = FALSE) %>%
  filter(crop_or_cultivar == "Shotgun", season_type == "D4-6") %>%
  mutate(emergence_date = as.Date(emergence_date))

daily <- read_excel(dummy_file, sheet = "2016 daily wheat") %>%
  mutate(sow_plot  = to2026(sow_date),
         emerge_plot = to2026(emergence_date))

weekly <- read_excel(dummy_file, sheet = "Yield data long format") %>%
  filter(crop == "Wheat", frost_zone == "Green", decile_band == "D4-6", sowing_rule == "Fixed 15 mm") %>%
  mutate(from = as.Date(sowing_window), to = from + 6)

stopifnot(nrow(curve) == 35, nrow(daily) == 123, nrow(weekly) == 17)

line_col <- "#1F3A4D"; mark_col <- "#D85A30"
base_theme <- theme_minimal(base_size = 14) +                                          # NEW: smaller text
  theme(panel.grid.minor = element_blank(), axis.line = element_line(colour = "grey40"),
        plot.title = element_text(size = 14, face = "bold"),                           # NEW
        plot.subtitle = element_text(size = 11),                                       # NEW
        plot.title.position = "plot")                                                  # NEW

# ---- 3. Plot 1: yield potential curve by emergence date, with the 2016 emergence dates ----
emerge_pts <- daily %>% distinct(emerge_plot, yield_used_t_per_ha)

p_emerge <- ggplot(curve, aes(emergence_date, yield_t_ha)) +
  annotate("rect", xmin = as.Date("2026-03-20"), xmax = as.Date("2026-06-10"),
           ymin = 0, ymax = Inf, fill = "#E1F5EE") +
  geom_line(colour = line_col, linewidth = 1.3) +
  geom_point(aes(shape = point_type), colour = line_col, size = 3, fill = "white") +
  scale_shape_manual(values = c(table = 16, extended = 21), guide = "none") +
  geom_point(data = emerge_pts, aes(emerge_plot, yield_used_t_per_ha), colour = mark_col, size = 5) +
  scale_x_date(date_breaks = "1 month", date_labels = "%b") +
  labs(title = "Yield potential by emergence date\nWheat, D4-6, Green zone",           # NEW
       subtitle = "Curve = yield table\nOrange = 2016 emergence dates",                # NEW
       x = "Emergence date", y = "Yield potential (t/ha)") +
  base_theme

# ---- 4. Plot 2: yield potential by sowing date, 2016, each sowing day ----
p_sow <- ggplot(daily, aes(sow_plot, yield_used_t_per_ha)) +
  geom_line(colour = line_col, linewidth = 1.3) +
  scale_x_date(date_breaks = "1 month", date_labels = "%b") +
  scale_y_continuous(limits = c(1.5, 4)) +
  labs(title = "Yield potential by sowing date, 2016\nWheat, D4-6, Green zone, fixed 15 mm",   # NEW
       subtitle = "Each sowing day, 1 Mar to 1 Jul",                                         # NEW
       x = "Sowing date", y = "Yield potential (t/ha)") +
  base_theme

# ---- 4b. Plot 3: the same year as weekly averages (what goes in the optimiser file) ----
p_week <- ggplot(weekly) +
  geom_segment(aes(x = from, xend = to, y = yield_t_per_ha, yend = yield_t_per_ha),
               colour = mark_col, linewidth = 2.5) +
  scale_x_date(date_breaks = "1 month", date_labels = "%b") +
  scale_y_continuous(limits = c(1.5, 4)) +
  labs(title = "Weekly average yield potential, 2016\nWheat, D4-6, Green zone, fixed 15 mm",   # NEW
       subtitle = "Average of the 7 sowing days in each week",                              # NEW
       x = "Sowing week", y = "Yield potential (t/ha)") +
  base_theme

p_emerge
p_sow
p_week

# ---- 5. Save ----
ggsave(file.path(out_dir, "plot_2016_wheat_yield_by_emergence_date.png"), p_emerge, width = plot_w, height = plot_h, dpi = 200)   # NEW
ggsave(file.path(out_dir, "plot_2016_wheat_yield_by_sowing_date.png"),    p_sow,    width = plot_w, height = plot_h, dpi = 200)   # NEW
ggsave(file.path(out_dir, "plot_2016_wheat_yield_weekly_average.png"),    p_week,   width = plot_w, height = plot_h, dpi = 200)   # NEW



# =============================================================================
# 6. Plot 4: weekly average over all D4-6 years (the real optimiser values)   # NEW SECTION, added at the end
# =============================================================================
weekly_file <- file.path(in_dir, "EP_yld_long_format_weekly.xlsx")     # CHANGE if the real weekly file is saved elsewhere

weekly_all <- read_excel(weekly_file, sheet = "Yield data long format") %>%
  filter(crop == "Wheat", frost_zone == "Green", decile_band == "D4-6", sowing_rule == "Fixed 15 mm") %>%
  mutate(from = as.Date(sowing_window), to = from + 6)
stopifnot(nrow(weekly_all) == 17)

d46_years <- c(1998, 1999, 2002, 2008, 2010, 2016, 2020, 2021, 2025)   # the 9 D4-6 years in the water supply file

p_week_all <- ggplot(weekly_all) +
  geom_segment(aes(x = from, xend = to, y = yield_t_per_ha, yend = yield_t_per_ha),
               colour = "#1D9E75", linewidth = 2.5) +
  scale_x_date(date_breaks = "1 month", date_labels = "%b") +
  scale_y_continuous(limits = c(1.5, 4)) +
  labs(title = "Weekly average yield potential, D4-6\nWheat, Green zone, fixed 15 mm",
       subtitle = "Average of the 7 sowing days in each week, then the years",
       caption = paste0("Years used (9, D4-6 by water supply, Lock): ",
                        paste(d46_years, collapse = ", "), ".\n1997 to 2025 seasons, D10 years (2009, 2022) left out."),
       x = "Sowing week", y = "Yield potential (t/ha)") +
  base_theme +
  theme(plot.caption = element_text(size = 9, hjust = 0, colour = "grey30"))

p_week_all
ggsave(file.path(out_dir, "plot_wheat_D4-6_yield_weekly_average_all_years.png"),
       p_week_all, width = plot_w, height = plot_h, dpi = 200)
