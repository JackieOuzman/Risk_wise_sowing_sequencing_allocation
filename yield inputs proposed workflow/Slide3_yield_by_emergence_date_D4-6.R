library(tidyverse)
out_dir <- "A:/work/RiskWise/early_sowing/Tool/Jackie_working/yield inputs proposed workflow"
curves <- read_csv(file.path(out_dir, "Yield_by_emergence_date_extended_all_crops.csv"), show_col_types = FALSE)
cn <- names(curves); cn
curves <- curves %>%
  rename(crop        = all_of(cn[str_detect(cn, "crop")][1]),
         season_type = all_of(cn[str_detect(cn, "season")][1]),
         emerg_date  = all_of(cn[str_detect(cn, "date")][1]),
         yield       = all_of(cn[str_detect(cn, "yield")][1]),
         point_type  = all_of(cn[str_detect(cn, "point")][1]))

crops_show <- c("Bigfoot", "Shotgun", "Mowhawk", "Canola", "Lentils")
cols  <- c(Bigfoot = "#1b6e2a", Shotgun = "#1f4e9c", Mowhawk = "#5aa0e6",
           Canola = "#c77c00", Lentils = "#7b4fb3")
d <- curves %>% filter(season_type == "D4-6", crop %in% crops_show) %>%
  mutate(crop = factor(crop, levels = crops_show),
         emerg_date = as.Date(emerg_date))

p_slide3 <- ggplot(d, aes(emerg_date, yield, colour = crop)) +
  annotate("rect", xmin = as.Date("2026-04-14"), xmax = as.Date("2026-06-30"),   # NEW
           ymin = -Inf, ymax = Inf, fill = "#2e7d32", alpha = 0.10) +           # NEW
  annotate("text", x = as.Date("2026-05-22"), y = -Inf, vjust = -0.6, size = 3.2,   # NEW
           colour = "#1b5e20", fontface = "bold",                                    # NEW
           label = "Used by the sowing program (emergence 14 Apr to 30 Jun)") +      # NEW
  geom_vline(xintercept = as.Date(c("2026-04-06", "2026-06-20", "2026-07-17")),   # NEW
             colour = "grey55", linetype = "dashed") +                          # NEW
  annotate("text", x = as.Date("2026-06-20"), y = Inf, label = "Kenton table ends 20 Jun",   # NEW
           angle = 90, vjust = -0.4, hjust = 1.1, size = 3, colour = "grey40") +             # NEW
  annotate("text", x = as.Date("2026-07-17"), y = Inf, label = "Ed table ends 17 Jul",       # NEW
           angle = 90, vjust = -0.4, hjust = 1.1, size = 3, colour = "grey40") +             # NEW
  geom_line(aes(linetype = crop %in% c("Canola", "Lentils")), linewidth = 0.9) +
  geom_point(data = filter(d, point_type != "extended"), size = 2) +
  geom_point(data = filter(d, point_type == "extended"), size = 1.2, shape = 1) +
  scale_colour_manual(values = cols, name = NULL) +
  scale_linetype_manual(values = c("solid", "dashed"), guide = "none") +
  scale_x_date(date_breaks = "1 month", date_labels = "%b") +
  labs(title = "Yield by emergence date, Green zone (no frost), D4-6",   # NEW
       subtitle = "Filled dots = source table. Open dots = our extension.\nCereals: Kenton's revised table. Canola, lentils: Ed.",
       caption = "Beans and lupins have the same yields as canola. Peas have the same yields as lentils.",   # NEW
       x = "Emergence date", y = "Yield (t/ha)") +
  theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(), legend.position = "top")
p_slide3
ggsave(file.path(out_dir, "Slide3_yield_by_emergence_date_D4-6.png"), p_slide3,
       width = 16, height = 10, units = "cm", dpi = 300)
