library(readxl)
library(dplyr)

yld <- read_excel(yield_file)

names(yld)
yld %>% distinct(crop) %>% print()
yld %>% distinct(sowing_rule) %>% print()
head(yld, 3)


# ---- Yield input charts for the slide (weekly model) ----
library(readxl)
library(dplyr)
library(ggplot2)

yld <- read_excel(yield_file) %>%
  filter(sowing_rule == "Fixed 15 mm") %>%
  mutate(date = as.Date(sowing_window))

crops_show <- c("Mowhawk", "Wheat", "Barley", "Canola", "Lentils", "Beans")  # NEW

yld <- yld %>%
  mutate(crop = factor(crop, levels = crops_show)) %>%
  filter(!is.na(crop))

decile_cols <- c("D1-3" = "#1F5A99", "D4-6" = "#E8761E", "D7-9" = "#1B6B2F")

for (z in unique(yld$frost_zone)) {                                   # NEW one chart per frost zone
  p <- yld %>%
    filter(frost_zone == z) %>%
    ggplot(aes(date, yield_t_per_ha, colour = decile_band)) +
    geom_line(linewidth = 1) +
    geom_point(size = 1.5) +
    facet_wrap(~ crop, ncol = 2) +
    scale_colour_manual(values = decile_cols, name = NULL) +
    scale_x_date(breaks = sort(unique(yld$date))[c(TRUE, FALSE)],   # NEW every second window start
                 date_labels = "%d %b") +
    labs(x = "Sowing window start", y = "Yield (t/ha)",
         title = paste("Expected yield by sowing date -", z, "frost zone, fixed 15 mm rule")) +   # NEW
    theme_minimal(base_size = 12) +
    theme(legend.position = "bottom",
          axis.text.x = element_text(angle = 45, hjust = 1))
  ggsave(file.path(out_dir, paste0("yield_inputs_", z, ".png")),
         p, width = 10, height = 8, dpi = 200)
}
