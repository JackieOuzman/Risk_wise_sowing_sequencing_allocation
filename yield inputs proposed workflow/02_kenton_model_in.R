# =============================================================================
# Sowing optimiser: yield inputs, no-frost stage
# Script 02: Yield by emergence date, cereals (Kenton) and non-cereals (Ed),
#            read from their files and combined in one traceable table
# Author: Jackie Ouzman        Started: 2026-10-23     Updated: 2026-12-15
#
# PURPOSE
#   1. Read Kenton's revised cereal yields (15 Dec 2026, no uplift), sheet "For Jackie".
#   2. Read Ed's no-frost non-cereal yields (seed data tab, columns E-G).
#   3. Combine both into one table indexed by EMERGENCE DATE and save it.
#   The old workbook model rebuilt in R is kept in 02_archive_kenton_model_rebuilt_in_R.R
#
# DATE TERMS
#   Sowing date      the day the seed goes in the ground (our choice)
#   Germination date first date on or after sowing when the 5-day rain total reaches
#                    the germination trigger (script 05)
#   Emergence date   germination date + 120 degree-days
#   Both yield sources are indexed by emergence date, NOT the sowing date.
#   Ed's file labels this column "sowing date" [to confirm with Ed].
#   Kenton's sheet says emergence in the title and sowing in the notes [to confirm with Kenton].
# =============================================================================

library(tidyverse)
library(readxl)

# ---- 0. Settings ------------------------------------------------------------
root    <- "A:/work/RiskWise/early_sowing/Tool"      # NEW: change the drive here only
ed_path <- file.path(root, "From Therese", "Eds base model_DrysowingNieldsHome26baseprogramplayall deciles.xls")
out_dir <- file.path(root, "Jackie_working", "yield inputs proposed workflow")

kenton_path  <- file.path(out_dir, "Revsied KP cereal yld Discussion Ed and Jackie Yields_.xlsx")
kenton_sheet <- "For Jackie"
kenton_label <- "Kenton revised cereal yields, 15 Dec 2026 (no uplift)"

# month-day text ("04-10") -> real date; 2026 is only a placeholder year
md_to_date <- function(md) as.Date(paste0("2026-", md))

date_type_label <- "emergence date (crop establishment event, NOT the sowing date)"

# ---- 1. Read Kenton's revised cereal yields ------------------------------------
# find the header row ("Decile"), then read the table under it
first_col <- read_excel(kenton_path, sheet = kenton_sheet, col_names = FALSE, col_types = "text")[[1]]
hdr_row   <- which(first_col == "Decile")[1]

kenton_tables <- read_excel(kenton_path, sheet = kenton_sheet, skip = hdr_row - 1) %>%
  select(season_type = Decile, emergence_date = `Emergence date`, crop = Crop, yield = yield) %>%
  filter(!is.na(yield), yield > 0) %>%          # drops the 0 rows at 30 Jun and 10 Jul (added by us, not Kenton)
  mutate(cultivar = str_remove(crop, " barley$"),                 # "Bigfoot barley" -> "Bigfoot"
         md       = format(as.Date(emergence_date), "%m-%d"),
         yp_input = NA_real_) %>%               # kept as an empty column so scripts 02b, 02d and 06 still find it
  select(season_type, yp_input, md, cultivar, yield)

kenton_tables %>% count(cultivar, season_type)                    # 9 rows, 8 dates each
kenton_tables %>%
  pivot_wider(names_from = cultivar, values_from = yield) %>%
  print(n = Inf)
# =============================================================================
# PART B: ED'S NON-CEREALS (seed data tab, columns E-G, no frost)
# =============================================================================

# ---- 8. Read Ed's file -------------------------------------------------------
ed_crops <- c("Canola", "Lentils", "Beans", "Lupins", "Peas")   # wheat and barley come from Kenton

raw <- read_excel(ed_path, sheet = "seed data", col_names = FALSE)

# "8th April" -> "04-08"
parse_md <- function(x) {
  day   <- as.integer(str_extract(x, "^[0-9]+"))
  month <- match(str_extract(x, "[A-Za-z]+$"), month.name)
  sprintf("%02d-%02d", month, day)
}

# one crop block: date (col A), probability (col C), no-frost yields (cols E-G)
get_block <- function(crop) {
  start <- which(raw[[1]] == crop)[1]
  slice(raw, (start + 1):min(start + 30, nrow(raw))) %>%
    select(1, 3, 5, 6, 7) %>%
    set_names(c("date_label", "prob", "D1-3", "D4-6", "D7-9")) %>%
    filter(str_detect(date_label, "^[0-9]+(st|nd|rd|th) [A-Za-z]+$")) %>%
    mutate(crop = crop, across(c(prob, `D1-3`, `D4-6`, `D7-9`), as.numeric))
}

ed_blocks <- map_dfr(ed_crops, get_block) %>%
  mutate(md = parse_md(date_label))

# checks
ed_blocks %>% group_by(crop) %>% summarise(n_dates = n(), prob_sum = sum(prob))   # 11 dates, prob 1.00
ed_blocks %>% filter(md == "04-08")   # Canola 1.7/2.2/2.8, Lentils 1.12/1.6/2.0

ed_yields <- ed_blocks %>%
  select(crop, md, `D1-3`, `D4-6`, `D7-9`) %>%
  pivot_longer(c(`D1-3`, `D4-6`, `D7-9`), names_to = "season_type", values_to = "yield_no_frost")

# which crops share exactly the same curve? (expect Canola = Beans = Lupins; Lentils = Peas)
ed_yields %>%
  group_by(crop) %>%
  summarise(curve = paste(round(yield_no_frost, 3), collapse = ","), .groups = "drop") %>%
  group_by(curve) %>%
  summarise(crops = paste(crop, collapse = " = "), .groups = "drop") %>%
  pull(crops)


# =============================================================================
# PART C: COMBINE, THEN SAVE
# =============================================================================

# ---- 9. One table: Kenton + Ed, by emergence date ----------------------------
kenton_est <- kenton_tables %>%
  transmute(source = kenton_label,   # NEW
            crop_or_cultivar = cultivar, season_type, yp_input, md,
            yield_t_ha = yield, frost = "no frost",
            date_note = "Kenton's sheet title says emergence date; notes say sowing date [to confirm]")

ed_est <- ed_yields %>%
  transmute(source = "Ed seed data tab, cols E-G",
            crop_or_cultivar = crop, season_type, yp_input = NA_real_, md,
            yield_t_ha = yield_no_frost, frost = "no frost",
            date_note = "labelled sowing date in Ed's file; treated as emergence date [to confirm]")

establishment_yields <- bind_rows(kenton_est, ed_est) %>%
  mutate(emergence_date = md_to_date(md),
         date_type      = date_type_label) %>%
  select(source, crop_or_cultivar, season_type, yp_input, emergence_date, date_type,
         yield_t_ha, frost, date_note) %>%
  arrange(source, crop_or_cultivar, season_type, emergence_date)

nrow(establishment_yields)                      # NEW: 237 = Kenton 72 + Ed 165
establishment_yields %>% count(source, crop_or_cultivar)

# ---- 10. Save outputs --------------------------------------------------------
write_csv(establishment_yields, file.path(out_dir, "Yield_by_emergence_date_Kenton_and_Ed.csv"))   # NEW: the regression and response factor files are gone

nrow(kenton_tables)
# =============================================================================
# PART D: LOOK AT THE RESULTS
# =============================================================================



# ---- 12. Do Kenton's and Ed's yields agree? -----------------------------------
# Ed's file also has Wheat and Barley blocks (same layout), so we can compare his
# cereals with Kenton's cereals. NOTE: the season types may be defined differently
# (Kenton's revised deciles and Ed's: basis to confirm with each), so differences may come from that.   # NEW

ed_all_long <- map_dfr(c("Wheat", "Barley", ed_crops), get_block) %>%
  mutate(md = parse_md(date_label)) %>%
  select(crop, md, `D1-3`, `D4-6`, `D7-9`) %>%
  pivot_longer(c(`D1-3`, `D4-6`, `D7-9`), names_to = "season_type", values_to = "yield") %>%
  mutate(source_short = "Ed")

# Kenton's curves put onto Ed's dates (straight-line interpolation; NA outside 6 Apr-20 Jun)   # NEW
ed_md <- sort(unique(ed_all_long$md))
kenton_on_ed <- kenton_tables %>%
  mutate(d = as.numeric(md_to_date(md))) %>%
  group_by(crop = cultivar, season_type) %>%
  reframe(md    = ed_md,
          yield = approx(d, yield, xout = as.numeric(md_to_date(ed_md)))$y) %>%
  mutate(source_short = "Kenton")

# only use dates where both sources have a value (Ed's 8 Apr to Kenton's 20 Jun)   # NEW
overlap_md <- kenton_on_ed %>% filter(!is.na(yield)) %>% distinct(md) %>% pull(md)
overlap_md

# 12a. Mean yield (t/ha) over the overlapping dates, every crop, by season type
overlap_means <- bind_rows(ed_all_long, kenton_on_ed) %>%
  filter(md %in% overlap_md) %>%
  group_by(source_short, crop, season_type) %>%
  summarise(mean_yield = round(mean(yield), 2), .groups = "drop") %>%
  pivot_wider(names_from = season_type, values_from = mean_yield) %>%
  arrange(source_short, crop)
overlap_means

# 12b. Like-for-like: Ed's wheat/barley minus Kenton's wheat/barley, same dates
pairs <- tribble(~ed_crop, ~kenton_crop,
                 "Wheat",  "Shotgun",
                 "Wheat",  "Mowhawk",
                 "Barley", "Bigfoot",
                 "Barley", "Neo")

ed_vs_kenton <- pairs %>%
  inner_join(ed_all_long %>% select(ed_crop = crop, md, season_type, yield_ed = yield),
             by = "ed_crop", relationship = "many-to-many") %>%
  inner_join(kenton_on_ed %>% select(kenton_crop = crop, md, season_type, yield_kenton = yield),
             by = c("kenton_crop", "md", "season_type")) %>%
  filter(md %in% overlap_md) %>%
  group_by(ed_crop, kenton_crop, season_type) %>%
  summarise(n_dates     = n(),
            mean_ed     = round(mean(yield_ed), 2),
            mean_kenton = round(mean(yield_kenton), 2),
            mean_diff   = round(mean_ed - mean_kenton, 2),     # + means Ed is higher
            pct_diff    = round(100 * mean_diff / mean_kenton, 1),
            .groups = "drop")
ed_vs_kenton %>% print(n = Inf)

# 12c. Save the comparison
write_csv(overlap_means, file.path(out_dir, "Yield_comparison_mean_by_crop.csv"))
write_csv(ed_vs_kenton,  file.path(out_dir, "Yield_comparison_Ed_vs_Kenton_cereals.csv"))


# ---- 13. Plots for the working doc -------------------------------------------
# Ed has only 2 distinct non-cereal curves (Canola = Beans = Lupins; Lentils = Peas),
# so one crop from each group stands in for all five. Edit plot_crops to change.
plot_crops <- c("Bigfoot", "Shotgun", "Mowhawk",   # Kenton cereals (Neo dropped)
                "Canola", "Lentils")               # Ed non-cereals

crop_colours <- c(Bigfoot = "#1d6b24",    # barley, dark green
                  Shotgun = "#184f95",    # wheat, dark blue
                  Mowhawk = "#5598e7",    # wheat, light blue
                  Canola  = "#c77c00",    # amber
                  Lentils = "#7a4fb5")    # purple
crop_shapes  <- c(Bigfoot = 17, Shotgun = 15, Mowhawk = 18, Canola = 16, Lentils = 3)
ed_colour    <- "#c77c00"                 # box and bars that mark Ed's data

plot_data <- establishment_yields %>%
  filter(crop_or_cultivar %in% plot_crops) %>%
  mutate(crop         = factor(crop_or_cultivar, levels = plot_crops),
         yield        = yield_t_ha,
         date_label   = format(emergence_date, "%d %b"),
         season_type  = factor(season_type, levels = c("D1-3", "D4-6", "D7-9")),
         source_short = if_else(str_detect(source, "^Kenton"), "Kenton", "Ed"))

# date range of each crop, used for the panel labels, the box and the bars
date_ranges <- plot_data %>%
  group_by(crop, source_short) %>%
  summarise(from = min(emergence_date), to = max(emergence_date),
            n_dates = n_distinct(emergence_date), .groups = "drop") %>%
  arrange(crop) %>%
  mutate(crop_label = paste0(crop, "   |   ", source_short, " emergence dates: ",
                             format(from, "%d %b"), " to ", format(to, "%d %b")))

plot_data <- plot_data %>%
  left_join(date_ranges %>% select(crop, crop_label), by = "crop") %>%
  mutate(crop_label = factor(crop_label, levels = date_ranges$crop_label))

plot_subtitle <- paste0(
  "Season types (D1-3, D4-6, D7-9) may be defined differently in the two sources:\n",
  "Kenton cereals = revised table, deciles 2/5/8 (basis to confirm with Kenton).\n",     # NEW
  "Ed non-cereals = deciles from Ed's model; basis to confirm with Ed (may be YIELD defined).")

plot_caption <- paste0(
  "Cereals: Kenton's revised yields, 15 Dec 2026, no uplift. Non-cereals: Ed's seed data tab, no-frost columns only.\n",   # NEW
  "Not all of Ed's yields are shown: Beans and Lupins are identical to Canola, Peas identical to Lentils; ",
  "Ed's wheat, barley and frost columns are not plotted.\n",                                                              # NEW
  "The two sources cover different emergence date ranges.")

# 13a. Heat map: one panel per crop, season types down, dates across.
# Ed's panels are boxed. Each panel shows its own dates.
date_order <- plot_data %>% distinct(emergence_date, date_label) %>% arrange(emergence_date)

heat_data <- plot_data %>%
  mutate(date_label  = factor(date_label, levels = unique(date_order$date_label)),
         season_type = factor(season_type, levels = rev(levels(season_type))))   # D1-3 at the top

ed_box <- date_ranges %>%
  filter(source_short == "Ed") %>%
  mutate(crop_label = factor(crop_label, levels = levels(heat_data$crop_label)))

p_heat <- ggplot(heat_data, aes(date_label, season_type, fill = yield)) +
  geom_tile(colour = "white", linewidth = 0.6) +
  geom_text(aes(label = sprintf("%.1f", yield), colour = yield > 0.55 * max(yield)),
            size = 2.6, show.legend = FALSE) +
  geom_rect(data = ed_box, inherit.aes = FALSE,
            aes(xmin = 0.5, xmax = n_dates + 0.5, ymin = 0.5, ymax = 3.5),
            fill = NA, colour = ed_colour, linewidth = 1.3) +
  scale_colour_manual(values = c("TRUE" = "white", "FALSE" = "#0b0b0b")) +
  scale_fill_gradient(low = "#cde2fb", high = "#0d366b", name = "Yield (t/ha)") +
  facet_wrap(~ crop_label, ncol = 1, scales = "free_x") +
  labs(title = "Expected yield by emergence date and season type",
       subtitle = plot_subtitle,
       x = "Emergence date", y = NULL,
       caption = paste0("Orange box = Ed's data.\n", plot_caption)) +
  theme_minimal(base_size = 10) +
  theme(panel.grid = element_blank(),
        strip.text = element_text(face = "bold", hjust = 0),
        axis.text.x = element_text(angle = 45, hjust = 1),
        plot.subtitle = element_text(lineheight = 1.1),
        plot.caption = element_text(hjust = 0, lineheight = 1.1))
p_heat

# 13b. Line plot: one panel per season type, a line per crop (no box).
# solid = Kenton cereals, dashed = Ed non-cereals.
# The bars under the lines show the date range each source covers.
range_bars <- date_ranges %>%
  group_by(source_short) %>%
  summarise(from = min(from), to = max(to), .groups = "drop") %>%
  mutate(y = if_else(source_short == "Kenton", -0.3, -0.9),
         label = paste0(source_short, " dates: ", format(from, "%d %b"), " to ", format(to, "%d %b")),
         season_type = factor("D1-3", levels = levels(plot_data$season_type)))   # label in first panel only

p_lines <- ggplot(plot_data, aes(emergence_date, yield, colour = crop, shape = crop,
                                 linetype = source_short)) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 2) +
  geom_segment(data = range_bars, inherit.aes = FALSE,
               aes(x = from, xend = to, y = y, yend = y),
               linewidth = 2, colour = "grey60") +
  geom_text(data = range_bars, inherit.aes = FALSE,
            aes(x = from, y = y + 0.28, label = label),
            hjust = 0, size = 2.6, colour = "grey30") +
  scale_colour_manual(values = crop_colours, name = NULL) +
  scale_shape_manual(values = crop_shapes, name = NULL) +
  scale_linetype_manual(values = c(Kenton = "solid", Ed = "dashed"), guide = "none") +
  scale_x_date(date_breaks = "2 weeks", date_labels = "%d %b") +
  scale_y_continuous(breaks = 0:6, limits = c(-1.2, NA)) +
  facet_wrap(~ season_type, nrow = 1) +
  labs(title = "Expected yield by emergence date",
       subtitle = plot_subtitle,
       x = "Emergence date", y = "Yield (t/ha)",
       caption = paste0("Solid lines = Kenton, dashed lines = Ed.\n", plot_caption)) +
  theme_minimal(base_size = 10) +
  theme(panel.grid.minor = element_blank(),
        legend.position = "top",
        strip.text = element_text(face = "bold", hjust = 0),
        axis.text.x = element_text(angle = 45, hjust = 1),
        plot.subtitle = element_text(lineheight = 1.1),
        plot.caption = element_text(hjust = 0, lineheight = 1.1))
p_lines

ggsave(file.path(out_dir, "Yield_heatmap_cereals_and_noncereals.png"),  p_heat,  width = 24, height = 22, units = "cm", dpi = 300)
ggsave(file.path(out_dir, "Yield_lineplot_cereals_and_noncereals.png"), p_lines, width = 24, height = 13, units = "cm", dpi = 300)

