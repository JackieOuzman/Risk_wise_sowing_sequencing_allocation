# ===============================================================================
# DISPLAY MODEL OUTPUTS FOR WORKSHOP / SLIDES  (v2: weekly model, 22 runs)
# ===============================================================================
# Reads the saved run bundles (zips) from the sowing tool and builds the charts
# and tables for the slides. Replaces "display model outputs for ws.R" (old
# 10-day model). Run it section by section.
#
# Needs: the 22 zips in bundle_dir, plus the weekly yield file (for the yield
# charts and the GM table).
# Output: PNGs and scenario_results.csv in the "charts_v2" folder inside bundle_dir.
# ===============================================================================

# ===============================================================================
# SECTION 1 - SETUP
# ===============================================================================
library(tidyverse)
library(readxl)

bundle_dir <- "A:/work/RiskWise/early_sowing/Tool/Jackie_working/For EP_ws_model_runs_etc_v2Dec"
yield_file <- "A:/work/RiskWise/early_sowing/Tool/sowing_planner_v2_2026-12-03/EP_yld_long_format_weekly.xlsx"

unzip_dir <- file.path(bundle_dir, "unzipped")
out_dir   <- file.path(bundle_dir, "charts_v2")
dir.create(unzip_dir, showWarnings = FALSE)
dir.create(out_dir,   showWarnings = FALSE)

deciles    <- c("D1-3", "D4-6", "D7-9")
zones      <- c("Green", "Amber", "Red")
week_dates <- tibble(week = 1:17,
                     date = as.Date("2026-03-01") + 7 * (0:16),
                     date_label = format(as.Date("2026-03-01") + 7 * (0:16), "%d %b"))

# ===============================================================================
# SECTION 2 - HELPER FUNCTIONS
# ===============================================================================

# --- unzip a bundle once, return the folder it was unzipped to -----------------
zip_dest <- function(zip_file) {
  dest <- file.path(unzip_dir, tools::file_path_sans_ext(basename(zip_file)))
  if (!dir.exists(dest)) unzip(file.path(bundle_dir, zip_file), exdir = dest)
  dest
}

# --- find one file inside a bundle ---------------------------------------------
find_file <- function(zip_file, pattern) {
  f <- list.files(zip_dest(zip_file), pattern = pattern, full.names = TRUE, recursive = TRUE)
  if (length(f) != 1) stop("Expected one file matching '", pattern, "' in ", zip_file, " - found ", length(f))
  f
}

# --- one row per decile: results + the settings used for the run ----------------
read_run_summary <- function(zip_file) {
  read_csv(find_file(zip_file, "run_summary\\.csv$"), show_col_types = FALSE) %>%
    mutate(zip_file = zip_file)
}

# --- sowing plan for one decile --------------------------------------------------
read_plan <- function(zip_file, decile) {
  read_csv(find_file(zip_file, paste0("sowing_plan_", decile, "\\.csv$")), show_col_types = FALSE)
}

# --- blues palette for 2, 3 or 4 bars --------------------------------------------
make_fills <- function(lvls) {
  pal <- switch(as.character(length(lvls)),
                "2" = c("#3E8FC4", "#00304D"),
                "3" = c("#B8D9E8", "#3E8FC4", "#00304D"),
                "4" = c("#B8D9E8", "#7FB5D6", "#3E8FC4", "#00304D"),
                stop("make_fills: needs 2, 3 or 4 levels"))
  setNames(pal, lvls)
}

# --- bar chart by decile (GM or yield) --------------------------------------------
bar_chart <- function(df, metric = c("gm", "yield"), file, x_col = "scenario_label",
                      legend = "none", show_x = TRUE, xlab = NULL, base_size = 16) {
  metric <- match.arg(metric)
  df <- df %>%
    filter(optimise_for == metric) %>%
    mutate(value = if (metric == "gm") expected_gm_dollars else expected_yield_t)
  lab_fun <- if (metric == "gm") {
    function(x) scales::dollar(round(x, -3), scale = 1e-6, suffix = "M")
  } else {
    function(x) paste0(scales::comma(round(x)), " t")
  }
  p <- ggplot(df, aes(x = .data[[x_col]], y = value, fill = scenario_label)) +
    geom_col(width = 0.7) +
    geom_text(aes(label = lab_fun(value)), vjust = -0.5, size = 4) +
    facet_wrap(~ decile, nrow = 1) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.18))) +
    scale_fill_manual(values = make_fills(levels(df$scenario_label))) +
    labs(x = xlab, y = if (metric == "gm") "Expected GM ($M)" else "Expected yield (t)", fill = NULL) +
    theme_minimal(base_size = base_size) +
    theme(legend.position = legend,
          legend.text = element_text(size = rel(0.75)),
          panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
          axis.text.y = element_blank(), axis.ticks.y = element_blank(),
          strip.text = element_text(face = "bold"))
  if (!show_x) p <- p + theme(axis.text.x = element_blank(), axis.ticks.x = element_blank())
  print(p)
  ggsave(file.path(out_dir, file), p, width = 10, height = 5.5, dpi = 300, bg = "white")
  p
}

# --- sowing plan "gantt": one panel per run, rows = crops, columns = weeks -------
plan_gantt <- function(items, decile = "D4-6", crops, file, width = 13, height = 7, text_size = 3.4) {
  d <- map2_dfr(items$zip_file, items$label,
                ~ read_plan(.x, decile) %>% mutate(scenario = .y)) %>%
    mutate(scenario = factor(scenario, levels = items$label),
           crop = factor(crop, levels = crops),
           zone = factor(zone, levels = zones))
  if (any(is.na(d$crop))) warning("Some crops in the plans are not in 'crops' and were dropped")
  d <- d %>%
    filter(!is.na(crop)) %>%
    mutate(crop_num = as.numeric(crop)) %>%
    group_by(scenario, crop, week) %>%
    mutate(n_seg = n(), seg_index = row_number(), seg_w = 1 / n_seg,
           xmin = week + (seg_index - 1) * seg_w, xmax = xmin + seg_w) %>%
    ungroup()
  p <- ggplot(d) +
    geom_rect(aes(xmin = xmin, xmax = xmax, ymin = crop_num - 0.4, ymax = crop_num + 0.4, fill = zone),
              color = "white", linewidth = 0.8) +
    geom_text(aes(x = (xmin + xmax) / 2, y = crop_num, label = value),
              size = text_size, fontface = "bold", color = "white") +
    facet_wrap(~ scenario, ncol = 1) +
    scale_x_continuous(breaks = week_dates$week, labels = week_dates$date_label,
                       limits = c(1, 18), expand = c(0, 0)) +
    scale_y_continuous(breaks = seq_along(crops), labels = crops,
                       limits = c(0.5, length(crops) + 0.5)) +
    scale_fill_manual(values = c(Green = "#639922", Amber = "#FFC107", Red = "#A32D2D")) +
    labs(x = NULL, y = NULL, fill = "Zone", title = paste("Sowing plan,", decile)) +
    theme_minimal(base_size = 16) +
    theme(panel.grid.major.x = element_line(color = "grey85", linewidth = 0.4),
          panel.grid.major.y = element_line(color = "grey92", linewidth = 0.3),
          panel.grid.minor = element_blank(),
          axis.text.x = element_text(angle = 45, hjust = 1),
          strip.text = element_text(face = "bold", size = 16),
          legend.position = "bottom")
  print(p)
  ggsave(file.path(out_dir, file), p, width = width, height = height, dpi = 300, bg = "white")
  p
}

# ===============================================================================
# SECTION 3 - SCENARIO MANIFEST (one row per scenario, GM zip + yield zip)
# ===============================================================================
manifest <- tribble(
  ~group,        ~scenario_label,                         ~zip_gm,                     ~zip_yld,
  "capacity",    "50 ha/day \u2014 backup disc seeder",   "sc2_low_sowing_cap_GM.zip", "sc2_low_sowing_cap_yld.zip",
  "capacity",    "150 ha/day \u2014 current air seeder",  "baseline_GM.zip",           "baseline_yld.zip",
  "capacity",    "250 ha/day \u2014 wider bar or longer day", "sc2_high_sowing_cap_GM.zip", "sc2_high_sowing_cap_yld.zip",

  "crop_mix",    "Baseline (Canola)",                     "baseline_GM.zip",           "baseline_yld.zip",
  "crop_mix",    "Swap (Lentils)",                        "sc3_Lentil1200_GM.zip",     "sc3_Lentil1200_yld.zip",

  "timing",      "Early (1 Mar)",                         "baseline_GM.zip",           "baseline_yld.zip",
  "timing",      "Mid (12 Apr)",                          "sc4_mid_start_12Apr_GM.zip", "sc4_mid_start_12Apr_Yld.zip",   # NEW
  "timing",      "Late (31 May)",                         "sc4b_late_start_GM.zip",    "sc4b_late_start_yld.zip",

  "mowhawk",     "No Mowhawk",                            "sc1b_ExW_L_GM.zip",         "sc1b_ExW_L_YLD.zip",
  "mowhawk",     "+ Mowhawk",                             "Sc5b_Early_Wheat_GM.zip",   "Sc5b_Early_Wheat_Yld.zip",

  "redzone",     "No exclusion",                          "baseline_GM.zip",           "baseline_yld.zip",
  "redzone",     "Wheat + Lentils excluded from Red",     "sc1b_ExW_L_GM.zip",         "sc1b_ExW_L_YLD.zip",

  "sowing_rule", "Fixed 15 mm",                           "baseline_GM.zip",           "baseline_yld.zip",
  "sowing_rule", "Heavy soil",                            "sc6_heavy_GM.zip",          "sc6_heavy_yld.zip",
  "sowing_rule", "Medium soil",                           "sc6_med_GM.zip",            "sc6_med_yld.zip",
  "sowing_rule", "Light soil",                            "sc6_light_GM.zip",          "sc6_light_yld.zip"
) %>%
  mutate(row_id = row_number())

manifest_long <- manifest %>%
  pivot_longer(c(zip_gm, zip_yld), names_to = "type", values_to = "zip_file")

# ===============================================================================
# SECTION 4 - READ ALL RUN SUMMARIES + QUICK CHECK OF SETTINGS
# ===============================================================================
run_data <- map_dfr(unique(manifest_long$zip_file), read_run_summary)

# --- check the settings used in each run against your scenario sheet -------------
settings_check <- run_data %>%
  filter(decile == "D4-6") %>%
  select(zip_file, program_start_date, daily_capacity_ha, red_zone_excluded_crop,
         optimise_for, any_of(c("Barley", "Canola", "Lentils", "Mowhawk", "Wheat")))
print(settings_check, n = Inf, width = Inf)

plot_data <- manifest_long %>%
  left_join(run_data, by = "zip_file", relationship = "many-to-many") %>%
  mutate(decile = factor(decile, levels = deciles))

# should be zero rows
plot_data %>% filter(is.na(expected_gm_dollars))

# --- results table with change against the first scenario in each group ----------
results <- plot_data %>%
  group_by(group, decile, optimise_for) %>%
  arrange(row_id, .by_group = TRUE) %>%
  mutate(gm_vs_first_pct    = 100 * (expected_gm_dollars / first(expected_gm_dollars) - 1),
         yield_vs_first_pct = 100 * (expected_yield_t / first(expected_yield_t) - 1)) %>%
  ungroup() %>%
  select(group, scenario_label, decile, optimise_for, expected_yield_t, expected_gm_dollars,
         gm_vs_first_pct, yield_vs_first_pct, program_start_date, daily_capacity_ha, zip_file)
write_csv(results, file.path(out_dir, "scenario_results.csv"))
print(results %>% filter(optimise_for == "gm") %>% select(-zip_file), n = Inf, width = Inf)

# helper: data for one group, scenario_label as an ordered factor
group_data <- function(g) {
  d <- plot_data %>% filter(group == g)
  d %>% mutate(scenario_label = factor(scenario_label, levels = unique(d$scenario_label[order(d$row_id)])))
}

# ===============================================================================
# SECTION 5 - SOWING CAPACITY (slide 21)
# ===============================================================================
capacity_data <- group_data("capacity") %>%
  mutate(capacity_ha_day = factor(parse_number(as.character(scenario_label)),
                                  levels = c(50, 150, 250)))
bar_chart(capacity_data, "gm", "plot_01_capacity.png", x_col = "capacity_ha_day",
          legend = "bottom", xlab = "Sowing capacity (ha/day)")

# ===============================================================================
# SECTION 6 - CROP MIX: CANOLA SWAPPED FOR LENTILS
# ===============================================================================
crop_mix_data <- group_data("crop_mix")
bar_chart(crop_mix_data, "gm", "plot_02_crop_mix.png", show_x = TRUE)

# ===============================================================================
# SECTION 7 - TIMING: WHEN TO START (slides 23-26)
# ===============================================================================
timing_data <- group_data("timing")
bar_chart(timing_data, "gm",    "plot_03a_timing_bar_GM.png",    legend = "bottom", show_x = FALSE)
bar_chart(timing_data, "yield", "plot_03a_timing_bar_yield.png", legend = "bottom", show_x = FALSE)

# --- what drives it: the sowing plans, decile 4-6 ---------------------------------
plan_gantt(tibble(zip_file = c("baseline_GM.zip", "sc4_mid_start_12Apr_GM.zip", "sc4b_late_start_GM.zip"),   # NEW
                  label    = c("Early start (1 Mar)", "Mid start (12 Apr)", "Late start (31 May)")),         # NEW
           decile = "D4-6", crops = c("Lentils", "Canola", "Barley", "Wheat"),
           file = "table_timing_gantt_D46.png", height = 9)

# ===============================================================================
# SECTION 8 - MOWHAWK (slides 27-30)
# ===============================================================================
# Both runs exclude Wheat and Lentils from Red, so the only difference is Mowhawk.
mowhawk_data <- group_data("mowhawk")
bar_chart(mowhawk_data, "gm", "plot_04_mowhawk.png", show_x = TRUE)

gain_data <- mowhawk_data %>%
  filter(optimise_for == "gm") %>%
  select(decile, scenario_label, expected_gm_dollars) %>%
  pivot_wider(names_from = scenario_label, values_from = expected_gm_dollars) %>%
  mutate(gain_dollars = `+ Mowhawk` - `No Mowhawk`,
         gain_pct = gain_dollars / `No Mowhawk` * 100)
print(gain_data)

p_gain <- ggplot(gain_data, aes(x = decile, y = gain_dollars, fill = decile)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = paste0(ifelse(gain_dollars >= 0, "+$", "-$"),
                               scales::comma(abs(round(gain_dollars, -2))), "\n(",
                               sprintf("%.1f", gain_pct), "%)")),
            vjust = -0.3, size = 5, fontface = "bold") +
  scale_y_continuous(expand = expansion(mult = c(0.1, 0.25))) +
  scale_fill_manual(values = c("D1-3" = "#B8D9E8", "D4-6" = "#3E8FC4", "D7-9" = "#00304D")) +
  labs(x = NULL, y = "GM change from adding Mowhawk ($)") +
  theme_minimal(base_size = 18) +
  theme(legend.position = "none", panel.grid.major.x = element_blank(),
        panel.grid.minor.y = element_blank(),
        axis.text.y = element_blank(), axis.ticks.y = element_blank())
print(p_gain)
ggsave(file.path(out_dir, "plot_04_mowhawk_gain.png"), p_gain, width = 9, height = 5.5, dpi = 300, bg = "white")

# --- why: the sowing plans, decile 4-6 --------------------------------------------
plan_gantt(tibble(zip_file = c("sc1b_ExW_L_GM.zip", "Sc5b_Early_Wheat_GM.zip"),
                  label    = c("No Mowhawk", "+ Mowhawk")),
           decile = "D4-6", crops = c("Lentils", "Canola", "Barley", "Mowhawk", "Wheat"),
           file = "table_mowhawk_gantt_D46.png", height = 7)

# ===============================================================================
# SECTION 9 - RED-ZONE EXCLUSION (Wheat + Lentils not allowed in Red)
# ===============================================================================
redzone_data <- group_data("redzone")
bar_chart(redzone_data, "gm", "plot_05_redzone_exclusion.png", legend = "bottom", show_x = FALSE)

plan_gantt(tibble(zip_file = c("baseline_GM.zip", "sc1b_ExW_L_GM.zip"),
                  label    = c("No exclusion", "Wheat + Lentils excluded from Red")),
           decile = "D4-6", crops = c("Lentils", "Canola", "Barley", "Wheat"),
           file = "table_redzone_gantt_D46.png", height = 7)

# ===============================================================================
# SECTION 10 - SOWING RULE (SOIL TYPE): same baseline farm, four germination rules
# ===============================================================================
rule_data <- group_data("sowing_rule")
bar_chart(rule_data, "gm",    "plot_07_sowing_rule_GM.png",    legend = "bottom", show_x = FALSE)
bar_chart(rule_data, "yield", "plot_07_sowing_rule_yield.png", legend = "bottom", show_x = FALSE)

plan_gantt(tibble(zip_file = c("baseline_GM.zip", "sc6_heavy_GM.zip", "sc6_med_GM.zip", "sc6_light_GM.zip"),
                  label    = c("Fixed 15 mm", "Heavy soil", "Medium soil", "Light soil")),
           decile = "D4-6", crops = c("Lentils", "Canola", "Barley", "Wheat"),
           file = "table_sowing_rule_gantt_D46.png", height = 11)

# ===============================================================================
# SECTION 11 - YIELD INPUTS: WHEAT vs MOWHAWK (slide 28)
# ===============================================================================
# The yield file holds all four sowing rules, so pick one (Fixed 15 mm).
yield_long <- read_excel(yield_file, sheet = "Yield data long format") %>%
  filter(sowing_rule == "Fixed 15 mm") %>%
  mutate(sowing_date = as.Date(sowing_window))

line_data <- yield_long %>%
  filter(crop %in% c("Wheat", "Mowhawk")) %>%
  mutate(crop = factor(crop, levels = c("Wheat", "Mowhawk")),
         frost_zone = factor(frost_zone, levels = zones),
         decile_band = factor(decile_band, levels = deciles))
stopifnot(nrow(line_data) == 306)   # 2 crops x 3 deciles x 3 zones x 17 weeks

p_line <- ggplot(line_data, aes(x = sowing_date, y = yield_t_per_ha, color = crop)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 2) +
  facet_grid(frost_zone ~ decile_band) +
  scale_x_date(date_breaks = "2 weeks", date_labels = "%d %b") +
  scale_color_manual(values = c(Wheat = "#378ADD", Mowhawk = "#00304D")) +
  labs(x = NULL, y = "Yield (t/ha)", color = "Crop") +
  theme_minimal(base_size = 18) +
  theme(strip.text = element_text(face = "bold", size = 18),
        panel.grid.minor = element_blank(),
        axis.text.x = element_text(angle = 45, hjust = 1, size = 12),
        legend.position = "bottom")
print(p_line)
ggsave(file.path(out_dir, "plot_wheat_comparison_zonegrid.png"), p_line, width = 15, height = 11, dpi = 300, bg = "white")

p_red <- p_line %+% filter(line_data, frost_zone == "Red") +
  facet_wrap(~ decile_band, nrow = 1)
print(p_red)
ggsave(file.path(out_dir, "plot_wheat_comparison_redzone.png"), p_red, width = 13, height = 6, dpi = 300, bg = "white")

# ===============================================================================
# SECTION 12 - YIELD HEATMAP WITH THE CELLS THE PLANS ACTUALLY USE
# ===============================================================================
hm <- line_data %>%
  arrange(`week of sowing program window`) %>%
  mutate(row_label = paste(decile_band, frost_zone, sep = " - "),
         week_label = fct_inorder(format(sowing_date, "%d %b")))
row_order <- hm %>% distinct(decile_band, frost_zone, row_label) %>%
  arrange(decile_band, frost_zone) %>% pull(row_label)
hm <- hm %>% mutate(row_label = factor(row_label, levels = rev(row_order)))

# bold the Mowhawk value where it beats wheat on the same date / decile / zone
higher <- hm %>%
  select(decile_band, frost_zone, week_label, crop, yield_t_per_ha) %>%
  pivot_wider(names_from = crop, values_from = yield_t_per_ha) %>%
  mutate(mow_higher = Mowhawk > Wheat) %>%
  select(decile_band, frost_zone, week_label, mow_higher)
hm <- hm %>%
  left_join(higher, by = c("decile_band", "frost_zone", "week_label")) %>%
  mutate(face = if_else(crop == "Mowhawk" & mow_higher, "bold", "plain"))

# cells used in the sowing plans (decile 1-3, 4-6, 7-9), from the saved plans
selections <- map_dfr(deciles, function(d) {
  bind_rows(read_plan("sc1b_ExW_L_GM.zip", d)       %>% mutate(scenario = "No Mowhawk"),
            read_plan("Sc5b_Early_Wheat_GM.zip", d) %>% mutate(scenario = "+ Mowhawk")) %>%
    mutate(decile_band = d)
}) %>%
  filter(crop %in% c("Wheat", "Mowhawk")) %>%
  transmute(crop = factor(crop, levels = c("Wheat", "Mowhawk")), scenario,
            decile_band = factor(decile_band, levels = deciles),
            frost_zone = factor(zone, levels = zones), week_num = week) %>%
  distinct() %>%
  left_join(hm %>% distinct(`week of sowing program window`, week_label) %>%
              rename(week_num = `week of sowing program window`), by = "week_num") %>%
  left_join(hm %>% distinct(decile_band, frost_zone, row_label), by = c("decile_band", "frost_zone"))

p_heat <- ggplot(hm, aes(x = week_label, y = row_label, fill = yield_t_per_ha)) +
  geom_tile(color = "white", linewidth = 0.6) +
  geom_text(aes(label = sprintf("%.1f", yield_t_per_ha), fontface = face), size = 3.2) +
  geom_tile(data = filter(selections, scenario == "No Mowhawk"),
            aes(x = week_label, y = row_label), inherit.aes = FALSE,
            fill = NA, color = "#0C447C", linewidth = 1.2) +
  geom_tile(data = filter(selections, scenario == "+ Mowhawk"),
            aes(x = week_label, y = row_label), inherit.aes = FALSE,
            fill = NA, color = "black", linetype = "dashed", linewidth = 1.2) +
  facet_wrap(~ crop, ncol = 2) +
  scale_fill_distiller(palette = "RdYlGn", direction = 1, name = "Yield (t/ha)") +
  labs(x = NULL, y = NULL) +
  theme_minimal(base_size = 13) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        strip.text = element_text(face = "bold", size = 16),
        panel.grid = element_blank(), legend.position = "bottom",
        legend.key.width = unit(1.5, "cm"))
print(p_heat)
ggsave(file.path(out_dir, "plot_wheat_comparison_heatmap_annotated.png"), p_heat, width = 16, height = 7, dpi = 300, bg = "white")

# ===============================================================================
# SECTION 13 - GM PER HA BY CROP, ZONE AND SOWING WEEK (decile 4-6)
# ===============================================================================
# Prices and variable costs come from the run files (Average price scenario).
if (requireNamespace("gt", quietly = TRUE)) {
  library(gt)
  prices <- read_csv(find_file("baseline_GM.zip", "grain_prices\\.csv$"),    show_col_types = FALSE)
  vcs    <- read_csv(find_file("baseline_GM.zip", "variable_costs\\.csv$"), show_col_types = FALSE)
  price_vec <- setNames(prices$Average, prices$crop)
  vc_vec    <- setNames(vcs$`D4-6`,    vcs$crop)

  gm_crops <- c("Wheat", "Mowhawk", "Barley", "Canola", "Lentils")
  gm_data <- yield_long %>%
    filter(crop %in% gm_crops, decile_band == "D4-6") %>%
    mutate(crop = factor(crop, levels = gm_crops),
           frost_zone = factor(frost_zone, levels = zones),
           gm_per_ha = round(yield_t_per_ha * price_vec[as.character(crop)] - vc_vec[as.character(crop)]),
           week_label = format(sowing_date, "%d %b"),
           month_label = format(sowing_date, "%B")) %>%
    arrange(`week of sowing program window`) %>%
    mutate(week_label = fct_inorder(week_label))

  week_order <- gm_data %>% distinct(`week of sowing program window`, week_label, month_label) %>%
    arrange(`week of sowing program window`)
  wide <- gm_data %>%
    select(crop, frost_zone, week_label, gm_per_ha) %>%
    pivot_wider(names_from = week_label, values_from = gm_per_ha) %>%
    arrange(crop, frost_zone) %>%
    select(crop, frost_zone, all_of(as.character(week_order$week_label)))

  tbl <- wide %>%
    gt(rowname_col = "frost_zone", groupname_col = "crop") %>%
    fmt_currency(columns = all_of(as.character(week_order$week_label)), decimals = 0) %>%
    tab_header(title = "Dry Sowing Decision \u2014 Gross Margin ($/ha)", subtitle = "Decile 4-6, fixed 15 mm rule") %>%
    tab_options(table.font.size = px(12), heading.title.font.size = px(22),
                heading.subtitle.font.size = px(16), row_group.font.weight = "bold")
  for (i in seq_len(nrow(wide))) {
    row_vals <- as.numeric(wide[i, as.character(week_order$week_label)])
    tbl <- tbl %>%
      data_color(columns = all_of(as.character(week_order$week_label)), rows = i,
                 colors = scales::col_numeric(palette = c("#A32D2D", "#FFC107", "#639922"),
                                              domain = range(row_vals, na.rm = TRUE)))
  }
  month_runs <- rle(week_order$month_label)
  col_pos <- 1
  for (j in seq_along(month_runs$lengths)) {
    cols_this_month <- as.character(week_order$week_label[col_pos:(col_pos + month_runs$lengths[j] - 1)])
    tbl <- tbl %>% tab_spanner(label = month_runs$values[j], columns = all_of(cols_this_month))
    col_pos <- col_pos + month_runs$lengths[j]
  }
  print(tbl)
  gtsave(tbl, filename = file.path(out_dir, "table_gm_by_crop_zone_week_D46.png"), vwidth = 2000, vheight = 1100)
}

# ===============================================================================
# SECTION 14 - ALL CROPS IN THE GREEN ZONE (not run yet - needs a new 100/0/0 run)
# ===============================================================================
# When you have run the all-green scenario (3000 ha, 100/0/0) for GM and yield:
#   1. save the zips in bundle_dir as, say, All_green_GM.zip and All_green_yld.zip
#   2. add two rows to the manifest in Section 3:
#        "green_zone", "Baseline (50/30/20)", "baseline_GM.zip",  "baseline_yld.zip",
#        "green_zone", "All-Green (100/0/0)", "All_green_GM.zip", "All_green_yld.zip",
#   3. re-run Sections 3-4, then:
# green_data <- group_data("green_zone")
# bar_chart(green_data, "gm", "plot_06_green_zone.png", legend = "bottom", show_x = FALSE)
# plan_gantt(tibble(zip_file = c("baseline_GM.zip", "All_green_GM.zip"),
#                   label = c("Baseline (50/30/20)", "All-Green (100/0/0)")),
#            decile = "D4-6", crops = c("Lentils", "Canola", "Barley", "Wheat"),
#            file = "table_green_zone_gantt_D46.png", height = 6)

