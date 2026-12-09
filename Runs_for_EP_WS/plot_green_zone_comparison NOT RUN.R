# plot_green_zone_comparison.R
# Baseline (50/30/20) vs all crops in the Green zone (100/0/0) - GM and yield bars + sowing plan
library(tidyverse)

# ---- SECTION 1 - SETTINGS (edit the two zip names for the all-green runs) ----
bundle_dir <- "D:/work/RiskWise/early_sowing/Tool/Jackie_working/For EP_ws_model_runs_etc_v2Dec"
out_dir    <- file.path(bundle_dir, "charts_v2")
unzip_dir  <- file.path(bundle_dir, "unzipped")
dir.create(unzip_dir, showWarnings = FALSE)
dir.create(out_dir,   showWarnings = FALSE)

base_gm   <- "baseline_GM.zip"
base_yld  <- "baseline_yld.zip"
green_gm  <- "All_green_GM.zip"      # EDIT to your zip name
green_yld <- "All_green_yld.zip"     # EDIT to your zip name

lab_base  <- "Baseline (50/30/20)"
lab_green <- "All-Green (100/0/0)"

deciles    <- c("D1-3", "D4-6", "D7-9")
zones      <- c("Green", "Amber", "Red")
week_dates <- tibble(week = 1:17,
                     date = as.Date("2026-03-01") + 7 * (0:16),
                     date_label = format(as.Date("2026-03-01") + 7 * (0:16), "%d %b"))

stopifnot(file.exists(file.path(bundle_dir, c(base_gm, base_yld, green_gm, green_yld))))

# ---- SECTION 2 - HELPER FUNCTIONS (same as the main script) ----
zip_dest <- function(zip_file) {
  dest <- file.path(unzip_dir, tools::file_path_sans_ext(basename(zip_file)))
  if (!dir.exists(dest)) unzip(file.path(bundle_dir, zip_file), exdir = dest)
  dest
}
find_file <- function(zip_file, pattern) {
  f <- list.files(zip_dest(zip_file), pattern = pattern, full.names = TRUE, recursive = TRUE)
  if (length(f) != 1) stop("Expected one file matching '", pattern, "' in ", zip_file, " - found ", length(f))
  f
}
read_run_summary <- function(zip_file) {
  read_csv(find_file(zip_file, "run_summary\\.csv$"), show_col_types = FALSE) %>%
    mutate(zip_file = zip_file)
}
read_plan <- function(zip_file, decile) {
  read_csv(find_file(zip_file, paste0("sowing_plan_", decile, "\\.csv$")), show_col_types = FALSE)
}
make_fills <- function(lvls) setNames(c("#3E8FC4", "#00304D"), lvls)

bar_chart <- function(df, metric = c("gm", "yield"), file, legend = "bottom", base_size = 16) {
  metric <- match.arg(metric)
  df <- df %>% filter(optimise_for == metric) %>%
    mutate(value = if (metric == "gm") expected_gm_dollars else expected_yield_t)
  lab_fun <- if (metric == "gm") {
    function(x) scales::dollar(round(x, -3), scale = 1e-6, suffix = "M")
  } else {
    function(x) paste0(scales::comma(round(x)), " t")
  }
  p <- ggplot(df, aes(x = scenario_label, y = value, fill = scenario_label)) +
    geom_col(width = 0.7) +
    geom_text(aes(label = lab_fun(value)), vjust = -0.5, size = 4) +
    facet_wrap(~ decile, nrow = 1) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.18))) +
    scale_fill_manual(values = make_fills(levels(df$scenario_label))) +
    labs(x = NULL, y = if (metric == "gm") "Expected GM ($M)" else "Expected yield (t)", fill = NULL) +
    theme_minimal(base_size = base_size) +
    theme(legend.position = legend, legend.text = element_text(size = rel(0.75)),
          panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
          axis.text.y = element_blank(), axis.ticks.y = element_blank(),
          axis.text.x = element_blank(), axis.ticks.x = element_blank(),
          strip.text = element_text(face = "bold"))
  print(p)
  ggsave(file.path(out_dir, file), p, width = 10, height = 5.5, dpi = 300, bg = "white")
  p
}

plan_gantt <- function(items, decile = "D4-6", crops, file, width = 13, height = 7, text_size = 3.4) {
  d <- map2_dfr(items$zip_file, items$label, ~ read_plan(.x, decile) %>% mutate(scenario = .y)) %>%
    mutate(scenario = factor(scenario, levels = items$label),
           crop = factor(crop, levels = crops), zone = factor(zone, levels = zones)) %>%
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
          panel.grid.minor = element_blank(), axis.text.x = element_text(angle = 45, hjust = 1),
          strip.text = element_text(face = "bold", size = 16), legend.position = "bottom")
  print(p)
  ggsave(file.path(out_dir, file), p, width = width, height = height, dpi = 300, bg = "white")
  p
}

# ---- SECTION 3 - READ THE FOUR RUNS AND CHECK THE SETTINGS ----
runs <- tribble(~scenario_label, ~zip_file,
                lab_base,  base_gm,  lab_base,  base_yld,
                lab_green, green_gm, lab_green, green_yld) %>%
  left_join(map_dfr(c(base_gm, base_yld, green_gm, green_yld), read_run_summary), by = "zip_file") %>%
  mutate(decile = factor(decile, levels = deciles),
         scenario_label = factor(scenario_label, levels = c(lab_base, lab_green)))

# check: green run should show zone_green_ha 3000, amber 0, red 0, all 3000 ha sown
runs %>% filter(decile == "D4-6") %>%
  select(zip_file, program_start_date, daily_capacity_ha, zone_green_ha, zone_amber_ha,
         zone_red_ha, total_ha_sown, optimise_for) %>% print(width = Inf)

# ---- SECTION 4 - CHANGE vs BASELINE (saved separately, scenario_results.csv is untouched) ----
green_results <- runs %>%
  select(scenario_label, decile, optimise_for, expected_yield_t, expected_gm_dollars, zip_file) %>%
  group_by(decile, optimise_for) %>%
  arrange(scenario_label, .by_group = TRUE) %>%
  mutate(gm_vs_baseline_pct    = 100 * (expected_gm_dollars / first(expected_gm_dollars) - 1),
         yield_vs_baseline_pct = 100 * (expected_yield_t / first(expected_yield_t) - 1)) %>%
  ungroup()
print(green_results, n = Inf, width = Inf)
write_csv(green_results, file.path(out_dir, "green_zone_results.csv"))

# ---- SECTION 5 - CHARTS ----
bar_chart(runs, "gm",    "plot_06_green_zone.png")
bar_chart(runs, "yield", "plot_06_green_zone_yield.png")

plan_gantt(tibble(zip_file = c(base_gm, green_gm), label = c(lab_base, lab_green)),
           decile = "D4-6", crops = c("Lentils", "Canola", "Barley", "Wheat"),
           file = "table_green_zone_gantt_D46.png", height = 6)