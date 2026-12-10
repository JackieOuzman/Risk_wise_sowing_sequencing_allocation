# plot_gm_heatmap_and_schedules.R
# Weekly GM ($/ha) heatmap for one decile band + early/late schedule tables
library(tidyverse)
library(readxl)

# ---- SECTION 1 - SETTINGS (edit the paths) ----
yield_file <- "A:/work/RiskWise/early_sowing/Tool/sowing_planner_v1/EP_yld_long_format_weekly.xlsx"
zip_dir    <- "A:/work/RiskWise/early_sowing/Tool/Jackie_working/For EP_ws_model_runs_etc_v2Dec"   # NEW
out_dir    <- "A:/work/RiskWise/early_sowing/Tool/Jackie_working/For EP_ws_model_runs_etc_v2Dec/charts_v2"   # NEW

early_zip  <- "baseline_GM.zip"
late_zip   <- "sc4b_late_start_GM.zip"
early_lab  <- "Early start (1 Mar)"
late_lab   <- "Late start (31 May)"

dec        <- "D4-6"
rule       <- "Fixed 15 mm"
price_col  <- "Average"
start_date <- as.Date("2026-03-01")
crops      <- c("Wheat", "Barley", "Canola", "Lentils")

# ---- SECTION 2 - READ A RUN ZIP ----
read_run <- function(zip_name) {
  tmp <- file.path(tempdir(), tools::file_path_sans_ext(zip_name))
  unzip(file.path(zip_dir, zip_name), exdir = tmp)
  pick <- function(pat) list.files(tmp, pattern = pat, full.names = TRUE)
  list(
    plan    = read_csv(pick(paste0("sowing_plan_", dec, "\\.csv$")), show_col_types = FALSE),
    prices  = read_csv(pick("grain_prices\\.csv$"), show_col_types = FALSE),
    costs   = read_csv(pick("variable_costs\\.csv$"), show_col_types = FALSE),
    summary = read_csv(pick("run_summary\\.csv$"), show_col_types = FALSE) %>%
      filter(decile == dec)
  )
}
early <- read_run(early_zip)
late  <- read_run(late_zip)

# ---- SECTION 3 - GM/ha GRID (yield x price - variable cost) ----
price <- early$prices %>% select(crop, price = all_of(price_col))
cost  <- early$costs  %>% select(crop, cost  = all_of(dec))

yld <- read_excel(yield_file) %>%
  filter(sowing_rule == rule, decile_band == dec, crop %in% crops) %>%
  transmute(crop, zone = frost_zone,
            week = `week of sowing program window`,
            yield = yield_t_per_ha)

print(count(yld, zone))      # should be Green / Amber / Red
print(range(yld$week))       # should be 1 17

gm_grid <- yld %>%
  inner_join(price, by = "crop") %>%
  inner_join(cost,  by = "crop") %>%
  mutate(gm_ha = yield * price - cost,
         date  = start_date + 7 * (week - 1),
         zone  = factor(zone, levels = c("Green", "Amber", "Red")),
         crop  = factor(crop, levels = crops))

# ---- SECTION 4 - SCHEDULE TABLES + CHECK AGAINST THE MODEL ----
make_schedule <- function(run) {
  run$plan %>%
    left_join(select(gm_grid, crop, zone, week, gm_ha), by = c("crop", "zone", "week")) %>%
    transmute(week, date = as.Date(date), crop, zone, ha = value, gm_ha,
              total_gm = gm_ha * ha) %>%
    arrange(date, crop, zone)
}
early_sched <- make_schedule(early)
late_sched  <- make_schedule(late)

# the grid must reproduce the model's own totals
stopifnot(abs(sum(early_sched$total_gm) - early$summary$expected_gm_dollars) < 1,
          abs(sum(late_sched$total_gm)  - late$summary$expected_gm_dollars)  < 1)
cat("GM check OK: early", sum(early_sched$total_gm), " late", sum(late_sched$total_gm), "\n")

slide_table <- function(s) {
  s %>% transmute(Date = format(date, "%d-%b"), Crop = crop, Zone = zone,
                  `GM/ha x ha` = paste0(ifelse(gm_ha < 0, "-$", "$"), abs(round(gm_ha)), " x ", ha),   # NEW
                  `Total GM` = paste0(ifelse(total_gm < 0, "-$", "$"),
                                      format(abs(round(total_gm)), big.mark = ",", trim = TRUE)))   # NEW
}
print(slide_table(early_sched)); print(slide_table(late_sched))
write_csv(slide_table(early_sched), file.path(out_dir, paste0("schedule_early_", dec, ".csv")))
write_csv(slide_table(late_sched),  file.path(out_dir, paste0("schedule_late_",  dec, ".csv")))

# ---- SECTION 5 - HEATMAP ----
used <- bind_rows(mutate(early$plan, run = early_lab),
                  mutate(late$plan,  run = late_lab)) %>%
  distinct(crop, zone, week, run) %>%
  inner_join(select(gm_grid, crop, zone, week, date), by = c("crop", "zone", "week")) %>%
  mutate(zone = factor(zone, levels = c("Green", "Amber", "Red")),
         crop = factor(crop, levels = crops))

p <- ggplot(gm_grid, aes(date, zone, fill = gm_ha)) +
  geom_tile(colour = "white") +
  geom_text(aes(label = ifelse(gm_ha < 0, paste0("-$", abs(round(gm_ha))),
                               paste0("$", round(gm_ha)))), size = 4.2) +   # NEW
  geom_point(data = used, aes(date, zone, colour = run), inherit.aes = FALSE,
             shape = 21, size = 10, stroke = 1.6, fill = NA) +   # NEW
  facet_grid(crop ~ ., switch = "y") +
  scale_fill_gradientn(colours = c("#A50026", "#F46D43", "#FEE08B", "#A6D96A", "#1A9850"),
                       name = "GM ($/ha)") +
  scale_colour_manual(values = setNames(c("#1F5A99", "grey40"), c(early_lab, late_lab)),
                      name = "Cells used in plan") +
  scale_x_date(breaks = sort(unique(gm_grid$date)), date_labels = "%d %b") +
  scale_y_discrete(limits = c("Red", "Amber", "Green")) +
  labs(title = paste0("Sowing decision - gross margin ($/ha), ", dec, ", ", rule),
       x = "Sowing week (start date)", y = NULL) +
  theme_minimal(base_size = 16) +   # NEW
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        strip.placement = "outside", strip.text.y.left = element_text(angle = 0, face = "bold"),
        panel.grid = element_blank(),
        legend.position = "bottom",
        legend.key.width = unit(2.5, "cm"))   # NEW

ggsave(file.path(out_dir, paste0("gm_heatmap_", dec, ".png")), p,
       width = 12, height = 8.5, dpi = 200)   # NEW
p


