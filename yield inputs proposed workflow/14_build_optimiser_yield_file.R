
# ===============================================================================
# 14_build_optimiser_yield_file.R
#
# Purpose : Combine the 12 sowing-window yield files (4 sowing rules x 3 frost
#           zones) into one file in the layout used by the sowing optimiser app.
#
# Project : RiskWise early sowing - sowing optimiser yield inputs
# Author  : Jackie Ouzman
# Created : 3 December 2026
#
# Inputs  : Yield_by_sowing_window_<rule>.csv         (Green)
#           Yield_by_sowing_window_<rule>_Amber.csv
#           Yield_by_sowing_window_<rule>_Red.csv
#           Sowing rules: Fixed 15 mm, Heavy soil, Medium soil, Light soil
#
# Output  : EP_yld_long_format_weekly.xlsx
#           Sheet "Yield data long format", 3168 rows
#           (4 rules x 3 zones x 3 season types x 8 crops x 11 weeks)
#
# Notes   : - 11 weekly sowing windows, 1 April to 15 June (last is 6 days: 10 to 15 June)
#           - Season types D1-3, D4-6, D7-9 (D10 not included)
#           - sowing_window is the start date of each week (year 2026 is a label)
#           - Filter to ONE sowing_rule before using in the optimiser
# ===============================================================================

library(dplyr)
library(readr)
library(writexl)   # install.packages("writexl") if you don't have it


yield_folder <- "A:/work/RiskWise/early_sowing/Tool/Jackie_working/yield inputs proposed workflow"   # NEW

files <- list.files(yield_folder,                                                                    # NEW
                    pattern = "^Yield_by_sowing_window_(Fixed_15_mm|Heavy_soil|Medium_soil|Light_soil)(_Amber|_Red)?\\.csv$",
                    full.names = TRUE)
basename(files)                                                                                      # NEW
stopifnot(length(files) == 12)
# Read all 12 files, taking the sowing rule from each file name
all_yields <- bind_rows(lapply(files, function(f) {
  rule <- basename(f)
  rule <- sub(".*Yield_by_sowing_window_", "", rule)
  rule <- sub("(_Amber|_Red)?\\.csv$", "", rule)
  read_csv(f, show_col_types = FALSE) %>%
    mutate(sowing_rule = gsub("_", " ", rule))
}))

# Reshape to the optimiser layout
out <- all_yields %>%
  transmute(
    crop,
    frost_zone = zone,
    decile_band = season_type,
    sowing_window = as.Date("2026-04-01") + 7 * (window_no - 1),   # NEW: program starts 1 Apr
    `week of sowing program window` = window_no,
    yield_t_per_ha = round(yield_mean, 4),
    `Crop type` = if_else(crop %in% c("Beans", "Lentils", "Lupins", "Peas"),
                          "legume crop", "target crop"),
    sowing_rule
  ) %>%
  mutate(`For look up` = paste(crop, frost_zone, `week of sowing program window`,
                               decile_band, sowing_rule),
         .before = 1) %>%
  arrange(sowing_rule, `week of sowing program window`, crop,
          factor(frost_zone, levels = c("Green", "Amber", "Red")), decile_band)

write_xlsx(list("Yield data long format" = out),
           file.path(yield_folder, "EP_yld_long_format_weekly.xlsx"))

# Quick check
nrow(out)
count(out, sowing_rule)
sum(is.na(out$yield_t_per_ha))
range(out$sowing_window)
sort(unique(out$crop))
