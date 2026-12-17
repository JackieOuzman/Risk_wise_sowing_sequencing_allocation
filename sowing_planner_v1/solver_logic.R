# ===============================================================================
# SOLVER LOGIC — callable version of the sowing schedule MILP model
# ===============================================================================
library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)
library(ompr)
library(ompr.roi)
library(ROI.plugin.glpk)
library(rlang)
library(purrr)

PROGRAM_END_DATE <- as.Date("2026-06-15")   # NEW: last sowing day of the program (the last window is shorter than 7 days)

run_sowing_model <- function(params, progress_callback = NULL) {
  
  # --- Grain prices and variable costs (fixed, not user-editable yet) ------
  grain_price <- setNames(grain_price_table[[params$price_scenario]], grain_price_table$crop)
  
  deciles_to_run <- c("D1-3", "D4-6", "D7-9")
  
  # --- Make sure the output folder actually exists --------------------------
  if (!dir.exists(params$output_folder)) {
    dir.create(params$output_folder, recursive = TRUE)
  }
  
  # ===========================================================================
  # CALENDAR, INDEX SETS, CAPACITY
  # ===========================================================================
  yield_windows <- read_excel(params$yield_file_path, sheet = "Yield data long format") %>%  # NEW
    distinct(week = `week of sowing program window`, date = as.Date(sowing_window)) %>%      # NEW
    arrange(week)                                                                            # NEW
  window_date <- yield_windows$date                                                          # NEW
  window_week <- yield_windows$week                                                          # NEW
  step_days <- median(as.numeric(diff(window_date)))                                         # NEW
  window_days <- pmin(step_days, as.numeric(PROGRAM_END_DATE - window_date) + 1)   # NEW: last window = 6 days
  cat("Windows:", length(window_date), "| days each:", paste(window_days, collapse = " "), "\n")   # NEW
  
  sowing_calendar <- data.frame(date = window_date, week = window_week, days = window_days)
  active_calendar <- sowing_calendar[sowing_calendar$date >= params$program_start_date, ]
  
  zone_ha <- params$zone_pct * params$cropping_area_ha
  
  all_targets <- c(params$crop_targets, params$legume_targets)
  active_crops <- names(all_targets[all_targets > 0])
  crop_targets_final <- all_targets[active_crops]
  
  capacity_vec <- params$daily_capacity_ha * active_calendar$days
  names(capacity_vec) <- active_calendar$week
  
  crops <- active_crops
  zones <- c("Green", "Amber", "Red")
  weeks <- active_calendar$week
  
  n_crops <- length(crops)
  n_zones <- length(zones)
  n_weeks <- length(weeks)
  
  # --- Feasibility check (should already be feasible if the Shiny check passed,
  #     but this is the same safety net as the standalone script) -------------
  total_capacity <- sum(capacity_vec)
  total_target <- sum(crop_targets_final)
  
  if (total_capacity < total_target) {
    return(list(
      status = "infeasible",
      message = paste0("Not enough sowing capacity: ", total_capacity,
                       " ha available, ", total_target, " ha required.")
    ))
  }
  
  yield_long <- read_excel(params$yield_file_path, sheet = "Yield data long format")
  if ("sowing_rule" %in% names(yield_long)) {                                          # NEW
    stopifnot(!is.null(params$sowing_rule))                                            # NEW
    yield_long <- filter(yield_long, sowing_rule == params$sowing_rule)                # NEW
    cat("Sowing rule:", params$sowing_rule, "| rows:", nrow(yield_long), "\n")         # NEW
  }                                                                                    # NEW
  
  cat("Reading yield file:", params$yield_file_path, "\n")
  cat("Setup complete. n_crops =", n_crops, "| n_zones =", n_zones, "| n_weeks =", n_weeks, "\n")
  
  # ===========================================================================
  # MAIN LOOP
  # ===========================================================================
  all_results <- list()
  run_summary <- data.frame()
  
  for (target_decile in deciles_to_run) {
    
    if (!is.null(progress_callback)) {
      progress_callback(target_decile, stage = "starting")
    }
    
    cat("\n=== Solving for decile:", target_decile, "===\n")
    yield_d_step <- yield_long %>%
      filter(decile_band == target_decile,
             crop %in% active_crops,
             `week of sowing program window` %in% active_calendar$week) %>%
      mutate(crop_zone = paste(crop, frost_zone)) %>%
      select(crop_zone, week = `week of sowing program window`, yield_t_per_ha)
    
    yield_matrix <- yield_d_step %>%
      pivot_wider(names_from = week, values_from = yield_t_per_ha) %>%
      as.data.frame()
    rownames(yield_matrix) <- yield_matrix$crop_zone
    yield_matrix <- as.matrix(yield_matrix[, -1])
    
    yield_array <- array(NA_real_, dim = c(n_crops, n_zones, n_weeks))
    for (ci in 1:n_crops) for (zi in 1:n_zones) for (wi in 1:n_weeks) {
      yield_array[ci, zi, wi] <- yield_matrix[paste(crops[ci], zones[zi]), as.character(weeks[wi])]
    }
    
   
    
    if (sum(is.na(yield_array)) > 0) stop(paste("Missing yield lookups for", target_decile))
    
    var_cost_decile <- setNames(variable_cost_table[[target_decile]], variable_cost_table$crop)
    
    gm_array <- array(NA_real_, dim = c(n_crops, n_zones, n_weeks))
    for (ci in 1:n_crops) for (zi in 1:n_zones) for (wi in 1:n_weeks) {
      gm_array[ci, zi, wi] <- yield_array[ci, zi, wi] * grain_price[crops[ci]] - var_cost_decile[crops[ci]]
    }
    
    objective_array <- if (params$optimise_for == "gm") gm_array else yield_array
    
    # --- Build a FRESH model -------------------------------------------------
    model <- MILPModel() %>%
      add_variable(ha[c, z, w], c = 1:n_crops, z = 1:n_zones, w = 1:n_weeks, type = "continuous", lb = 0) %>%
      add_variable(active[c, w], c = 1:n_crops, w = 1:n_weeks, type = "binary") %>%
      add_variable(start[c, w], c = 1:n_crops, w = 1:n_weeks, type = "continuous", lb = 0) %>%
      add_constraint(sum_expr(ha[c, z, w], z = 1:n_zones) <= capacity_vec[w] * active[c, w],
                     c = 1:n_crops, w = 1:n_weeks) %>%
      add_constraint(sum_expr(ha[c, z, w], c = 1:n_crops, z = 1:n_zones) <= capacity_vec[w],
                     w = 1:n_weeks) %>%
      add_constraint(start[c, 1] >= active[c, 1], c = 1:n_crops) %>%
      add_constraint(start[c, w] >= active[c, w] - active[c, w - 1], c = 1:n_crops, w = 2:n_weeks) %>%
      add_constraint(sum_expr(start[c, w], w = 1:n_weeks) <= 1, c = 1:n_crops) %>%
      add_constraint(sum_expr(active[c, w], c = 1:n_crops) <= 2, w = 1:n_weeks) %>%
      add_constraint(sum_expr(ha[c, z, w], z = 1:n_zones, w = 1:n_weeks) == crop_targets_final[c],
                     c = 1:n_crops) %>%
      add_constraint(sum_expr(ha[c, z, w], c = 1:n_crops, w = 1:n_weeks) <= zone_ha[z], z = 1:n_zones)
    
    # --- Check 5: built explicitly with real loop indices ---------------------
    for (c1 in 1:n_crops) {
      for (c2 in 1:n_crops) {
        if (c1 == c2) next
        for (w in 1:n_weeks) {
          cum_ha_terms <- list()
          for (ww in 1:w) for (z in 1:n_zones) {
            cum_ha_terms[[length(cum_ha_terms) + 1]] <- expr(ha[!!c1, !!z, !!ww])
          }
          cum_ha_expr <- Reduce(function(a, b) expr(!!a + !!b), cum_ha_terms)
          
          cum_start_terms <- list()
          for (www in 1:w) {
            cum_start_terms[[length(cum_start_terms) + 1]] <- expr(start[!!c1, !!www])
          }
          cum_start_expr <- Reduce(function(a, b) expr(!!a + !!b), cum_start_terms)
          
          target_val <- crop_targets_final[c1]
          
          constraint_expr <- expr(
            !!cum_ha_expr >= !!target_val * (start[!!c2, !!w] + !!cum_start_expr - 1)
          )
          
          model <- inject(add_constraint(model, !!constraint_expr))
        }
      }
    }
    
    if (length(params$red_zone_excluded_crop) > 0) {
      model <- model %>%
        add_constraint(ha[c, z, w] == 0, c = 1:n_crops, z = 1:n_zones, w = 1:n_weeks,
                       zones[z] == "Red", crops[c] %in% params$red_zone_excluded_crop)
    }
    
    terms_expr <- list()
    for (ci in 1:n_crops) for (zi in 1:n_zones) for (wi in 1:n_weeks) {
      coef <- objective_array[ci, zi, wi]
      terms_expr[[length(terms_expr) + 1]] <- expr(!!coef * ha[!!ci, !!zi, !!wi])
    }
    obj_expr <- reduce(terms_expr, function(a, b) expr(!!a + !!b))
    
    model <- inject(set_objective(model, !!obj_expr, sense = "max"))
    
    # --- Solve --------------------------------------------------------------
    result <- solve_model(model, with_ROI(solver = "glpk", verbose = FALSE))
    cat("Status:", result$status, "| Objective:", result$objective_value, "\n")
    
    if (result$status != "success") { cat("SKIPPING", target_decile, "\n"); next }
    
    if (!is.null(progress_callback)) {
      progress_callback(target_decile, stage = "solved")
    }
    
    ha_solution <- get_solution(result, ha[c, z, w])
    ha_solution$crop <- crops[ha_solution$c]
    ha_solution$zone <- zones[ha_solution$z]
    ha_solution$week <- weeks[ha_solution$w]
    
    ha_solution$value[ha_solution$value < 1e-6] <- 0
    
    total_expected_yield <- sum(sapply(1:nrow(ha_solution), function(i) {
      yield_array[ha_solution$c[i], ha_solution$z[i], ha_solution$w[i]] * ha_solution$value[i]
    }))
    total_expected_gm <- sum(sapply(1:nrow(ha_solution), function(i) {
      gm_array[ha_solution$c[i], ha_solution$z[i], ha_solution$w[i]] * ha_solution$value[i]
    }))
    cat(target_decile, "— Expected yield:", total_expected_yield, "t | Expected GM: $", total_expected_gm, "\n")
    
    sowing_plan <- ha_solution[ha_solution$value > 1e-6, c("crop", "zone", "week", "value")]
    sowing_plan <- sowing_plan[order(sowing_plan$crop, sowing_plan$week), ]
    sowing_plan_dated <- sowing_plan %>% left_join(active_calendar[, c("week", "date")], by = "week")
    
    write.csv(sowing_plan_dated,
              file.path(params$output_folder, paste0(params$simulation_name, "_sowing_plan_", target_decile, ".csv")),
              row.names = FALSE)
    
    zone_summary <- sowing_plan_dated %>%
      group_by(week, date, zone) %>%
      summarise(entry = paste0(crop, ": ", value, " ha", collapse = " + "), .groups = "drop")
    
    weekly_table <- zone_summary %>%
      pivot_wider(names_from = zone, values_from = entry) %>%
      arrange(week)
    
    write.csv(weekly_table,
              file.path(params$output_folder, paste0(params$simulation_name, "_sowing_sequence_", target_decile, ".csv")),
              row.names = FALSE)
    
    crop_check <- sowing_plan %>%
      group_by(crop) %>%
      summarise(ha_sown = sum(value), .groups = "drop")
    
    crop_wide <- as.data.frame(t(setNames(crop_check$ha_sown, crop_check$crop)))
    
    run_row <- data.frame(
      simulation_name = params$simulation_name,
      decile = target_decile,
      site_name = params$site_name,
      cropping_area_ha = params$cropping_area_ha,
      daily_capacity_ha = params$daily_capacity_ha,
      program_start_date = as.character(params$program_start_date),
      zone_green_ha = zone_ha["Green"],
      zone_amber_ha = zone_ha["Amber"],
      zone_red_ha = zone_ha["Red"],
      red_zone_excluded_crop = if (length(params$red_zone_excluded_crop) == 0) "None" else paste(params$red_zone_excluded_crop, collapse = ", "),
      
      total_ha_sown = sum(sowing_plan$value),
      optimise_for = params$optimise_for,
      price_scenario = params$price_scenario,
      expected_yield_t = total_expected_yield,
      expected_gm_dollars = total_expected_gm
    )
    
    run_row <- cbind(run_row, crop_wide)
    run_summary <- bind_rows(run_summary, run_row)
    
    all_results[[target_decile]] <- list(sowing_plan = sowing_plan_dated, objective = result$objective_value)
  }
  
  # ===========================================================================
  # SAVE COMBINED SUMMARY
  # ===========================================================================
  write.csv(run_summary,
            file.path(params$output_folder, paste0(params$simulation_name, "_run_summary.csv")),
            row.names = FALSE)
  write.csv(grain_price_table,
            file.path(params$output_folder, paste0(params$simulation_name, "_grain_prices.csv")),
            row.names = FALSE)
  write.csv(variable_cost_table,
            file.path(params$output_folder, paste0(params$simulation_name, "_variable_costs.csv")),
            row.names = FALSE)
  
  optimise_label <- if (params$optimise_for == "gm") "Gross Margin" else "Yield"
  red_zone_label <- if (length(params$red_zone_excluded_crop) == 0) "None" else paste(params$red_zone_excluded_crop, collapse = ", ")
  
  crop_summary <- paste(names(crop_targets_final), crop_targets_final, sep = "=", collapse = ", ")
  
  run_description <- paste0(
    "Simulation: ", params$simulation_name, "\n",
    "Site: ", params$site_name, "\n",
    "Cropping area: ", params$cropping_area_ha, " ha | Daily capacity: ", params$daily_capacity_ha, " ha/day\n",
    "Zone split: Green ", params$zone_pct["Green"] * 100, "% / Amber ", params$zone_pct["Amber"] * 100,
    "% / Red ", params$zone_pct["Red"] * 100, "%\n",
    "Crop targets (ha): ", crop_summary, "\n",
    "Red-zone excluded crop: ", red_zone_label, "\n",
    "Program start date: ", as.character(params$program_start_date), "\n",
    "Optimising for: ", optimise_label, "\n",
    "Price scenario: ", params$price_scenario, "\n",
    "Yield input file: ", basename(params$yield_file_path), "\n",                      # NEW
    "Sowing rule: ", if ("sowing_rule" %in% names(yield_long)) params$sowing_rule else "not applicable", "\n"   # NEW
  )
  
  writeLines(run_description, file.path(params$output_folder, paste0(params$simulation_name, "_run_description.txt")))
  
  return(list(
    status = "success",
    run_summary = run_summary,
    all_results = all_results,
    output_folder = params$output_folder,
    grain_price_table = grain_price_table,
    variable_cost_table = variable_cost_table,
    run_description = run_description,
    window_date = window_date,
    window_days = window_days                                                          # NEW
  ))
}