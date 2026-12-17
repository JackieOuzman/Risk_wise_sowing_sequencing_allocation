# ===============================================================================
# SOWING SCHEDULE PLANNER — SHINY APP (skeleton)
# ===============================================================================
library(shiny)
#install.packages("gt")
library(gt)
library(scales)

source("solver_logic.R")
source("report_logic.R")
source("price_cost_data.R")

MAX_TARGET_CROPS <- 6  # solver's sequencing constraint scales ~crops² × weeks² — revisit if this changes
sanitize_crop_id <- function(crop) make.names(crop)


# ===============================================================================
# UI
# ===============================================================================
ui <- navbarPage(
  title = "Sowing Schedule Planner",
  fillable = FALSE,
  
  header = div(
    style = "background-color:#fff3cd; color:#664d03; border:1px solid #ffecb5;
             padding:8px 15px; margin-bottom:10px; text-align:center;",
    strong("⚠ Under development – for testing only."),
    " Results have not been validated and should not be used for decision-making."
  ),
  
  # --- TAB 1: GUIDE -------------------------------------------------------------
  tabPanel(
    "Guide",
    h2("User Guide & Model Documentation"),
    downloadButton("download_guide", "Download guide (.docx)"),
    br(), br(),
    tags$iframe(style = "height:85vh; width:100%; border:none;",
                src = "sowing_planner_guide.pdf")
  ),
  
  # --- TAB 2: INPUT DATA --------------------------------------------------------
  tabPanel(
    "Input Data",
    h2("Input Data"),
    
    h3("Files"),
    selectInput("yield_file_choice", "Yield input file",
                choices = c("Baseline (weekly)" = "EP_yld_long_format_weekly.xlsx",    # NEW
                            # (old 10-day file removed: it has a different sowing calendar)
                            # (mock/test file removed: it has a different sowing calendar)
                            "Upload my own file..." = "custom")),
    conditionalPanel(
      condition = "input.yield_file_choice == 'custom'",
      fileInput("yield_file_upload", "Upload yield file (.xlsx)", accept = ".xlsx")
    ),
    textOutput("yield_file_display"),
    br(),                                                                              # NEW
    uiOutput("sowing_rule_ui"),                                                        # NEW
    
    h3("Economics"),
    fluidRow(
      column(12, selectInput("price_scenario", "Grain price scenario",
                             choices = c("Low", "Average", "High"),
                             selected = "Average"))
    ),
    
    textOutput("crop_price_cost_check"),
    h3("Grain prices and variable costs"),
    
    tableOutput("price_cost_table_display"),
    
    h3("Yield heatmap"),
    uiOutput("heatmap_crop_ui"),
    gt_output("yield_heatmap")
  ),
  
  # --- TAB 3: SETUP -----------------------------------------------------------
  tabPanel(
    "Setup",
    h2("Setup"),
    fluidRow(
      column(3, textInput("site_name", "Site name", value = "Lock, Eyre Peninsula")),
      column(3, textInput("simulation_name", "Simulation name", value = "baseline_v1")),
      column(3, numericInput("cropping_area_ha", "Cropping area (ha)", value = 1000, min = 0)),
      column(3, selectInput("optimise_for", "Optimise for",
                            choices = c("Yield" = "yield", "Gross Margin" = "gm"),
                            selected = "yield"))
    ),
    
    fluidRow(
      column(8, numericInput("daily_capacity_ha", "Daily sowing capacity (ha/day)", value = 15, min = 0)),
      column(4, style = "margin-top: 25px;",
             tags$a("ℹ More info", href = "capacity_guidance.pdf", target = "_blank",
                    class = "btn btn-default btn-sm"))
    ),
    
    fluidRow(
      column(8, h3("Frost zone split (%)")),
      column(4, style = "margin-top: 15px;",
             tags$a("ℹ More info", href = "zone_guidance.pdf", target = "_blank",
                    class = "btn btn-default btn-sm"))
    ),
    
    fluidRow(
      column(4, numericInput("zone_green_pct", "Green %", value = 60, min = 0, max = 100)),
      column(4, numericInput("zone_amber_pct", "Amber %", value = 20, min = 0, max = 100)),
      column(4, numericInput("zone_red_pct", "Red %", value = 20, min = 0, max = 100))
    ),
    textOutput("zone_pct_check"),
    
    
    
    h3("Crop targets (ha)"),
    uiOutput("target_crop_selection_ui"),
    uiOutput("target_crop_ha_ui"),
    
    
    h3("Legumes (choose up to 2)"),
    fluidRow(
      column(6, uiOutput("legume1_crop_ui")),
      column(6, numericInput("legume1_ha", "Legume 1 area (ha)", value = 0, min = 0))
    ),
    fluidRow(
      column(6, uiOutput("legume2_crop_ui")),
      column(6, numericInput("legume2_ha", "Legume 2 area (ha)", value = 0, min = 0))
    ),
    
    textOutput("crop_total_check"),
    
    uiOutput("red_zone_crop_ui"),
    
    h3("Program start date"),
    dateInput("program_start_date", "Start date",
              value = "2026-04-01",
              min = "2026-04-01", max = "2026-06-10"),
    textOutput("feasibility_check"),
    
    verbatimTextOutput("setup_check"),
    
    hr(),
    actionButton("run_btn", "Run simulation", class = "btn-primary btn-lg"),
    verbatimTextOutput("run_check")
  ),
  
  # --- TAB 4: REPORT -----------------------------------------------------------
  tabPanel(
    "Report",
    h2("Report"),
    downloadButton("download_report", "Download report + data (.zip)"),
    br(), br(),
    verbatimTextOutput("run_description_display"),
    plotOutput("report_plot", height = "900px")
  ),
  
  # --- TAB 5: COMPARE ----------------------------------------------------------
  tabPanel(
    "Compare",
    h2("Compare"),
    fileInput("compare_uploads", "Upload simulation bundle(s) (.zip)",
              multiple = TRUE, accept = ".zip"),
    radioButtons("compare_metric", "Compare by",
                choices = c("Expected yield" = "expected_yield_t",
                           "Expected GM" = "expected_gm_dollars"),
                selected = "expected_yield_t", inline = TRUE),
    plotOutput("compare_plot"),
    tableOutput("compare_table"),
    h3("Run descriptions"),
    verbatimTextOutput("compare_descriptions")
  )
)
# ===============================================================================
# SERVER
# ===============================================================================
server <- function(input, output, session) {
  
  model_result <- reactiveVal(NULL)
  
  yield_file_current <- reactive({
    if (input$yield_file_choice == "custom") {
      req(input$yield_file_upload)
      input$yield_file_upload$datapath
    } else {
      input$yield_file_choice
    }
  })
  
  output$heatmap_crop_ui <- renderUI({
    choices <- all_crops_list()
    req(length(choices) > 0)
    selectInput("heatmap_crop", "Crop", choices = choices, selected = choices[1])
  })
  
  crop_metadata <- reactive({
    req(yield_file_current())
    yield_long <- read_excel(yield_file_current(), sheet = "Yield data long format")
    distinct(yield_long, crop, `Crop type`)
  })
  
  target_crops <- reactive({
    req(crop_metadata())
    sort(crop_metadata()$crop[crop_metadata()$`Crop type` == "target crop"])
  })
  
  legume_crops <- reactive({
    req(crop_metadata())
    sort(crop_metadata()$crop[crop_metadata()$`Crop type` == "legume crop"])
  })
  
  output$target_crop_selection_ui <- renderUI({
    choices <- target_crops()
    req(length(choices) > 0)
    selectizeInput("target_crop_selection",
                   paste0("Select target crops (choose up to ", MAX_TARGET_CROPS, ")"),
                   choices = choices,
                   selected = choices[seq_len(min(length(choices), MAX_TARGET_CROPS))],
                   multiple = TRUE,
                   options = list(maxItems = MAX_TARGET_CROPS))
  })
  
  all_crops_list <- reactive({
    req(crop_metadata())
    sort(crop_metadata()$crop)
  })
  
  target_crop_ha_values <- reactive({
    crops <- input$target_crop_selection
    req(length(crops) > 0)
    ids <- paste0("target_ha_", sanitize_crop_id(crops))
    vals <- lapply(ids, function(id) input[[id]])
    req(all(!sapply(vals, is.null)))
    setNames(unlist(vals), crops)
  })
  
  output$zone_pct_check <- renderText({
    total_pct <- input$zone_green_pct + input$zone_amber_pct + input$zone_red_pct
    if (total_pct == 100) {
      paste0("✓ Zones sum to 100%")
    } else {
      paste0("✗ Zones sum to ", total_pct, "% — must equal 100%")
    }
  })
  
  output$target_crop_ha_ui <- renderUI({
    crops <- input$target_crop_selection
    req(length(crops) > 0)
    
    col_width <- max(floor(12 / length(crops)), 2)
    
    inputs <- lapply(crops, function(crop) {
      column(col_width,
             numericInput(paste0("target_ha_", sanitize_crop_id(crop)), crop, value = 0, min = 0))
    })
    fluidRow(inputs)
  })
  
  output$legume1_crop_ui <- renderUI({
    choices <- legume_crops()
    req(length(choices) > 0)
    selectInput("legume1_crop", "Legume 1", choices = choices)
  })
  
  output$legume2_crop_ui <- renderUI({
    remaining_choices <- setdiff(legume_crops(), input$legume1_crop)
    selectInput("legume2_crop", "Legume 2", choices = remaining_choices)
  })
  
  
  output$crop_total_check <- renderText({
    req(target_crop_ha_values())
    total_crop_ha <- sum(target_crop_ha_values()) + input$legume1_ha + input$legume2_ha
    if (total_crop_ha == input$cropping_area_ha) {
      paste0("✓ Crop targets sum to ", total_crop_ha, " ha, matching cropping area")
    } else if (total_crop_ha < input$cropping_area_ha) {
      paste0("Crop targets sum to ", total_crop_ha, " ha — ",
             input$cropping_area_ha - total_crop_ha, " ha of the farm left unallocated")
    } else {
      paste0("✗ Crop targets sum to ", total_crop_ha, " ha — exceeds cropping area (",
             input$cropping_area_ha, " ha) by ", total_crop_ha - input$cropping_area_ha, " ha")
    }
  })
  
  output$red_zone_crop_ui <- renderUI({
    req(target_crop_ha_values())
    all_crops <- target_crop_ha_values()
    all_crops[input$legume1_crop] <- input$legume1_ha
    all_crops[input$legume2_crop] <- input$legume2_ha
    
    active_crops <- names(all_crops[all_crops > 0])
    
    selectizeInput("red_zone_excluded_crop", "Crops excluded from Red zone (choose up to 2)",
                   choices = active_crops, multiple = TRUE,
                   options = list(maxItems = 2, placeholder = "None — leave empty to allow all crops"))
  })
  
  output$yield_file_display <- renderText({
    if (input$yield_file_choice == "custom") {
      req(input$yield_file_upload)
      paste0("Using uploaded file: ", input$yield_file_upload$name)
    } else {
      paste0("Using: ", input$yield_file_choice)
    }
  })
  
 
  
  window_dates <- reactive({                                                           # NEW
    req(yield_file_current())                                                          # NEW
    yield_long <- read_excel(yield_file_current(), sheet = "Yield data long format")   # NEW
    sort(unique(as.Date(yield_long$sowing_window)))                                    # NEW
  })                                                                                   # NEW
  
  observeEvent(window_dates(), {                                                       # NEW
    dates <- window_dates()                                                            # NEW
    updateDateInput(session, "program_start_date",                                     # NEW
                    value = min(dates), min = min(dates), max = max(dates))            # NEW
  })                                                                                   # NEW
  
  output$feasibility_check <- renderText({
    window_date <- window_dates()                                                      # NEW
    window_days <- pmin(median(as.numeric(diff(window_date))), as.numeric(PROGRAM_END_DATE - window_date) + 1)   # NEW: last window = 6 days
    
    active_days <- window_days[window_date >= input$program_start_date]
    total_capacity <- sum(input$daily_capacity_ha * active_days)
    
    req(target_crop_ha_values())
    total_target <- sum(target_crop_ha_values()) + input$legume1_ha + input$legume2_ha
    
    if (total_capacity >= total_target) {
      paste0("✓ Feasible — ", total_capacity, " ha of sowing capacity available for ",
             total_target, " ha of crop targets")
    } else {
      paste0("✗ Not feasible — only ", total_capacity, " ha of sowing capacity available, but ",
             total_target, " ha of crop targets requested (shortfall of ",
             total_target - total_capacity, " ha). Try an earlier start date or lower targets.")
    }
  })
  
  
  output$setup_check <- renderText({
    req(target_crop_ha_values())
    red_zone_display <- if (length(input$red_zone_excluded_crop) == 0) {
      "None (all crops allowed in Red zone)"
    } else {
      paste(input$red_zone_excluded_crop, collapse = ", ")
    }
    
    crop_ha_display <- paste(names(target_crop_ha_values()), target_crop_ha_values(),
                             sep = ": ", collapse = " | ")
    
    paste0("Site: ", input$site_name,
           " | Cropping area: ", input$cropping_area_ha, " ha",
           " | Daily capacity: ", input$daily_capacity_ha, " ha/day",
           " | Zones: ", input$zone_green_pct, "/", input$zone_amber_pct, "/", input$zone_red_pct, "%",
           " | ", crop_ha_display,
           " | ", input$legume1_crop, ": ", input$legume1_ha,
           " | ", input$legume2_crop, ": ", input$legume2_ha,
           " | Red-zone excluded crop: ", red_zone_display)
  })
  
  
  output$report_plot <- renderPlot({
    req(model_result())
    res <- model_result()
    req(res$status == "success")
    print(build_sowing_report(res))
  }, width = 1400, height = 900)
 
# ===============================================================================
# RUN THE APP
# ===============================================================================
  observeEvent(input$run_btn, {
    
    updateActionButton(session, "run_btn", label = "Running...")
  
    yield_file_path <- yield_file_current()
  
    red_zone_final <- if (is.null(input$red_zone_excluded_crop)) {
      character(0)
    } else {
      input$red_zone_excluded_crop
    }
  
  params <- list(
    site_name = input$site_name,
    simulation_name = input$simulation_name,
    cropping_area_ha = input$cropping_area_ha,
    daily_capacity_ha = input$daily_capacity_ha,
    zone_pct = c(Green = input$zone_green_pct / 100,
                 Amber = input$zone_amber_pct / 100,
                 Red = input$zone_red_pct / 100),
    crop_targets = target_crop_ha_values(),
    legume_targets = setNames(c(input$legume1_ha, input$legume2_ha),
                              c(input$legume1_crop, input$legume2_crop)),
    red_zone_excluded_crop = red_zone_final,
    program_start_date = input$program_start_date,
    price_scenario = input$price_scenario,
    optimise_for = input$optimise_for,
    yield_file_path = yield_file_path,
    sowing_rule = input$sowing_rule,                                                   # NEW
    output_folder = file.path(tempdir(), input$simulation_name)
  )
  
  ##############################################################################
  ### Setup tab progressing
  ##############################################################################
  
  withProgress(message = "Running simulation...", value = 0, {
    
    incProgress(0, detail = "Setting up model...")
    
    deciles_total <- 3
    
    result <- run_sowing_model(params, progress_callback = function(decile_label, stage) {
      if (stage == "starting") {
        incProgress(1 / (deciles_total * 2), detail = paste("Building", decile_label, "model..."))
      } else {
        incProgress(1 / (deciles_total * 2), detail = paste(decile_label, "solved"))
      }
    })
    
    model_result(result)
    
    if (result$status == "success") {
      report_plot <- build_sowing_report(result)
      ggsave(file.path(result$output_folder, paste0(params$simulation_name, "_report.png")),
             report_plot, width = 16, height = 9, dpi = 150)
    }
    
    output$run_check <- renderText({
      if (result$status == "success") {
        paste0("✓ Simulation complete: ", params$simulation_name, "\n",
               paste(capture.output(print(result$run_summary[, c("decile", "expected_yield_t", "expected_gm_dollars")])), collapse = "\n"),
               "\n\nFiles saved to: ", result$output_folder)
      } else {
        paste0("✗ ", result$message)
      }
    })
    
  })
  
  updateActionButton(session, "run_btn", label = "Run simulation")
  
  })
  
  ##############################################################################
  ### Report tab 
  ##############################################################################
  
  output$download_report <- downloadHandler(
    filename = function() {
      paste0(model_result()$run_summary$simulation_name[1], "_report_bundle.zip")
    },
    content = function(file) {
      res <- model_result()
      req(res$status == "success")
      
      files_to_zip <- list.files(res$output_folder, full.names = TRUE)
      
      zip::zip(zipfile = file, files = basename(files_to_zip), root = res$output_folder)
    }
  )
  
  output$run_description_display <- renderText({
    req(model_result())
    res <- model_result()
    req(res$status == "success")
    res$run_description
  })
  
  ##############################################################################
  ### Compare tab 
  ##############################################################################
  output$compare_table <- renderTable({
    req(input$compare_uploads)
    
    all_summaries <- lapply(1:nrow(input$compare_uploads), function(i) {
      zip_path <- input$compare_uploads$datapath[i]
      extract_folder <- tempfile(pattern = "compare_")
      dir.create(extract_folder)
      
      unzip(zip_path, exdir = extract_folder)
      
      summary_file <- list.files(extract_folder, pattern = "_run_summary\\.csv$", full.names = TRUE)
      req(length(summary_file) == 1)
      
      read.csv(summary_file, stringsAsFactors = FALSE)
    })
    
    combined <- bind_rows(all_summaries)[, c("simulation_name", "decile", "optimise_for",
                                             "price_scenario", "expected_yield_t", "expected_gm_dollars")]
    combined$expected_yield_t <- format(round(combined$expected_yield_t), big.mark = ",")
    combined$expected_gm_dollars <- paste0("$", format(round(combined$expected_gm_dollars), big.mark = ","))
    combined
  })
  
  output$compare_plot <- renderPlot({
    req(input$compare_uploads)
    
    all_summaries <- lapply(1:nrow(input$compare_uploads), function(i) {
      zip_path <- input$compare_uploads$datapath[i]
      extract_folder <- tempfile(pattern = "compare_")
      dir.create(extract_folder)
      unzip(zip_path, exdir = extract_folder)
      summary_file <- list.files(extract_folder, pattern = "_run_summary\\.csv$", full.names = TRUE)
      req(length(summary_file) == 1)
      read.csv(summary_file, stringsAsFactors = FALSE)
    })
    
    combined <- bind_rows(all_summaries)
    combined$decile <- factor(combined$decile, levels = c("D1-3", "D4-6", "D7-9"))
    
    y_label <- if (input$compare_metric == "expected_gm_dollars") "Expected GM ($)" else "Expected yield (t)"
    
    ggplot(combined, aes(x = decile, y = .data[[input$compare_metric]], fill = simulation_name)) +
      geom_col(position = "dodge") +
      labs(title = paste(y_label, "by decile and simulation"), x = "Decile", y = y_label, fill = "Simulation") +
      theme_minimal(base_size = 18)
  })
  
  output$compare_descriptions <- renderText({
    req(input$compare_uploads)
    
    all_descriptions <- lapply(1:nrow(input$compare_uploads), function(i) {
      zip_path <- input$compare_uploads$datapath[i]
      extract_folder <- tempfile(pattern = "compare_")
      dir.create(extract_folder)
      unzip(zip_path, exdir = extract_folder)
      desc_file <- list.files(extract_folder, pattern = "_run_description\\.txt$", full.names = TRUE)
      req(length(desc_file) == 1)
      paste(readLines(desc_file), collapse = "\n")
    })
    
    paste(all_descriptions, collapse = "\n\n=====================================\n\n")
  })
  
###############################################################################
### guide doc ################################################################
  
  output$download_guide <- downloadHandler(
    filename = function() { "sowing_planner_guide.docx" },
    content = function(file) {
      file.copy("www/sowing_planner_guide.docx", file)
    }
  )
  
  output$price_cost_table_display <- renderTable({
    combined <- grain_price_table %>% left_join(variable_cost_table, by = "crop")
    names(combined) <- c("Crop",
                         "Low ($/t)", "Average ($/t)", "High ($/t)",
                         "D1-3 ($/ha)", "D4-6 ($/ha)", "D7-9 ($/ha)")
    combined
  }, digits = 0)
  
  output$crop_price_cost_check <- renderText({
    yield_crops <- crop_metadata()$crop
    missing_price <- setdiff(yield_crops, grain_price_table$crop)
    missing_cost  <- setdiff(yield_crops, variable_cost_table$crop)
    missing_any   <- union(missing_price, missing_cost)
    
    if (length(missing_any) == 0) {
      paste0("✓ All ", length(yield_crops), " crops in the yield file have matching price and cost data")
    } else {
      paste0("✗ Missing price/cost data for: ", paste(missing_any, collapse = ", "),
             " — add these to input_commondity_variable_cost_long.csv before running")
    }
  })
  
  output$sowing_rule_ui <- renderUI({                                                  # NEW
    yield_long <- read_excel(yield_file_current(), sheet = "Yield data long format")   # NEW
    req("sowing_rule" %in% names(yield_long))                                          # NEW
    rule_order <- c("Light soil", "Medium soil", "Heavy soil", "Fixed 15 mm")          # NEW
    rules_in_file <- unique(yield_long$sowing_rule)                                    # NEW
    rules_in_file <- c(intersect(rule_order, rules_in_file),
                       setdiff(rules_in_file, rule_order))                             # NEW
    selectInput("sowing_rule", "Sowing rule (match to the site soil type)",
                choices = rules_in_file, selected = rules_in_file[1])                  # NEW
  })                                                                                   # NEW
  
  outputOptions(output, "sowing_rule_ui", suspendWhenHidden = FALSE)   # NEW: build the sowing rule dropdown even if the Input Data tab hasn't been opened
  
  output$yield_heatmap <- render_gt({
    req(input$heatmap_crop, yield_file_current())
    yield_long <- read_excel(yield_file_current(), sheet = "Yield data long format")
    if ("sowing_rule" %in% names(yield_long)) {                                        # NEW
      req(input$sowing_rule)                                                           # NEW
      yield_long <- filter(yield_long, sowing_rule == input$sowing_rule)               # NEW
    }                                                                                  # NEW
    
    heatmap_data <- yield_long %>%
      filter(crop == input$heatmap_crop) %>%
      mutate(week_label = format(as.Date(sowing_window), "%d %b"),
             month_label = format(as.Date(sowing_window), "%B"),
             decile_band = factor(decile_band, levels = c("D1-3", "D4-6", "D7-9")),
             frost_zone = factor(frost_zone, levels = c("Green", "Amber", "Red"))) %>%
      arrange(`week of sowing program window`)
    
    week_lookup <- heatmap_data %>%
      distinct(`week of sowing program window`, week_label, month_label) %>%
      arrange(`week of sowing program window`)
    week_order <- week_lookup$week_label
    
    wide <- heatmap_data %>%
      select(decile_band, frost_zone, week_label, yield_t_per_ha) %>%
      pivot_wider(names_from = week_label, values_from = yield_t_per_ha) %>%
      arrange(decile_band, frost_zone) %>%
      select(decile_band, frost_zone, all_of(week_order))
    
    tbl <- wide %>%
      gt(rowname_col = "frost_zone", groupname_col = "decile_band") %>%
      fmt_number(columns = all_of(week_order), decimals = 2)
    
    for (i in seq_len(nrow(wide))) {
      row_vals <- as.numeric(wide[i, week_order])
      tbl <- tbl %>%
        data_color(columns = all_of(week_order), rows = i,
                   colors = col_numeric(palette = c("red", "yellow", "forestgreen"),
                                        domain = range(row_vals, na.rm = TRUE)))
    }
    
    month_runs <- rle(week_lookup$month_label)
    col_pos <- 1
    for (j in seq_along(month_runs$lengths)) {
      cols_this_month <- week_order[col_pos:(col_pos + month_runs$lengths[j] - 1)]
      tbl <- tbl %>% tab_spanner(label = month_runs$values[j], columns = all_of(cols_this_month))
      col_pos <- col_pos + month_runs$lengths[j]
    }
    
    tbl
  })
 
  
  
  
}

shinyApp(ui = ui, server = server)