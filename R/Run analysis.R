# RUN THE ANALYSIS ======================================================
# Reuse loaded parquet objects -> analyse -> render -> open report.
# Use RStudio's Source button, or run this single command at the > prompt:
# source("R/Run analysis.R", encoding = "UTF-8")
# If the console shows +, press Esc first to cancel the unfinished command.
# Refresh changed extracts explicitly: run_maternity_project(refresh_data = TRUE)
# Run investigations separately: source("R/QA.R")

run_maternity_project <- function(refresh_data = FALSE) {
  run_started <- proc.time()[["elapsed"]]
  progress <- function(text) {
    message(sprintf("[%s | %.0fs] %s", format(Sys.time(), "%H:%M:%S"),
      proc.time()[["elapsed"]] - run_started, text))
    flush.console()
  }
  progress("Starting maternity report...")
  # GENERAL SETUP -------------------------------------------------------
  if (!file.exists("R/Maternity analysis.R") || !file.exists("index.qmd"))
    stop("Open BBCS_maternity and run from the project root.")
  project_root <- normalizePath(".", winslash = "/", mustWork = TRUE)
  previous_options <- options(warn = 1, maternity.run_id = NULL)
  on.exit(options(previous_options), add = TRUE)

  # Clear previous inspection objects before preparing this run's results.
  inspection_names <- c("projection_master", "projection_master_backtest",
    "projection_master_dictionary", "delivery_proportions", "booking_proportions",
    "ons_modifications", "private_nhs_modifications", "booking_modifications")
  present <- intersect(inspection_names, ls(envir = .GlobalEnv))
  if (length(present)) rm(list = present, envir = .GlobalEnv)

  # Clear prepared data, keeping the last HTML until its replacement is ready.
  progress("Preparing output files...")
  output_files <- c(".ons_exploration.rds", ".patient_flows.rds",
    ".delivery_geography.rds", ".projections.rds", ".demo_sankeys.rds",
    ".los_additional_analysis.rds")
  generated_paths <- c(output_files, ".analysis_run.rds")
  checked_paths <- c(generated_paths, "_site")
  for (item in checked_paths[file.exists(checked_paths)]) {
    resolved <- normalizePath(item, winslash = "/", mustWork = TRUE)
    if (!startsWith(tolower(resolved), paste0(tolower(project_root), "/")))
      stop("Generated output is outside the project: ", item)
  }
  unlink(generated_paths, recursive = TRUE)
  if (any(file.exists(generated_paths)))
    stop("Could not clear previous outputs. Close open report files and retry.")
  prepared <- FALSE
  on.exit({
    if (!prepared) unlink(generated_paths, recursive = TRUE)
  }, add = TRUE)
  started_at <- format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")
  run_id <- paste("analysis", format(Sys.time(), "%Y%m%dT%H%M%OS6"), Sys.getpid(), sep = "-")
  options(maternity.run_id = run_id)
  run_info <- list(run_id = run_id, status = "running",
    started_at = started_at, output_files = output_files)
  saveRDS(run_info, ".analysis_run.rds")

  # 1. LOAD PARQUETS ONCE PER SESSION, OR WHEN EXPLICITLY REFRESHED --------
  # These are the inputs used by the report; standalone matrix tables are not.
  parquet_objects <- c("final_cohort_2326", "total_births_by_LA_2326", "demographics",
    "maternity_beddays")
  inputs_loaded <- all(vapply(parquet_objects, exists, logical(1),
    envir = .GlobalEnv, inherits = FALSE))
  if (refresh_data || !inputs_loaded) {
    progress("Reading Sarah's parquet files...")
    source("R/Read parquet files from azure.R", local = .GlobalEnv)
  } else {
    progress("Using parquet objects already loaded in this R session.")
  }

  # 2. PREPARE THE ANALYSIS ----------------------------------------------
  # ONS / MSDS exploration, projections, charts and tables.
  progress("Preparing analysis, charts and tables...")
  suppressPackageStartupMessages(source("R/Maternity analysis.R", local = .GlobalEnv, encoding = "UTF-8"))
  progress("Preparing demographic charts...")
  source("R/Demo Sankeys.R", local = .GlobalEnv, encoding = "UTF-8")
  progress("Analysis and demographic charts prepared.")
  progress("Preparing length-of-stay charts...")
  source("R/LOS Additional Analysis.R", local = .GlobalEnv, encoding = "UTF-8")
  # The input-loading step above also loads/refreshes maternity_beddays.
  run_los_additional_analysis()

  # Do not start a lengthy render with a missing or stale LOS output.
  missing_outputs <- output_files[!file.exists(output_files)]
  if (length(missing_outputs))
    stop("Analysis did not create required output: ", paste(missing_outputs, collapse = ", "))
  los_check <- read_report_rds(".los_additional_analysis.rds", run_id)
  if (!identical(los_check$version, "los-v10") || length(los_check$charts) != 9L ||
      length(los_check$cdf_charts) != 9L || length(los_check$band_charts) != 9L ||
      length(los_check$box_plots) != 2L || length(los_check$weekly_count_charts) != 9L ||
      length(los_check$recording$pooled_panels) != 2L || length(los_check$recording$trend_panels) != 2L ||
      is.null(los_check$recording$null_table))
    stop("LOS preparation did not create all six chart subsections.")

  # 3. MARK THE SAVED ANALYSIS READY -------------------------------------
  # save_report_rds attaches run metadata during the original write.
  run_info$status <- "prepared"
  saveRDS(run_info, ".analysis_run.rds")
  prepared <- TRUE

  # 4. RENDER THE REPORT -------------------------------------------------
  # Build in a temporary folder and report is put in  _site.
  quarto <- Sys.which("quarto")
  if (!nzchar(quarto)) stop("Quarto was not found. Install/configure Quarto before running.")
  render_folder <- tempfile("maternity-report-")
  dir.create(render_folder)
  render_folder <- normalizePath(render_folder, winslash = "/", mustWork = TRUE)
  temporary_root <- normalizePath(tempdir(), winslash = "/", mustWork = TRUE)
  if (!startsWith(tolower(render_folder), paste0(tolower(temporary_root), "/")))
    stop("Unexpected temporary report folder.")
  on.exit(unlink(render_folder, recursive = TRUE), add = TRUE)
  progress("Copying inputs for rendering...")
  render_inputs <- c("index.qmd", "_quarto.yml", "_brand.yml", "styles.css",
    "R", "data", "config", "assets", output_files, ".analysis_run.rds")
  if (!all(file.copy(render_inputs, render_folder, recursive = TRUE)))
    stop("Could not copy the report inputs into the temporary folder.")
  if (!file.exists(file.path(render_folder, ".los_additional_analysis.rds")))
    stop("LOS output was not copied into the render folder.")
  saveRDS(run_info, file.path(render_folder, ".analysis_run.rds"))
  progress("Rendering report...")
  # Stream Quarto output to the console; a locked project log must not prevent
  # rendering or mask the original error when reporting a failed render.
  setwd(render_folder)
  status <- tryCatch(system2(quarto, c("render", "index.qmd"),
    stdout = "", stderr = "", wait = TRUE),
    error = function(e) stop("Could not run Quarto: ", conditionMessage(e),
      ". Prepared results are saved.", call. = FALSE),
    finally = setwd(project_root))
  rendered_site <- file.path(render_folder, "_site")
  if (status != 0L || !file.exists(file.path(rendered_site, "index.html"))) {
    stop('Report rendering failed; see the Quarto messages above in the console. Prepared results are saved. ',
      'To retry rendering only, run system2(Sys.which("quarto"), c("render", "index.qmd")).',
      call. = FALSE)
  }
  progress("Checking the rendered report's disclosure controls...")
  audit_disclosure_html(file.path(rendered_site, "index.html"))
  progress("Saving the finished HTML site...")
  if (!file.copy(rendered_site, project_root, recursive = TRUE, overwrite = TRUE) ||
      !file.exists("_site/index.html")) stop("Could not save the finished report.")
  saveRDS(run_info, ".analysis_run.rds")

  # 5. SHOW THE COMPLETED OBJECTS IN RSTUDIO ------------------------------
  projections <- get("first_draft_projections", envir = .GlobalEnv)
  projection_master <<- projections$master
  projection_master_backtest <<- projections$backtest$baseline$master
  projection_master_dictionary <<- projections$master_dictionary
  delivery_proportions <<- projections$delivery_proportions
  booking_proportions <<- projections$booking_proportions
  ons_modifications <<- projections$ons_modifications
  private_nhs_modifications <<- projections$private_nhs$pooled
  booking_modifications <<- projections$allocation_tables$calibration
  progress("Report ready: _site/index.html; opening in your browser...")

  # 6. OPEN THE FINISHED REPORT ------------------------------------------
  # Use the current RStudio / default browser setting 
  report_file <- normalizePath("_site/index.html", winslash = "/", mustWork = TRUE)
  tryCatch(
    utils::browseURL(report_file),
    error = function(e) message("Report saved; browser could not open. Open _site/index.html.")
  )
  invisible(NULL)
}

# RUN ALL STEPS ---------------------------------------------------------
run_maternity_project()
