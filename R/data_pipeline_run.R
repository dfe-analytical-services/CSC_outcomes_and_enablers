# **** Run the data pipeline ****

# Please refer to the pipeline documentation found at www.XXXXXXX.tbc
# The section below within the IF statement should be run step by step

if (TRUE == FALSE) {
  # this IF statement is to prevent the following block of code from running if sourced
  
  # BEGIN PIPELINE ----
  
  ## 1. First it is necessary to clear the environment and source all of the functions in this file -----
  rm(list = ls())
  source("./R/data_pipeline_functions.R")
  shhh <- suppressPackageStartupMessages # It's a library, so shhh!
  shhh(library(dplyr))
  shhh(library(reshape2))
  shhh(library(tidyverse))
  shhh(library(readODS))
  shhh(library(readxl))
  shhh(library(janitor))
  shhh(library(data.table, pos = 3))
  
  ## 2. Set Common parameters ----
  
  # Built from your Windows user profile, so there is no username to edit. It must end in "/" because it is pasted onto TASK_NAME below.
  # Create the "CSC shiny dashboard/Data QA" folders in your OneDrive Documents folder if they do not exist.
  YOUR_LOCAL_PATH <- paste0(gsub("\\\\", "/", Sys.getenv("USERPROFILE")),"/OneDrive - Department for Education/Documents/CSC shiny dashboard/Data QA/")
  #YOUR_LOCAL_PATH <- "C:/Users/bsalako/OneDrive - Department for Education/Documents/CSC shiny dashboard/Data QA/" # <--- REPLACE WITH YOUR USERNAME and create the folders on your device
  TASK_NAME <- "stability" # <--- REPLACE WITH YOUR FOLDER and ensure there are data files pasted into two subfolders for the new data and the old data, note that the file names must match each other and match the current data file name in data-ra
  
  ## 3. Preliminary diagnostics (OPTIONAL): before running the pipeline for a modified raw dataset and potentially triggering errors do some comparisons between the csv files for consistency year on year ----
  
  pipeline_prelim <- get_pipeline_prelim(
    path_new = paste0(YOUR_LOCAL_PATH, TASK_NAME, "/data-comparisons/2025/"),
    path_old = paste0(YOUR_LOCAL_PATH, TASK_NAME, "/data-comparisons/2024/")
  )
  
  print(pipeline_prelim)
  
  # if you wish to save artifacts from the preliminary pipeline run then execute these steps
  saveRDS(
    pipeline_prelim$pipeline_comparison,
    file = paste0(YOUR_LOCAL_PATH, "pipeline_comparison_prelim.rds")
  )
  
  # produce a diagnostic report of the differences in the files.
  rmarkdown::render(
    input = "./inst/pipeline_prelim.Rmd",
    output_dir = "inst",
    output_file = "pipeline_prelim.html",
    params = list(
      pipeline_comparison = pipeline_prelim$pipeline_comparison,
      pipeline_comparison_file = paste0(
        YOUR_LOCAL_PATH,
        "pipeline_comparison_prelim.rds"
      )
    )
  )
  
  ## 4. Now run the first step of the pipeline to generate the new datasets and comparisons with current dashboard data ----
  
  PIPELINE_RUN_VERSION <- "v8"
  
  pipeline_run <- run_data_pipeline_step_1(
    datasets_new = NULL,
    datasets_rds = NULL,
    save_datasets = FALSE,
    save_comparison = FALSE,
    YOUR_LOCAL_PATH,
    TASK_NAME,
    PIPELINE_RUN_VERSION
  )
  
  # Note that it is possible to rerun the pipeline WITHOUT generating the new datasets by running all of the read data functions.
  # This requires an existing set of datasets to be fed in for datasets_new
  # this is a useful way of doing a comparison between two batches of datasets, or the current datasets in memory to identify the differences
  # pipeline_run <- run_data_pipeline_step_1(datasets_new = read_environment_datasets(), save_comparison = TRUE, YOUR_LOCAL_PATH = YOUR_LOCAL_PATH, TASK_NAME = TASK_NAME, PIPELINE_RUN_VERSION = PIPELINE_RUN_VERSION)
  # pr <- run_data_pipeline_step_1(datasets_new = pipeline_read_rds("./data/"), datasets_rds = pipeline_read_rds(rds_file_path = "C:/Users/mweller1/OneDrive - Department for Education/Documents/CSC shiny dashboard/Data QA/cla_2025/data-comparisons/rds_2024/"))
  # pr <- run_data_pipeline_step_1(datasets_new = pipeline_run$datasets_new, YOUR_LOCAL_PATH = YOUR_LOCAL_PATH, TASK_NAME = TASK_NAME, PIPELINE_RUN_VERSION = PIPELINE_RUN_VERSION )
  # saveRDS(pr$pipeline_comparison, file = "~/CSC shiny dashboard/Data QA/sw_stability/pipeline_comparison_2004_v_2005.rds")
  
  ## 5. Investigate the output from above to compare the current and old data using the diagnostics provided ---- Run this step just once after data change. This is because when you run it the first time, the new data has already been copied into the app and the compariosn is made. ."
  #No changed datasets were found**, so there are no column contents to compare. This happens if the new data has already been copied into the app (pipeline step 8) before this report was run.")
  print(pipeline_run$pipeline_comparison)
  
  saveRDS(
    pipeline_run$pipeline_comparison,
    file = paste0(YOUR_LOCAL_PATH, "pipeline_comparison.rds")
  )
  
  rmarkdown::render(
    input = "./inst/pipeline_diagnostics.Rmd",
    output_dir = "inst",
    output_file = "pipeline_diagnostics.html",
    params = list(
      pipeline_comparison = pipeline_run$pipeline_comparison,
      pipeline_comparison_file = paste0(
        YOUR_LOCAL_PATH,
        "pipeline_comparison.rds"
      )
    )
  )
  
  # more indepth analysis of the diffs
  pipeline_run$pipeline_comparison$consolidated_field_diffs$wellbeing_sdq_data
  # pipeline_run$pipeline_comparison$consolidated_field_diffs$s47_to_ICPC_data[] # !(variable_clean %in% c("Count", "Denominator"))]
  # pipeline_run$pipeline_comparison$consolidated_field_diffs$workforce_data # [!(variable_clean %in% c("Count", "Denominator"))]
  # pipeline_run$pipeline_comparison$consolidated_field_diffs$ks4_la[
  #   !(variable_clean %in% c("avg_att8", "t_pupils"))
  # ]
  names(pipeline_run$pipeline_comparison$consolidated_setdiffs) #shows names of datsets with differences
  pipeline_run$pipeline_comparison$consolidated_setdiffs$wellbeing_sdq_data #shows the values and rows in the old and new versions of the dataset
  pipeline_run$pipeline_comparison$dataset_setdiffs$wellbeing_sdq_data #shows rows only in the new version or only in the old version
  
  ## 6. If the diagnostics are ok then record the necessary parameters in order to run the second step of the pipeline ----
  
  # this must be entered, minimum 10 characters, please be verbose with explanation
  
  reason_for_pipeline_run <- "Update ons mid year population data" # <---- EDIT HERE
  
  # this must be updated to "Y" to signify the comparison has been checked
  comparison_checked <- "Y" # <---- EDIT HERE
  
  ## 7. verify the update parameters ----
  pipeline_run_parameters <- list(
    "username" = Sys.getenv("USERNAME"),
    "run_datetime" = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
    "reason_for_pipeline_run" = reason_for_pipeline_run,
    "comparison_checked" = comparison_checked
  )
  
  print(pipeline_run_parameters)
  
  ## FINAL STEP - proceed with caution having completed steps 1-6 above
  
  ## 8. Finally run the update to bring the new data through the pipeline into the app (i.e. copy to RDS files in ./data/ folder) ----
  # note that you will be prompted in the Console window
  # upon completion refer to the guide regarding the git-related steps which follow
  
  print(run_data_pipeline_step_2(pipeline_run, pipeline_run_parameters))
  
  ## 9. Update the app test snapshots (run after every data update) ----
  # The app tests (shinytest2) record values the app displays
  # New data changes those values, so the saved snapshots in tests/testthat/_snaps/ go out of date and the PR check fails.
  # Run each line one at a time, and wait for it to finish before running the next.
  
  # a) get a headless browser for the tests (only needed once per R session)
  chromote::local_chrome_version(binary = "chrome-headless-shell", quiet = FALSE)
  
  # b) run the app tests - this is slow because it starts the app
  shinytest2::test_app()
  
  # c) review each difference: check the changes are the ones you expect from the new data (e.g. year 2025 -> 2026)
  # and do NOT accept anything unexpected, such as a value turning to "NA"
  testthat::snapshot_review("shinytest2/")
  
  # d) once reviewed, accept the changes, then commit the updated snapshot files in tests/testthat/_snaps/shinytest2/
  # testthat::snapshot_accept("shinytest2/")
  
  # Cautions:
  # - If the tests time out or are skipped ("Page.navigate" / chromote), no snapshots are compared. Ask someone whose machine
  #   loads the app in time to run steps a) to d), or let the PR check run and update the snapshots from its log.
  # - A failed test run can delete the saved snapshot files. Run `git status tests/` afterwards and, if files show as deleted,
  #   restore them with `git restore tests/testthat/_snaps` BEFORE committing. Never commit deleted snapshots.
  # - Last resort, if none of the above works: edit the affected snapshot JSON files by hand
  #   (tests/testthat/_snaps/shinytest2/). Only change the values that the new data has changed
  #   (e.g. the year, or a headline percentage), and check each new value against the data first.
  #   Then let the PR check run - it is the real test, and its log will show anything you missed.
  
  # END PIPELINE ----
}
