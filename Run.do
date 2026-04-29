/****************************************************************************************
 Project: Climate Action in a Geofragmented World
 File:    00_run_all.do
 Purpose: Run the full Stata workflow automatically:
          1. Data preparation and construction of the analytical panel
          2. Estimations, robustness checks, and tables
 Author:  Pengd-Wende Richard NIKIEMA

 How to use:
 - Put this file in the same folder as:
      01_clean_climate_conflict_analysis.do
      02_estimations_and_robustness_clean.do
 - Update PROJECT_ROOT below if needed.
 - Run this file from Stata.
****************************************************************************************/


/*==============================================================================
  0. General setup
==============================================================================*/

clear all
set more off
set linesize 255
version 17


/*==============================================================================
  1. Define project folder
==============================================================================*/

* Option A: use the current folder where this master file is located.
global PROJECT_ROOT "`c(pwd)'"

* Option B: uncomment and edit this line if you prefer to set the path manually.
* global PROJECT_ROOT "D:/WB/NDCs"

global CODE_DIR "$PROJECT_ROOT"
global LOG_DIR  "$PROJECT_ROOT/logs"

capture mkdir "$LOG_DIR"


/*==============================================================================
  2. Define script names
==============================================================================*/

global SCRIPT_01 "$CODE_DIR/climate_conflict_analysis.do"
global SCRIPT_02 "$CODE_DIR/Estimations.do"


/*==============================================================================
  3. Open log file
==============================================================================*/

capture log close _all
log using "$LOG_DIR/run.log", replace text

display "============================================================"
display "Running full Stata workflow"
display "Started on: " c(current_date) " at " c(current_time)
display "Project root: $PROJECT_ROOT"
display "============================================================"


/*==============================================================================
  4. Check that required scripts exist
==============================================================================*/

foreach script in "$SCRIPT_01" "$SCRIPT_02" {
    capture confirm file "`script'"
    if _rc {
        display as error "File not found: `script'"
        display as error "Please check the file name and folder path."
        log close
        exit 601
    }
}


/*==============================================================================
  5. Run data preparation script
==============================================================================*/

display "------------------------------------------------------------"
display "Step 1/2: Running data preparation script"
display "------------------------------------------------------------"

do "$SCRIPT_01"

if _rc {
    display as error "Error while running script 01."
    log close
    exit _rc
}

display "Step 1 completed successfully."


/*==============================================================================
  6. Run estimation and robustness script
==============================================================================*/

display "------------------------------------------------------------"
display "Step 2/2: Running estimation and robustness script"
display "------------------------------------------------------------"

do "$SCRIPT_02"

if _rc {
    display as error "Error while running script 02."
    log close
    exit _rc
}

display "Step 2 completed successfully."


/*==============================================================================
  7. Close workflow
==============================================================================*/

display "============================================================"
display "Full workflow completed successfully."
display "Finished on: " c(current_date) " at " c(current_time)
display "Log file saved in: $LOG_DIR/run_all.log"
display "============================================================"

log close
