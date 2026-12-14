# =========================================================================
# Librariers and helper functions
# =========================================================================

library(dplyr)
library(tidyr)
library(purrr)
library(lme4)
library(stringr)
library(forcats)
library(ranger)
library(ggplot2)
library(vip)
library(tidymodels)
library(probably)
library(embed) # For step_lencode_glm / step_lencode_mixed
library(themis)
library(tictoc)
library(future)
library(doFuture)
library(GGally)
library(config)
library(openxlsx)
library(DBI)
library(odbc)
library(progressr)
library(readxl)

# -------------------------------------------------------------------------
# CUSTOM HELPER FUNCTIONS & DATETIME PARSERS
# -------------------------------------------------------------------------

collect_ethnicity <- function(x) {
  dplyr::case_when(
    x %in% c("Not Stated", "Not Known", "Not Collected At This Time", "Not Set") ~ "Unknown",
    x %in% c("White - British", "White - Any other White background", "White - Irish", "Any other White background") ~ "White",
    x %in% c("Asian or Asian British - Indian", "Asian - Indian or British Indian", 
             "Asian or Asian British - Pakistani", "Asian - Pakistani or British Pakistani",
             "Asian or Asian British - Bangladeshi", "Asian - Bangladeshi or British Bangladeshi",
             "Asian or Asian British - Any other Asian background", "Asian - Any other Asian background") ~ "Asian",
    x %in% c("Black or Black British - Caribbean", "Black - Caribbean or Black British Caribbean",
             "Black Caribbean", "Black or Black British - African", 
             "Black  - African or British African", "Black or Black British - Any other Black background",
             "Black - Any other Black background") ~ "Black",
    x %in% c("Mixed - White and Black African", "Mixed - Any other background", 
             "Mixed - White and Black Caribbean", "Mixed - White and Asian", "Any other Mixed Background") ~ "Mixed",
    x %in% c("Other Ethnic Group - Chinese", "Chinese", "Any Other Ethnic Group", "Any other Ethnic Group") ~ "Other",
    TRUE ~ "Unknown"
  )
}

aggregate_ethnicity_high_level <- function(x) {
  x_clean <- trimws(tolower(as.character(x)))
  dplyr::case_when(
    x_clean %in% c("unknown", "not stated", "not known", "not collected at this time", "not set") ~ "Unknown",
    grepl("^white", x_clean) ~ "White",
    grepl("^asian", x_clean) ~ "Asian",
    grepl("^black", x_clean) ~ "Black",
    grepl("^mixed", x_clean) ~ "Mixed",
    grepl("chinese", x_clean) | grepl("other", x_clean) ~ "Chinese",
    TRUE ~ "Unknown"
  )
}

parse_appt_date <- function(x) {
  if (inherits(x, "POSIXt") || inherits(x, "Date")) {
    return(as.Date(x))
  }
  parsed <- lubridate::parse_date_time(x, orders = c("dmy HMS", "ymd HMS", "dmy", "ymd"))
  return(as.Date(parsed))
}

parse_appt_time <- function(time_val) {
  # 1. If already POSIXct or Date object, format it
  if (inherits(time_val, c("POSIXt", "Date"))) {
    return(format(as.POSIXct(time_val), "%H:%M"))
  }
  
  # 2. If it is a numeric Excel serial datetime (e.g. 46272.48)
  if (is.numeric(time_val)) {
    dt <- as.POSIXct(time_val * 86400, origin = "1899-12-30", tz = "GMT")
    return(format(dt, "%H:%M"))
  }
  
  # 3. If a character vector or factor, parse it safely
  sapply(as.character(time_val), function(val) {
    if (is.na(val) || val == "" || val == "NA") return("")
    
    # Check if it is a number stored as text (e.g. "46272.48")
    val_num <- suppressWarnings(as.numeric(val))
    if (!is.na(val_num)) {
      dt <- as.POSIXct(val_num * 86400, origin = "1899-12-30", tz = "GMT")
      return(format(dt, "%H:%M"))
    }
    
    # Standard string parsing for CSVs (e.g. "15/09/2026 11:31")
    if (grepl(" ", val)) {
      parts <- strsplit(val, " ")[[1]]
      if (length(parts) >= 2 && grepl("^\\d{1,2}:\\d{2}", parts[2])) {
        return(substring(parts[2], 1, 5))
      }
    }
    if (grepl("^\\d{1,2}:\\d{2}", val)) {
      return(substring(val, 1, 5))
    }
    return("")
  }, USE.NAMES = FALSE)
}

parse_to_date <- function(x) {
  # 1. If already a Date or POSIXct object (Excel reader case), convert directly
  if (inherits(x, c("Date", "POSIXt"))) {
    return(as.Date(x))
  }
  
  # 2. If raw numeric serial days (unformatted Excel double case, e.g. 46268)
  if (is.numeric(x)) {
    return(as.Date(x, origin = "1899-12-30"))
  }
  
  # 3. If a character string (CSV reader case)
  if (is.character(x)) {
    x_clean <- trimws(x)
    
    # Check if it's a number stored as text (e.g. "46268.60")
    if (!any(is.na(suppressWarnings(as.numeric(x_clean))))) {
      return(as.Date(as.numeric(x_clean), origin = "1899-12-30"))
    }
    
    # Extract just the date component (first 10 chars)
    date_part <- substring(x_clean, 1, 10)
    
    # Parse UK slash format ("DD/MM/YYYY") or ISO dash format ("YYYY-MM-DD")
    parsed_uk  <- as.Date(date_part, format = "%d/%m/%Y")
    parsed_iso <- as.Date(date_part, format = "%Y-%m-%d")
    
    # Coalesce: keep whichever parser succeeded
    return(dplyr::coalesce(parsed_uk, parsed_iso))
  }
  
  # Fallback default
  return(as.Date(x))
}

parse_to_datetime <- function(x) {
  # 1. If already a POSIXt or Date object, convert cleanly
  if (inherits(x, c("POSIXt", "Date"))) {
    return(as.POSIXct(x))
  }
  
  # 2. If raw numeric Excel serial days (e.g. 46272.48)
  if (is.numeric(x)) {
    # Convert Excel days to seconds (86400 seconds per day) from Excel's base origin
    return(as.POSIXct(x * 86400, origin = "1899-12-30", tz = "GMT"))
  }
  
  # 3. If a character string
  if (is.character(x)) {
    x_clean <- trimws(x)
    
    # Check if it's a number stored as text (e.g. "46272.48")
    if (!any(is.na(suppressWarnings(as.numeric(x_clean))))) {
      return(as.POSIXct(as.numeric(x_clean) * 86400, origin = "1899-12-30", tz = "GMT"))
    }
    
    # Try parsing UK slash format and ISO dash format
    parsed_uk <- as.POSIXct(x_clean, format = "%d/%m/%Y %H:%M:%S", tz = "GMT")
    if (any(is.na(parsed_uk))) {
      parsed_uk_short <- as.POSIXct(x_clean, format = "%d/%m/%Y %H:%M", tz = "GMT")
      parsed_uk <- dplyr::coalesce(parsed_uk, parsed_uk_short)
    }
    
    parsed_iso <- as.POSIXct(x_clean, format = "%Y-%m-%d %H:%M:%S", tz = "GMT")
    if (any(is.na(parsed_iso))) {
      parsed_iso_short <- as.POSIXct(x_clean, format = "%Y-%m-%d %H:%M", tz = "GMT")
      parsed_iso <- dplyr::coalesce(parsed_iso, parsed_iso_short)
    }
    
    res <- dplyr::coalesce(parsed_uk, parsed_iso)
    
    # Fallback to date-only parser if time parsing failed
    if (any(is.na(res))) {
      res_date <- as.POSIXct(parse_to_date(x_clean))
      res <- dplyr::coalesce(res, res_date)
    }
    
    return(res)
  }
  
  # Fallback default
  return(as.POSIXct(x))
}

standardise_phone_number <- function(phone_col) {
  phone_char <- stringr::str_trim(as.character(phone_col))
  
  needs_zero <- !is.na(phone_char) & 
    phone_char != "" & 
    phone_char != "NA" & 
    !stringr::str_starts(phone_char, "0")
  
  output_phone <- phone_char
  output_phone[needs_zero] <- stringr::str_c("0", phone_char[needs_zero])
  output_phone[is.na(phone_char) | phone_char == "" | phone_char == "NA"] <- ""
  
  return(output_phone)
}

# -------------------------------------------------------------------------
# CENTRALISED FEATURE ENGINEERING & RECIPE BUILDING 
# -------------------------------------------------------------------------

apply_custom_feature_engineering <- function(data) {
  data %>%
    mutate(
      across(any_of(c("age_at_appointment", "distance_km", "lead_time_days")), as.numeric),
      
      # Standardise the appointment date using polymorphic parser
      ethnicity_clean = collect_ethnicity(ethnicity),
      ethnicity_group = aggregate_ethnicity_high_level(ethnicity_clean),
      ethnicity_group = relevel(factor(ethnicity_group), ref = "White"),
      
      appt_date = parse_to_date(appt_month),
      appt_month_num = as.factor(format(appt_date, "%m")),
      
      lead_over_30 = ifelse(lead_time_days > 30, 1, 0),
      lead_time_days_log = log1p(pmax(0, lead_time_days)),
      is_morning = ifelse(appt_hour < 12, 1, 0),
      appt_hour_sin = sin(2 * pi * appt_hour / 24),
      appt_hour_cos = cos(2 * pi * appt_hour / 24),
      has_dna_history = ifelse(prev_dna_ly > 0, 1, 0)
    ) %>%
    rename(imd = index_multiple_deprivation_decile) %>%
    mutate(
      # Coerce core variables
      across(any_of(c("local_spec_code", "national_spec_code", "imd")), as.character),
      across(any_of(c("dim_patient_id", "nfa_ind", "appt_wknd_ind")), as.integer),
      across(starts_with("a_"), as.integer)
    ) %>%
    # Clean up raw columns to prevent leakage and keep the workflow light
    select(
      -appt_hour, -lead_time_days, -appt_date, -appt_month, 
      -prev_dna_ly, -ethnicity, -ethnicity_clean, -age_at_appointment
    )
}

build_trial_recipe <- function(data_template, target_col, fct_other_prp = 0.05) {
  formula_obj <- as.formula(paste(target_col, "~ ."))
  environment(formula_obj) <- baseenv() # Strip lexical scoping references
  
  recipe(formula_obj, data = data_template) %>%
    update_role(dim_patient_id, new_role = "id") %>%
    step_novel(all_nominal_predictors()) %>%
    step_unknown(all_nominal_predictors(), -imd) %>%
    step_other(all_nominal_predictors(), threshold = fct_other_prp) %>%
    # Target-encode high-cardinality features using GLM method for lightning speed
    step_lencode_glm(
      any_of(c(
        "clinic_location",
        "clinic_code",
        "site_code",
        "registered_gp_practice",
        "national_spec_code"
      )),
      outcome = vars(!!sym(target_col))
    ) %>%
    step_nzv(all_predictors()) %>%
    step_impute_median(all_numeric_predictors())
}

# -------------------------------------------------------------------------
# OPTIMAL ML THRESHOLD SAFE ZONE EXTRACTOR
# -------------------------------------------------------------------------

find_optimal_ml_thresholds <- function(
    pr_curve_data,        
    historical_scores,    
    v_week = 308,         
    w = 26,               
    n_req = 800,          
    a_int = 0.50,         
    r_call = 0.70,        
    c_max = 30            
) {
  floor_prop   <- n_req / (v_week * w)
  ceiling_prop <- c_max / (v_week * a_int * r_call)
  is_feasible  <- floor_prop <= ceiling_prop
  
  cat("====================================================\n")
  cat("      ML THRESHOLD SAFE ZONE EXTRACTOR              \n")
  cat("====================================================\n")
  cat(sprintf("Statistical Floor Target:   %.2f%% of clinic (Min N = %d over %d weeks)\n", floor_prop * 100, n_req, w))
  cat(sprintf("Operational Ceiling Target: %.2f%% of clinic (Max Calls = %d/week)\n", ceiling_prop * 100, c_max))
  cat("----------------------------------------------------\n")
  
  if (!is_feasible) {
    cat("[!] WARNING: Statistical floor exceeds operational ceiling!\n")
    cat("    No single threshold can satisfy both constraints -\n")
    cat("    consider raising c_max, extending w, or lowering n_req.\n\n")
  }
  
  sorted_scores <- sort(historical_scores)
  n_hist <- length(sorted_scores)
  
  enriched_pr <- pr_curve_data %>%
    filter(.threshold != Inf & !is.na(.threshold)) %>%
    mutate(
      n_less       = findInterval(.threshold, sorted_scores, left.open = TRUE),
      prop_flagged = (n_hist - n_less) / n_hist
    ) %>%
    select(-n_less)
  
  floor_match <- enriched_pr %>% 
    slice_min(abs(prop_flagged - floor_prop), n = 1, with_ties = FALSE)
  
  ceiling_match <- enriched_pr %>% 
    slice_min(abs(prop_flagged - ceiling_prop), n = 1, with_ties = FALSE)
  
  floor_n_per_week   <- floor_match$prop_flagged * v_week
  ceiling_n_per_week <- ceiling_match$prop_flagged * v_week
  floor_total_n      <- floor_n_per_week * w
  ceiling_est_calls  <- ceiling_n_per_week * a_int * r_call
  
  cat("RECOMMENDED MODEL THRESHOLD RANGE:\n\n")
  cat(sprintf("-> Power Floor Threshold:      >= %.4f\n", floor_match$.threshold))
  cat(sprintf("   Flags top %.1f%% of clinic (~%.0f pts/week, ~%.0f over %d weeks) | Precision: %.3f\n",
              floor_match$prop_flagged * 100, floor_n_per_week, floor_total_n, w, floor_match$precision))
  cat(sprintf("-> Capacity Ceiling Threshold:  >= %.4f\n", ceiling_match$.threshold))
  cat(sprintf("   Flags top %.1f%% of clinic (~%.0f pts/week, ~%.0f est. calls/week) | Precision: %.3f\n", 
              ceiling_match$prop_flagged * 100, ceiling_n_per_week, ceiling_est_calls, ceiling_match$precision))
  cat("----------------------------------------------------\n")
  cat(sprintf("Safe zone: %s\n", if (is_feasible) "VALID (floor <= ceiling)" else "INVALID (floor > ceiling)"))
  cat("====================================================\n\n")
  
  return(invisible(list(
    floor_threshold     = floor_match$.threshold,
    ceiling_threshold   = ceiling_match$.threshold,
    floor_prop          = floor_match$prop_flagged,
    ceiling_prop        = ceiling_match$prop_flagged,
    floor_target_prop   = floor_prop,
    ceiling_target_prop = ceiling_prop,
    feasible            = is_feasible,
    enriched_pr_curve   = enriched_pr
  )))
}

# -------------------------------------------------------------------------
# STRATIFIED RANDOMISATION & OPERATIONAL COHORT ALLOCATION
# -------------------------------------------------------------------------


generate_appointment_manifest <- function(new_appointments, op_threshold, rf_model, rf_calibrator, conf) {
  
  # A. Force lowercase column names to prevent case mismatches
  new_appointments <- rename_with(new_appointments, .fn = str_to_lower)
  
  # B. Standardise tumor site spelling variations dynamically
  if ("tumorsite" %in% colnames(new_appointments)) {
    new_appointments <- rename(new_appointments, tumoursite = tumorsite)
  }
  if (!"tumoursite" %in% colnames(new_appointments)) {
    new_appointments$tumoursite <- "Unknown" # Fallback group to prevent crashes
  }
  
  # C. Feature engineering
  message("Engineering features for incoming cohort...")
  engineered_appointments <- apply_custom_feature_engineering(new_appointments)
  
  # D. Prediction and calibration
  message("Generating calibrated risk predictions...")
  raw_predictions <- predict(rf_model, new_data = engineered_appointments, type = "prob")
  calibrated_predictions <- raw_predictions %>% cal_apply(rf_calibrator)
  
  # E. Stratify risk and allocate trial arms (Within-Clinic Block Randomisation)
  message("Stratifying patient risk profiles and allocating cohorts within clinical groups...")
  allocation_ratio <- ifelse(!is.null(conf$trial_allocation_ratio), 
                             conf$trial_allocation_ratio, 
                             0.50)
  
  final_manifest <- new_appointments %>%
    mutate(
      dna_probability = calibrated_predictions$.pred_DNA,
      risk_profile = ifelse(dna_probability >= op_threshold, "high-risk", "low-risk"),
      trial_arm = "not in trial",
      .row_order = row_number()
    )

  # Group-based stratified randomisation at the tumoursite level.
  # group_modify() returns the rows sorted by tumour site, so they are put back in their original
  # order afterwards: the date of birth, appointment time, clinic site and language columns below
  # are read from new_appointments by position, and would otherwise land on other patients' rows.
  # Arms are allocated exactly as before (same groups, same order, same random draws).
  final_manifest <- final_manifest %>%
    group_by(tumoursite) %>%
    group_modify(~ {
      high_risk_indices <- which(.x$risk_profile == "high-risk")
      n_high_risk       <- length(high_risk_indices)
      
      if (n_high_risk > 0) {
        n_control <- round(n_high_risk * allocation_ratio)
        n_interv  <- n_high_risk - n_control
        
        # Perfect 50/50 shuffle block
        balanced_arms <- sample(c(
          rep("control", n_control),
          rep("intervention", n_interv)
        ))
        
        .x$trial_arm[high_risk_indices] <- balanced_arms
      }
      .x
    }) %>%
    ungroup() %>%
    arrange(.row_order) %>%
    select(-.row_order)

  # F. Generate primary keys, collapse flags, and map variables (35 columns total)
  message("Generating unique keys and collapsing vulnerability flags...")
  
  vulnerability_cols <- c(
    "a_ld", "a_autism", "a_interpreter_req_bsl", "a_interpreter_req_lang", "a_balance",  
    "a_cognitive_impairment", "a_mobility_restriction", "a_hear_vis_impaired", "a_dementia",  
    "a_depression", "a_downs_syndrome", "a_long_standing_condition", "a_makaton",  
    "a_mild_cognitive_impairment", "a_memory_impairment", "a_mood_disorder", "a_other_disability",  
    "a_psychosis", "a_severe_anxiety", "a_wheelchair_user"
  )
  
  vulnerability_labels <- c(
    "Learning disability", "Autism", "BSL interpreter required", "Language interpreter required",
    "Balance impairment", "Cognitive impairment", "Mobility restriction", "Sensory impairment",
    "Dementia", "Depression", "Down's syndrome", "Long-standing condition", "Makaton communication",
    "Mild cognitive impairment", "Memory impairment", "Mood disorder", "Other disability",
    "Psychosis", "Severe anxiety", "Wheelchair user"
  )
  
  final_manifest <- final_manifest %>%
    rowwise() %>%
    mutate(
      v_vals = list(c_across(all_of(vulnerability_cols))),
      accessibility_flags = paste(vulnerability_labels[which(v_vals == 1)], collapse = ", ")
    ) %>%
    ungroup() %>%
    select(-all_of(vulnerability_cols), -v_vals) %>%
    mutate(
      appointment_id          = op_appt_id,
      patient_id              = pasid, 
      nhs_number              = nhsnumber,
      
      # Clean clear Date column (handles both raw numeric Excel days and character formats safely)
      appointment_date        = if (is.numeric(appt_dttm)) {
        format(as.Date(appt_dttm, origin = "1899-12-30"), "%Y-%m-%d")
      } else if (inherits(appt_dttm, "POSIXt")) {
        format(appt_dttm, "%Y-%m-%d")
      } else {
        parsed_dt <- lubridate::parse_date_time(
          appt_dttm, 
          orders = c("dmy HM", "dmy HMS", "dmy", "ymd")
        )
        format(parsed_dt, "%Y-%m-%d")
      },
      
      # New clear Time column (handles both raw datetimes and separate time vectors safely)
      appointment_time        = {
        time_cols <- grep("time", colnames(new_appointments), value = TRUE)
        time_cols <- grep("appt|date", time_cols, value = TRUE)
        time_cols <- time_cols[!time_cols %in% c("lead_time_days", "lead_time_days_log")]
        
        raw_vals <- if (length(time_cols) > 0) {
          new_appointments[[time_cols[1]]]
        } else {
          appt_dttm
        }
        parse_appt_time(raw_vals)
      },
      
      appointment_day_of_week = if (is.numeric(appt_dttm)) {
        format(as.Date(appt_dttm, origin = "1899-12-30"), "%A")
      } else if (inherits(appt_dttm, "POSIXt")) {
        format(appt_dttm, "%A")
      } else {
        parsed_dt <- lubridate::parse_date_time(
          appt_dttm, 
          orders = c("dmy HM", "dmy HMS", "dmy", "ymd")
        )
        format(parsed_dt, "%A")
      },
      
      clinic_code             = clinic_code,  
      clinic_site             = if ("clinicsite" %in% colnames(new_appointments)) {
        new_appointments$clinicsite
      } else if ("clinic_site" %in% colnames(new_appointments)) {
        new_appointments$clinic_site
      } else {
        "Unknown"
      },
      tumoursite              = tumoursite,
      gp_practice             = registered_gp_practice,
      date_of_birth           = {
        dob_val <- if ("dateofbirth" %in% colnames(new_appointments)) {
          new_appointments$dateofbirth
        } else if ("date_of_birth" %in% colnames(new_appointments)) {
          new_appointments$date_of_birth
        } else {
          NA
        }
        if (all(is.na(dob_val))) {
          rep("", nrow(new_appointments))
        } else {
          parsed <- parse_to_date(dob_val)
          formatted <- format(parsed, "%d/%m/%Y")
          ifelse(is.na(formatted), "", formatted)
        }
      },
      age                     = age_at_appointment,
      sex                     = gender,
      ethnicity               = ethnicity,
      imd                     = index_multiple_deprivation_decile,
      accessibility_flags     = accessibility_flags,
      language                = if ("language" %in% colnames(new_appointments)) {
        new_appointments$language
      } else {
        "English"
      },
      dna_risk                = dna_probability,
      risk_label              = risk_profile,
      
      date_model_run          = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
      model_version           = ifelse(!is.null(conf$model_ver), conf$model_ver, "v1.1"),
      
      patient_landline_number = standardise_phone_number(homephonenumber),
      patient_mobile_number   = standardise_phone_number(mobilephonenumber),
      
      tier1_text_timestamp    = "",
      t2_cancellation_status  = "",
      tier2_text_timestamp    = "",
      t2_patient_intent       = "",
      tier3_phone_attempt     = "",
      tier3_call_timestamp    = "",
      number_of_call_attempts = "",
      call_duration_minutes   = "",
      t3_patient_intent       = "",
      call_notes              = "",
      appointment_outcome     = ""
    )
  
  return(final_manifest)
}

generate_excel_manifest <- function(manifest, org_name, op_threshold, output_dir = "outputs") {
  
  # A. Dynamically construct file paths using organisation name and runtime stamp
  current_date <- format(Sys.Date(), "%Y-%m-%d")
  dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
  
  manifest_csv_path   <- file.path(output_dir, sprintf("%s_weekly_scored_appointments_%s.csv", org_name, current_date))
  action_list_path    <- file.path(output_dir, sprintf("%s_weekly_coordinator_action_list_%s.csv", org_name, current_date))
  excel_workbook_path <- file.path(output_dir, sprintf("%s_weekly_scored_appointments_%s.xlsx", org_name, current_date))
  
  # B. Style setup
  style_title     <- createStyle(fontName = "Calibri", fontSize = 16, fontColour = "#2F5496", textDecoration = "bold")
  style_subtitle  <- createStyle(fontName = "Calibri", fontSize = 11, fontColour = "#595959", textDecoration = "italic")
  style_section   <- createStyle(fontName = "Calibri", fontSize = 12, fontColour = "#FFFFFF", fgFill = "#4472C4", textDecoration = "bold")
  style_header    <- createStyle(fontName = "Calibri", fontSize = 11, fontColour = "#FFFFFF", fgFill = "#2F5496", textDecoration = "bold", halign = "center", valign = "center", border = "bottom", borderStyle = "medium")
  style_kpi_label <- createStyle(fontName = "Calibri", fontSize = 10, fontColour = "#2c3e50", textDecoration = "bold", halign = "right")
  style_kpi_value <- createStyle(fontName = "Calibri", fontSize = 11, fontColour = "#2F5496", fgFill = "#F2F2F2", textDecoration = "bold", halign = "center", border = c("top", "bottom", "left", "right"), borderStyle = "thin")
  
  style_text_left <- createStyle(fontName = "Calibri", fontSize = 11, halign = "left")
  style_num_right <- createStyle(fontName = "Calibri", fontSize = 11, halign = "right")
  style_prob_pct  <- createStyle(fontName = "Calibri", fontSize = 11, halign = "right", numFmt = "0.0%")
  
  style_active_input <- createStyle(fontName = "Calibri", fontSize = 11, fgFill = "#DCE6F1", halign = "center", border = c("top", "bottom", "left", "right"), borderStyle = "thin")
  style_control_row  <- createStyle(fontName = "Calibri", fontSize = 11, fgFill = "#F2F2F2", fontColour = "#7F7F7F", halign = "center")
  
  style_active_datetime <- createStyle(
    fontName = "Calibri", fontSize = 11, fgFill = "#DCE6F1", halign = "center", 
    border = c("top", "bottom", "left", "right"), borderStyle = "thin", 
    numFmt = "yyyy-mm-dd hh:mm" 
  )
  
  # C. Export raw datasets
  write.csv(manifest, file = manifest_csv_path, row.names = FALSE)
  
  coordinator_list <- manifest %>%
    filter(trial_arm == "intervention") %>%
    select(appointment_id, patient_id, appointment_date, appointment_time, gp_practice, dna_risk) %>%
    arrange(desc(dna_risk))
  
  write.csv(coordinator_list, file = action_list_path, row.names = FALSE)
  
  # D. Generate styled Workbook
  message(sprintf("[%s] Generating clinical coordinator validation spreadsheet...", org_name))
  wb <- createWorkbook()
  
  # .........................................................................
  # SHEET 1: INSTRUCTIONS & MAPPING
  # .........................................................................
  sheet_name_inst <- "Instructions & mapping"
  addWorksheet(wb, sheet_name_inst)
  showGridLines(wb, sheet_name_inst, show = FALSE)
  
  writeData(wb, sheet_name_inst, "Weekly coordination export data specification", startCol = 1, startRow = 1)
  addStyle(wb, sheet_name_inst, style_title, rows = 1, cols = 1)
  writeData(wb, sheet_name_inst, "Operational guidelines and evaluation dictionary for clinical coordinators (v8)", startCol = 1, startRow = 2)
  addStyle(wb, sheet_name_inst, style_subtitle, rows = 2, cols = 1)
  
  writeData(wb, sheet_name_inst, "Model-generated variables vs manual logs", startCol = 1, startRow = 4)
  addStyle(wb, sheet_name_inst, style_section, rows = 4, cols = 1:3)
  setColWidths(wb, sheet_name_inst, cols = 1:3, widths = c(25, 50, 20))
  
  mapping_dict <- data.frame(
    Variable_Name = c(
      "appointment_id", "patient_id", "nhs_number", "date_of_birth", "appointment_date", "appointment_time", "appointment_day_of_week", "clinic_code", "clinic_site", "tumoursite", "gp_practice",  
      "age", "sex", "ethnicity", "imd", "accessibility_flags", "language", "dna_risk", "risk_label", "trial_arm",  
      "date_model_run", "model_version", "patient_landline_number", "patient_mobile_number",
      "tier1_text_timestamp", "t2_cancellation_status", "tier2_text_timestamp", "t2_patient_intent", "tier3_phone_attempt", "tier3_call_timestamp",
      "number_of_call_attempts", "call_duration_minutes",
      "t3_patient_intent", "call_notes", "appointment_outcome"
    ),
    Description = c(
      "Appointment ID.", "Unique patient identifier.", "NHS number.", "Date of birth.", "Scheduled date of the appointment.", "Scheduled time of the appointment.", "Day of the week of the appointment.",
      "Clinic code.", "Clinic site location name.", "Primary tumour site/group.", "GP practice.",
      "Patient age.", "Patient sex.", "Ethnicity record.", "IMD decile.", "Active accessibility & vulnerability flags.",
      "Primary spoken or preferred language.", "Calibrated risk probability.", "Risk profile label.", "Randomised trial arm.", "Model execution date.", "Model version.",
      "Landline number.", "Mobile number.", "Tier 1 SMS timestamp.", "T2 cancellation status (whether cancelled at T2 time).", "Tier 2 SMS timestamp.", "Patient intent derived from T2 interactive text.", "Phone outreach attempt.",
      "Phone call timestamp.", "Number of manual call attempts.", "Duration of the call (minutes).",
      "Patient intent derived from T3 coordinator call.", "Coordinator notes.", "Appointment outcome."
    ),
    Data_Source = rep("System/Log", 35)
  )
  
  writeData(wb, sheet_name_inst, t(c("Variable name", "Variable description", "Data source")), startCol = 1, startRow = 5, colNames = FALSE)
  addStyle(wb, sheet_name_inst, style_header, rows = 5, cols = 1:3)
  writeData(wb, sheet_name_inst, mapping_dict, startCol = 1, startRow = 6, colNames = FALSE)
  
  for (i in 6:(6 + nrow(mapping_dict) - 1)) {
    addStyle(wb, sheet_name_inst, style_text_left, rows = i, cols = 1:2)
    addStyle(wb, sheet_name_inst, style_text_left, rows = i, cols = 3)
  }
  
  # .........................................................................
  # SHEET 2: WEEKLY OUTREACH ROSTER 
  # .........................................................................
  sheet_name_rost <- "Weekly outreach roster"
  addWorksheet(wb, sheet_name_rost)
  showGridLines(wb, sheet_name_rost, show = FALSE)
  
  start_row <- 9
  end_row   <- start_row + nrow(manifest) - 1
  
  writeData(wb, sheet_name_rost, sprintf("Weekly coordination outreach roster: %s", org_name), startCol = 1, startRow = 1)
  addStyle(wb, sheet_name_rost, style_title, rows = 1, cols = 1)
  
  # KPI blocks referencing correct columns (risk_label is Column 19 / S, trial_arm is Column 20 / T)
  writeData(wb, sheet_name_rost, "Total high-risk cohort:", startCol = 1, startRow = 3)
  addStyle(wb, sheet_name_rost, style_kpi_label, rows = 3, cols = 1)
  writeFormula(wb, sheet_name_rost, sprintf("COUNTIF(S%d:S%d, \"high-risk\")", start_row, end_row), startCol = 2, startRow = 3)
  addStyle(wb, sheet_name_rost, style_kpi_value, rows = 3, cols = 2)
  
  writeData(wb, sheet_name_rost, "Intervention arm (active calls):", startCol = 1, startRow = 4)
  addStyle(wb, sheet_name_rost, style_kpi_label, rows = 4, cols = 1)
  writeFormula(wb, sheet_name_rost, sprintf("COUNTIF(T%d:T%d, \"intervention\")", start_row, end_row), startCol = 2, startRow = 4)
  addStyle(wb, sheet_name_rost, style_kpi_value, rows = 4, cols = 2)
  
  writeData(wb, sheet_name_rost, "Control arm (passive standard care):", startCol = 4, startRow = 3)
  addStyle(wb, sheet_name_rost, style_kpi_label, rows = 3, cols = 4)
  writeFormula(wb, sheet_name_rost, sprintf("COUNTIF(T%d:T%d, \"control\")", start_row, end_row), startCol = 5, startRow = 3)
  addStyle(wb, sheet_name_rost, style_kpi_value, rows = 3, cols = 5)
  
  # Outreach completed is based on tier3_phone_attempt which is now column 29 / AC
  writeData(wb, sheet_name_rost, "Outreach completed:", startCol = 4, startRow = 4)
  addStyle(wb, sheet_name_rost, style_kpi_label, rows = 4, cols = 4)
  writeFormula(wb, sheet_name_rost, sprintf("COUNTIF(AC%d:AC%d, \"yes\")", start_row, end_row), startCol = 5, startRow = 4)
  addStyle(wb, sheet_name_rost, style_kpi_value, rows = 4, cols = 5)
  
  headers <- mapping_dict$Variable_Name
  
  writeData(wb, sheet_name_rost, t(headers), startCol = 1, startRow = 8, colNames = FALSE)
  addStyle(wb, sheet_name_rost, style_header, rows = 8, cols = 1:35)
  
  export_roster_data <- manifest %>%
    select(
      appointment_id, patient_id, nhs_number, date_of_birth, appointment_date, appointment_time, appointment_day_of_week, clinic_code, clinic_site, tumoursite, gp_practice,  
      age, sex, ethnicity, imd, accessibility_flags, language, dna_risk, risk_label, trial_arm,
      date_model_run, model_version, patient_landline_number, patient_mobile_number
    ) %>%
    mutate(
      tier1_text_timestamp = case_when(trial_arm == "not in trial" ~ "N/A - Not in Trial", TRUE ~ ""),
      t2_cancellation_status = case_when(
        trial_arm == "control" ~ "N/A - Control",
        trial_arm == "not in trial" ~ "N/A - Not in Trial",
        TRUE ~ ""
      ),
      tier2_text_timestamp = case_when(trial_arm == "not in trial" ~ "N/A - Not in Trial", TRUE ~ ""),
      t2_patient_intent = case_when(trial_arm == "control" ~ "N/A - Control", trial_arm == "not in trial" ~ "N/A - Not in Trial", TRUE ~ ""),
      tier3_phone_attempt = case_when(trial_arm == "control" ~ "N/A - Control", trial_arm == "not in trial" ~ "N/A - Not in Trial", TRUE ~ ""),
      tier3_call_timestamp = case_when(trial_arm == "control" ~ "N/A - Control", trial_arm == "not in trial" ~ "N/A - Not in Trial", TRUE ~ ""),
      number_of_call_attempts = case_when(trial_arm == "control" ~ "N/A - Control", trial_arm == "not in trial" ~ "N/A - Not in Trial", TRUE ~ ""),
      call_duration_minutes = case_when(trial_arm == "control" ~ "N/A - Control", trial_arm == "not in trial" ~ "N/A - Not in Trial", TRUE ~ ""),
      t3_patient_intent = case_when(trial_arm == "control" ~ "N/A - Control", trial_arm == "not in trial" ~ "N/A - Not in Trial", TRUE ~ ""),
      call_notes = case_when(trial_arm == "control" ~ "N/A - Control", trial_arm == "not in trial" ~ "N/A - Not in Trial", TRUE ~ ""),
      appointment_outcome = case_when(trial_arm == "not in trial" ~ "N/A - Not in Trial", TRUE ~ "")
    )
  
  writeData(wb, sheet_name_rost, export_roster_data, startCol = 1, startRow = 9, colNames = FALSE)
  
  # Vectorized group row indices calculations
  intervention_rows <- which(manifest$trial_arm == "intervention") + start_row - 1
  control_rows      <- which(manifest$trial_arm == "control") + start_row - 1
  not_in_trial_rows <- which(manifest$trial_arm == "not in trial") + start_row - 1
  
  # Base formatting style covering pre-populated metadata 
  addStyle(wb, sheet_name_rost, style_text_left, rows = start_row:end_row, cols = c(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 13, 14, 16, 17, 19, 20, 21, 22, 23, 24), gridExpand = TRUE)
  addStyle(wb, sheet_name_rost, style_num_right, rows = start_row:end_row, cols = c(12, 15), gridExpand = TRUE) # age, imd
  addStyle(wb, sheet_name_rost, style_prob_pct, rows = start_row:end_row, cols = 18, gridExpand = TRUE) # dna_risk
  
  # Group-Based vectorised conditional formatting
  if (length(intervention_rows) > 0) {
    # Blue background fields for manual logging columns
    addStyle(wb, sheet_name_rost, style_active_input, rows = intervention_rows, cols = c(26, 28, 29, 31, 32, 33, 34, 35), gridExpand = TRUE)
    # Datetime styled columns for timestamps
    addStyle(wb, sheet_name_rost, style_active_datetime, rows = intervention_rows, cols = c(25, 27, 30), gridExpand = TRUE)
  }
  
  if (length(control_rows) > 0) {
    # Controls only receive passive texts and final outcome log
    addStyle(wb, sheet_name_rost, style_active_datetime, rows = control_rows, cols = c(25, 27), gridExpand = TRUE)
    addStyle(wb, sheet_name_rost, style_active_input, rows = control_rows, cols = 35, gridExpand = TRUE)
    # Locked/Greyed out phone tracking columns
    addStyle(wb, sheet_name_rost, style_control_row, rows = control_rows, cols = c(26, 28, 29, 30, 31, 32, 33, 34), gridExpand = TRUE)
  }
  
  if (length(not_in_trial_rows) > 0) {
    # Grey out manual logging fields completely
    addStyle(wb, sheet_name_rost, style_control_row, rows = not_in_trial_rows, cols = 25:35, gridExpand = TRUE)
  }
  
  # Pre-defined dropdowns and input validation
  dataValidation(wb, sheet_name_rost, col = 26, rows = start_row:end_row, type = "list", value = '"yes,no"')
  dataValidation(wb, sheet_name_rost, col = 28, rows = start_row:end_row, type = "list", value = '"confirm,cancel,reschedule,no_response"')
  dataValidation(wb, sheet_name_rost, col = 29, rows = start_row:end_row, type = "list", value = '"yes,no"')
  dataValidation(wb, sheet_name_rost, col = 31, rows = start_row:end_row, type = "whole", operator = "greaterThanOrEqual", value = "0")
  dataValidation(wb, sheet_name_rost, col = 32, rows = start_row:end_row, type = "whole", operator = "greaterThanOrEqual", value = "0")
  dataValidation(wb, sheet_name_rost, col = 33, rows = start_row:end_row, type = "list", value = '"confirm,cancel,reschedule,no_response"')
  dataValidation(wb, sheet_name_rost, col = 35, rows = start_row:end_row, type = "list", value = '"Attended,DNA,Cancelled,Rescheduled"')
  
  # Strict decimal datetime validation 
  # (Setting the decimal bounds to > 45000 fully blocks hours-only entries like "0.625" / "3pm")
  dataValidation(wb, sheet_name_rost, col = 25, rows = start_row:end_row, type = "decimal", operator = "greaterThan", value = "45000")
  dataValidation(wb, sheet_name_rost, col = 27, rows = start_row:end_row, type = "decimal", operator = "greaterThan", value = "45000")
  dataValidation(wb, sheet_name_rost, col = 30, rows = start_row:end_row, type = "decimal", operator = "greaterThan", value = "45000")
  
  # Activate filters on all headers
  addFilter(wb, sheet_name_rost, row = 8, cols = 1:35)
  
  # Format Column Widths (Adjusted for Date and Time split columns)
  setColWidths(wb, sheet_name_rost, cols = 1, widths = 36)   # appointment_id
  setColWidths(wb, sheet_name_rost, cols = 2:3, widths = 14) # patient_id, nhs_number
  setColWidths(wb, sheet_name_rost, cols = 4, widths = 16)   # date_of_birth
  setColWidths(wb, sheet_name_rost, cols = 5, widths = 20)   # appointment_date
  setColWidths(wb, sheet_name_rost, cols = 6, widths = 18)   # appointment_time
  setColWidths(wb, sheet_name_rost, cols = 7, widths = 24)   # appointment_day_of_week
  setColWidths(wb, sheet_name_rost, cols = 8, widths = 14)   # clinic_code
  setColWidths(wb, sheet_name_rost, cols = 9, widths = 22)   # clinic_site
  setColWidths(wb, sheet_name_rost, cols = 10, widths = 20)  # tumoursite
  setColWidths(wb, sheet_name_rost, cols = 11, widths = 26)  # gp_practice
  setColWidths(wb, sheet_name_rost, cols = 12, widths = 10)  # age
  setColWidths(wb, sheet_name_rost, cols = 13, widths = 10)  # sex
  setColWidths(wb, sheet_name_rost, cols = 14, widths = 16)  # ethnicity
  setColWidths(wb, sheet_name_rost, cols = 15, widths = 10)  # imd
  setColWidths(wb, sheet_name_rost, cols = 16, widths = 38)  # accessibility_flags
  setColWidths(wb, sheet_name_rost, cols = 17, widths = 20)  # language
  setColWidths(wb, sheet_name_rost, cols = 18, widths = 14)  # dna_risk
  setColWidths(wb, sheet_name_rost, cols = 19, widths = 14)  # risk_label
  setColWidths(wb, sheet_name_rost, cols = 20, widths = 14)  # trial_arm
  setColWidths(wb, sheet_name_rost, cols = 21, widths = 22)  # date_model_run
  setColWidths(wb, sheet_name_rost, cols = 22, widths = 15)  # model_version
  setColWidths(wb, sheet_name_rost, cols = 23:24, widths = 20) # manual phone numbers (landline, mobile)
  setColWidths(wb, sheet_name_rost, cols = 25, widths = 26)  # tier1_text_timestamp
  setColWidths(wb, sheet_name_rost, cols = 26, widths = 24)  # t2_cancellation_status
  setColWidths(wb, sheet_name_rost, cols = 27, widths = 26)  # tier2_text_timestamp
  setColWidths(wb, sheet_name_rost, cols = 28, widths = 22)  # t2_patient_intent
  setColWidths(wb, sheet_name_rost, cols = 29:33, widths = 22) # manual call logging blanks (including call attempts, duration, t3 intent)
  setColWidths(wb, sheet_name_rost, cols = 34, widths = 30)  # call_notes
  setColWidths(wb, sheet_name_rost, cols = 35, widths = 22)  # appointment_outcome
  
  freezePane(wb, sheet_name_rost, firstActiveRow = 9, firstActiveCol = 2)
  
  # .........................................................................
  # SHEET 3+: COORDINATOR SUBLISTS BY DAY / SITE / TUMOUR SITE (RAW DATA)
  # .........................................................................
  # Filter manifest strictly to intervention group for sublist worksheets
  intervention_manifest <- manifest %>%
    filter(trial_arm == "intervention")
  
  # Generate unique combination sheets for Day of Week, Tumour Site, and Clinic Site (from intervention group only)
  # Sorted chronologically by Day of Week, then alphabetically by Tumour Site and Clinic Site
  unique_combos <- intervention_manifest %>%
    distinct(appointment_day_of_week, tumoursite, clinic_site) %>%
    filter(!is.na(appointment_day_of_week) & !is.na(clinic_site) & !is.na(tumoursite)) %>%
    mutate(
      dow_factor = factor(appointment_day_of_week, levels = c("Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday", "Sunday"))
    ) %>%
    arrange(dow_factor, tumoursite, clinic_site) %>%
    select(-dow_factor)
  
  # Helper to generate unique worksheet names (max 31 characters)
  get_unique_sheet_name <- function(dow, site, tumour, existing_names) {
    dow_abbr <- switch(tolower(dow),
                       "monday" = "Mon", "tuesday" = "Tue", "wednesday" = "Wed",
                       "thursday" = "Thu", "friday" = "Fri", "saturday" = "Sat",
                       "sunday" = "Sun", substring(dow, 1, 3))
    
    site_clean <- gsub("Clinic|Hospital|Surgery|Centre|Center|Practice|GP", "", as.character(site))
    site_clean <- trimws(gsub("[^[:alnum:] ]", "", site_clean))
    site_words <- strsplit(site_clean, " ")[[1]]
    site_short <- if (length(site_words) > 0) site_words[1] else substring(site_clean, 1, 8)
    
    tumour_clean <- trimws(gsub("[^[:alnum:] ]", "", as.character(tumour)))
    tumour_words <- strsplit(tumour_clean, " ")[[1]]
    tumour_short <- if (length(tumour_words) > 0) tumour_words[1] else substring(tumour_clean, 1, 8)
    
    base_name <- sprintf("%s_%s_%s", dow_abbr, site_short, tumour_short)
    base_name <- substring(base_name, 1, 28) # Leave room for numeric suffix
    
    candidate <- base_name
    counter <- 1
    while (candidate %in% existing_names) {
      suffix <- sprintf("_%d", counter)
      candidate <- paste0(substring(base_name, 1, 31 - nchar(suffix)), suffix)
      counter <- counter + 1
    }
    return(candidate)
  }
  
  existing_sheets <- c("Instructions & mapping", "Weekly outreach roster")
  
  if (nrow(unique_combos) > 0) {
    for (i in 1:nrow(unique_combos)) {
      dow    <- unique_combos$appointment_day_of_week[i]
      site   <- unique_combos$clinic_site[i]
      tumour <- unique_combos$tumoursite[i]
      
      # Filter for this specific combination from the intervention manifest
      sub_data <- intervention_manifest %>%
        filter(appointment_day_of_week == !!dow & clinic_site == !!site & tumoursite == !!tumour)
      
      if (nrow(sub_data) > 0) {
        # Select and rename fields for coordinators
        sub_list <- sub_data %>%
          mutate(
            PhoneNumber = ifelse(!is.na(patient_mobile_number) & patient_mobile_number != "", 
                                 patient_mobile_number, 
                                 patient_landline_number)
          ) %>%
          select(
            MRN = patient_id,
            PhoneNumber = PhoneNumber,
            DateOfBirth = date_of_birth
          )
        
        # Get unique name and add the sheet
        sheet_label <- get_unique_sheet_name(dow, site, tumour, existing_sheets)
        existing_sheets <- c(existing_sheets, sheet_label)
        
        addWorksheet(wb, sheet_label)
        writeData(wb, sheet_label, sub_list)
      }
    }
  }
  dir.create(tempdir(), recursive = TRUE, showWarnings = FALSE)
  saveWorkbook(wb, file = excel_workbook_path, overwrite = TRUE)
  
  # Console report
  n_total        <- nrow(manifest)
  n_high_risk    <- sum(manifest$risk_label == "high-risk")
  n_low_risk     <- sum(manifest$risk_label == "low-risk")
  n_control      <- sum(manifest$trial_arm == "control")
  n_intervention <- sum(manifest$trial_arm == "intervention")
  
  cat("\n====================================================\n")
  cat(sprintf("    Weekly prediction & allocation: %s        \n", org_name))
  cat("====================================================\n")
  cat(sprintf("Processed appointments:     %d patients\n", n_total))
  cat(sprintf("Operational threshold used: >= %.4f\n", op_threshold))
  cat("----------------------------------------------------\n")
  cat(sprintf("Low-risk (standard track):  %d patients (%.1f%%)\n", n_low_risk, (n_low_risk / n_total) * 100))
  cat(sprintf("High-risk (trial cohort):   %d patients (%.1f%%)\n", n_high_risk, (n_high_risk / n_total) * 100))
  cat("----------------------------------------------------\n")
  cat(sprintf("-> Control arm (passive):   %d patients\n", n_control))
  cat(sprintf("-> Intervention arm:        %d patients\n", n_intervention))
  cat("====================================================\n")
  cat(sprintf("Success. Scored manifest saved to %s\n", manifest_csv_path))
  cat(sprintf("Success. Pre-formatted coordinator workbook saved to %s\n", excel_workbook_path))
  cat("====================================================\n\n")
}
