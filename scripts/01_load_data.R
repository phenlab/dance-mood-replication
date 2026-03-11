# ===============================================================
# 01_load_data.R — Load all raw data
# Reads every source file once. All downstream scripts use these objects.
#
# Dual-mode: controlled by USE_DEID flag in 00_setup.R
#   FALSE → reads raw Salesforce exports from data/
#   TRUE  → reads deidentified CSVs from data_deid/, renames columns
#           to match what 02_score_panas_c.R and 03_prepare_analytic_data.R
#           expect, and reconstructs calendar dates from study-day integers.
# ===============================================================
message("── 01_load_data.R ──────────────────────────────────────────")

if (!USE_DEID) {
  # ==============================================================
  # RAW MODE — original Salesforce exports (contains PII)
  # ==============================================================

  # ---- 1) Session-level mood (the core analytic file) ----
  sessions_raw <- read_csv(
    file.path(data_dir, "CLEAN_mood_sessions_withConsent_Age5to18_FebMay31.csv"),
    show_col_types = FALSE
  )
  message("  Sessions loaded: ", nrow(sessions_raw), " rows, ",
          n_distinct(sessions_raw$`Student ID`), " students")

  # ---- 2) Per-student mood averages ----
  per_student_mood_raw <- read_csv(
    file.path(data_dir, "CLEAN_mood_perStudent_withConsent_Age5to18_FebMay31.csv"),
    show_col_types = FALSE
  )

  # ---- 3) PANAS-C item-level responses (COMPLETE 2026-02-28 export) ----
  panas_items_raw <- read_csv(
    file.path(data_dir, "panas_items_COMPLETE_20260228.csv"),
    show_col_types = FALSE
  )
  message("  PANAS items loaded: ", nrow(panas_items_raw), " rows, ",
          n_distinct(panas_items_raw$`Survey Invitation: Survey Invitation Number`),
          " invitations")

  # ---- 4) PANAS invitation-to-student mapping (COMPLETE 2026-02-28 export) ----
  panas_invites_raw <- read_csv(
    file.path(data_dir, "panas_invites_COMPLETE_20260228.csv"),
    show_col_types = FALSE
  )

  # ---- 5) Master mood sessions (has instructor, class type, proficiency) ----
  master_raw <- read_csv(
    file.path(data_dir, "Master_Cleaned_Mood_Sessions_Instructor and Type Analysis.csv"),
    show_col_types = FALSE
  )

  # ---- 6) Enrollment (has DOB, consent, class info) ----
  enrollment_raw <- read_csv(
    file.path(data_dir, "All_Student_ID_with_Class_Enrollment_cleaned.csv"),
    show_col_types = FALSE
  )

  # ---- 7) Class metadata (day, time, instructor, length) ----
  class_meta_raw <- read_csv(
    file.path(data_dir, "Class Day Type Time Inst Exp Inst Years_corrected headers.csv"),
    show_col_types = FALSE
  )

} else {
  # ==============================================================
  # DEID MODE — deidentified data (safe for sharing)
  # Column names are remapped to match what 02 and 03 expect.
  # Study-day integers are converted back to calendar dates so
  # all date-dependent logic works unchanged.
  # ==============================================================

  # ---- 1) Session-level mood ----
  sessions_raw <- read_csv(
    file.path(deid_dir, "DEID_mood_sessions.csv"),
    show_col_types = FALSE
  ) %>%
    rename(
      `Student ID`                  = student_id,
      `Class Enrollment: Record ID` = enrollment_id,
      `Mood Before Class`           = mood_pre,
      `Mood After Class`            = mood_post,
      Cohort                        = cohort
    ) %>%
    mutate(
      # Reconstruct calendar date from study day
      date = format(study_day_to_date(study_day), "%m/%d/%y"),
      # Reconstruct a minimal Class Name for downstream parsing
      # Format mirrors raw: "class_label | day_of_week | time_placeholder | deid"
      # time_placeholder uses a representative time for the category
      time_placeholder = case_when(
        time_of_day == "Morning"   ~ "10:00AM",
        time_of_day == "Afternoon" ~ "2:00PM",
        time_of_day == "Evening"   ~ "6:00PM",
        TRUE ~ ""
      ),
      `Class Name` = case_when(
        day_of_week != "" & time_placeholder != "" ~
          paste0(class_label, " | ", day_of_week, " | ", time_placeholder, " | deid"),
        day_of_week != "" ~
          paste0(class_label, " | ", day_of_week, " | deid"),
        TRUE ~ class_label
      )
    ) %>%
    select(-study_day, -class_label, -day_of_week, -time_of_day, -time_placeholder)

  message("  Sessions loaded: ", nrow(sessions_raw), " rows, ",
          n_distinct(sessions_raw$`Student ID`), " students")

  # ---- 2) Per-student mood averages ----
  per_student_mood_raw <- read_csv(
    file.path(deid_dir, "DEID_mood_perStudent.csv"),
    show_col_types = FALSE
  ) %>%
    rename(
      `Student ID`      = student_id,
      `Mood Before Class` = mean_mood_pre,
      `Mood After Class`  = mean_mood_post,
      Cohort              = cohort
    )

  # ---- 3) PANAS-C item-level responses ----
  panas_items_raw <- read_csv(
    file.path(deid_dir, "DEID_panas_items.csv"),
    show_col_types = FALSE
  ) %>%
    rename(
      `Survey Invitation: Survey Invitation Number` = survey_invitation_id,
      `Survey Response: Survey Response Number`      = survey_response_id,
      `Survey Question: Survey Question Number`      = question_id,
      `Survey Question: Question`                    = question,
      Type   = type,
      Answer = answer,
      Status = status
    ) %>%
    mutate(
      # Reconstruct a datetime from study day (02 uses mdy_hm to parse)
      `Response Time` = format(
        study_day_to_date(response_study_day) + hours(12),
        "%m/%d/%Y, %I:%M %p"
      )
    ) %>%
    select(-response_study_day)

  message("  PANAS items loaded: ", nrow(panas_items_raw), " rows, ",
          n_distinct(panas_items_raw$`Survey Invitation: Survey Invitation Number`),
          " invitations")

  # ---- 4) PANAS invitation-to-student mapping ----
  panas_invites_raw <- read_csv(
    file.path(deid_dir, "DEID_panas_invites.csv"),
    show_col_types = FALSE
  ) %>%
    rename(
      `Student: Student ID`                          = student_id,
      `Survey Invitation: Survey Invitation Number`  = survey_invitation_id,
      `Student: Gender`                              = gender,
      Status                                         = status,
      `NA Scores`                                    = na_score,
      `PA Scores`                                    = pa_score,
      `Total Scores`                                 = total_score
    ) %>%
    mutate(
      # Reconstruct datetime from study day
      `Response Time` = format(
        study_day_to_date(response_study_day) + hours(12),
        "%m/%d/%Y, %I:%M %p"
      ),
      # DOB is unavailable in DEID; set NA (age filtering handled differently)
      `Student: Date Of Birth` = NA_character_,
      # Carry age_band through for DEID-mode age filtering
      `Student: Age` = NA_character_,
      # Store age_band so 02 can use it
      .deid_age_band = age_band
    ) %>%
    select(-response_study_day, -invite_study_day, -age_band)

  # ---- 5) Master mood sessions ----
  master_raw <- read_csv(
    file.path(deid_dir, "DEID_master_sessions.csv"),
    show_col_types = FALSE
  ) %>%
    rename(
      `Class Enrollment ID`       = enrollment_id,
      `Mood Type`                 = mood_type,
      Rate                        = rate,
      `Student Years Dancing`     = student_years_dancing,
      `Instructor Years Teaching` = instructor_years_teaching,
      `Instructor Experience Level` = instructor_experience_level,
      `Class Type`                = class_type,
      `Student Experience Level`  = student_experience_level,
      Instructor                  = instructor_id,
      `Class Length`              = class_length,
      `Student Record ID`         = student_id,
      `Mood Before Class`         = mood_pre,
      `Mood After Class`          = mood_post
    ) %>%
    mutate(
      # Reconstruct Class Name from parsed components
      `Class Name` = case_when(
        day_of_week != "" & time_of_day != "" ~ paste0(
          class_label, " | ", day_of_week, " | ",
          case_when(
            time_of_day == "Morning"   ~ "10:00AM",
            time_of_day == "Afternoon" ~ "2:00PM",
            time_of_day == "Evening"   ~ "6:00PM",
            TRUE ~ ""
          ), " | deid"
        ),
        TRUE ~ class_label
      ),
      # DOB unavailable; age_band carried instead
      `Student Birthdate` = NA_character_,
      `Student Age at Measurement` = NA_character_,
      .deid_age_band = age_band,
      # Reconstruct Submit DateTime
      `Submit DateTime` = format(
        study_day_to_date(submit_study_day),
        "%m/%d/%y 12:00"
      )
    ) %>%
    select(-class_label, -day_of_week, -time_of_day, -age_band, -submit_study_day)

  # ---- 6) Enrollment ----
  enrollment_raw <- read_csv(
    file.path(deid_dir, "DEID_enrollment.csv"),
    show_col_types = FALSE
  ) %>%
    rename(
      `Student ID`          = student_id,
      Consented             = consented,
      `Class Enrollment ID` = enrollment_id,
      Day                   = day_of_week,
      Type                  = class_type
    ) %>%
    mutate(
      # DOB unavailable in DEID
      `Date Of Birth` = NA_character_,
      # Start Time category → representative time for compatibility
      `Start Time` = case_when(
        time_of_day == "Morning"   ~ "10:00:00",
        time_of_day == "Afternoon" ~ "14:00:00",
        time_of_day == "Evening"   ~ "18:00:00",
        TRUE ~ NA_character_
      ),
      `Class ID` = paste0("CLS_", row_number())
    ) %>%
    select(-time_of_day)

  # ---- 7) Class metadata ----
  class_meta_raw <- read_csv(
    file.path(deid_dir, "DEID_class_metadata.csv"),
    show_col_types = FALSE
  ) %>%
    rename(
      `Student ID`                  = student_id,
      `Class Enrollment ID`         = enrollment_id,
      Consent                       = consented,
      `Instructor ID`               = instructor_id,
      `Instructor Experience Level`  = instructor_experience_level,
      `Instructor Years Teaching`    = instructor_years_teaching,
      `Class Day`                    = day_of_week,
      Length                         = class_length,
      `Class Type`                   = class_type
    ) %>%
    mutate(
      # Reconstruct Class Name
      `Class Name` = class_label,
      # DOB unavailable
      `Student Date Of Birth` = NA_character_,
      `Class Start Time` = case_when(
        time_of_day == "Morning"   ~ "10:00:00",
        time_of_day == "Afternoon" ~ "14:00:00",
        time_of_day == "Evening"   ~ "18:00:00",
        TRUE ~ NA_character_
      )
    ) %>%
    select(-class_label, -time_of_day)
}

message("✅ 01_load_data.R complete. All source files loaded.\n")
