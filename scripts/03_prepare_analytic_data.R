# ===============================================================
# 03_prepare_analytic_data.R — Build analysis-ready datasets
# Merges session-level mood with all covariates (class type,
# instructor, proficiency, day, time, location, demographics).
# Produces two key outputs:
#   sessions  — session-level (Level 1 for multilevel models)
#   students  — student-level (Level 2)
#
# Supports USE_DEID toggle from 00_setup.R:
#   FALSE → raw data with exact dates, DOBs, instructor names
#   TRUE  → deidentified data with study-day dates, age bands,
#           instructor codes, no location granularity
# ===============================================================

message("── 03_prepare_analytic_data.R ─────────────────────────────")

# ====================================================================
# 1) CLEAN SESSION DATA
# ====================================================================
sessions <- sessions_raw %>%
  mutate(
    session_date = suppressWarnings(mdy(date)),
    mood_pre  = `Mood Before Class`,
    mood_post = `Mood After Class`,
    mood_delta = mood_post - mood_pre
  ) %>%
  filter(
    is.finite(mood_pre),
    is.finite(mood_post)
  )

message("  Sessions with valid mood data: ", nrow(sessions))

# ---- Parse class name for type and location ----
extract_class_type <- function(name) {
  name <- tolower(name)
  case_when(
    str_detect(name, "combo|mini")                        ~ "Combo",
    str_detect(name, "pointe")                            ~ "Pointe",
    str_detect(name, "hip hop")                           ~ "Hip Hop",
    str_detect(name, "jazz") & !str_detect(name, "ballet") ~ "Jazz",
    str_detect(name, "ballet") & !str_detect(name, "jazz") ~ "Ballet",
    str_detect(name, "contemporary|lyrical")              ~ "Contemporary/Lyrical",
    str_detect(name, "company|rehearsal")                 ~ "Company Rehearsal",
    str_detect(name, "tap")                               ~ "Tap",
    TRUE                                                  ~ "Other"
  )
}

extract_location <- function(name) {
  name <- tolower(name)
  case_when(
    str_detect(name, "lv2[0-9]") ~ "Livermore",
    str_detect(name, "fr2[0-9]") ~ "Fremont",
    str_detect(name, "sr2[0-9]") ~ "San Ramon",
    str_detect(name, "dan2[0-9]|dv2[0-9]") ~ "Danville",
    # DEID files use "deid" as location code
    str_detect(name, "deid") ~ "Deidentified",
    TRUE ~ "Unknown"
  )
}

sessions <- sessions %>%
  mutate(
    class_type = extract_class_type(`Class Name`),
    location   = extract_location(`Class Name`)
  )

# ---- Frequency cohort (from scheduled_per_week or Cohort column) ----
sessions <- sessions %>%
  mutate(
    freq_group = case_when(
      str_detect(Cohort, "^7")  ~ "7+",
      str_detect(Cohort, "^4")  ~ "4-6",
      str_detect(Cohort, "^1")  ~ "1-3",
      TRUE ~ NA_character_
    ),
    freq_group = factor(freq_group, levels = c("1-3", "4-6", "7+"))
  )

# ====================================================================
# 2) MERGE COVARIATES FROM MASTER FILE
# ====================================================================
# Master has: instructor, instructor experience, class type,
# student experience level, student years dancing, student age

# Get one row per Class Enrollment ID from master
master_covariates <- master_raw %>%
  # Keep only rows that are pre-class mood (to avoid double-counting)
  filter(`Mood Type` == "Mood Before Class") %>%
  select(
    `Class Enrollment ID`,
    `Student Record ID`,
    Instructor,
    `Instructor Years Teaching`,
    `Instructor Experience Level`,
    `Class Type`,
    `Student Experience Level`,
    `Student Years Dancing`,
    `Student Age at Measurement`,
    `Class Length`,
    # Carry DEID age band through if present
    any_of(".deid_age_band")
  ) %>%
  # One row per enrollment × session (some duplicates exist)
  distinct(`Class Enrollment ID`, .keep_all = TRUE)

# Merge onto sessions via Class Enrollment ID
sessions <- sessions %>%
  left_join(
    master_covariates,
    by = c("Class Enrollment: Record ID" = "Class Enrollment ID")
  )

n_with_instructor <- sum(!is.na(sessions$Instructor))
message("  Sessions with instructor data: ", n_with_instructor, " / ", nrow(sessions))

# ====================================================================
# 3) ADD DAY-OF-WEEK AND TIME-OF-DAY
# ====================================================================

# Day of week from session date
sessions <- sessions %>%
  mutate(
    day_of_week = wday(session_date, label = TRUE, abbr = FALSE),
    day_of_week = factor(day_of_week)
  )

# Time of day from class metadata
# Extract day and time directly from Class Name
# Format: "Ballet 1/2 | Monday | 7:10PM | fr24"
sessions <- sessions %>%
  mutate(
    # Extract time string like "7:10PM" or "1:15PM"
    time_str = str_extract(`Class Name`, "\\d{1,2}:\\d{2}[AP]M"),
    # Parse it
    start_time_parsed = suppressWarnings(parse_date_time(time_str, orders = "I:Mp")),
    start_hour = hour(start_time_parsed),
    time_of_day = case_when(
      start_hour < 12 ~ "Morning",
      start_hour < 16 ~ "Afternoon",
      start_hour >= 16 ~ "Evening",
      TRUE ~ NA_character_
    )
  )

n_with_time <- sum(!is.na(sessions$time_of_day))
message("  Sessions with time of day: ", n_with_time, " / ", nrow(sessions))

# ====================================================================
# 4) BUILD STUDENT-LEVEL DATASET
# ====================================================================

if (!USE_DEID) {
  # RAW MODE: exact DOB available
  student_dob <- enrollment_raw %>%
    filter(Consented == 1) %>%
    select(`Student ID`, `Date Of Birth`) %>%
    distinct(`Student ID`, .keep_all = TRUE) %>%
    mutate(DOB = suppressWarnings(mdy(`Date Of Birth`)))
} else {
  # DEID MODE: DOB unavailable; create placeholder
  student_dob <- enrollment_raw %>%
    filter(Consented == 1) %>%
    select(`Student ID`) %>%
    distinct(`Student ID`) %>%
    mutate(DOB = NA_Date_)
}

# Per-student summaries from sessions
students <- sessions %>%
  group_by(`Student ID`) %>%
  summarise(
    n_sessions       = n(),
    mean_mood_pre    = mean(mood_pre, na.rm = TRUE),
    mean_mood_post   = mean(mood_post, na.rm = TRUE),
    mean_mood_delta  = mean(mood_delta, na.rm = TRUE),
    freq_group       = first(freq_group),
    # Most common proficiency level
    proficiency      = {
      x <- na.omit(`Student Experience Level`)
      if (length(x) == 0) NA_character_ else names(sort(table(x), decreasing = TRUE))[1]
    },
    # Most common instructor
    primary_instructor = {
      x <- na.omit(Instructor)
      if (length(x) == 0) NA_character_ else names(sort(table(x), decreasing = TRUE))[1]
    },
    years_dancing    = first(na.omit(`Student Years Dancing`)),
    # In DEID mode, carry through age band from master covariates
    .deid_age_band   = if (USE_DEID) first(na.omit(.deid_age_band)) else NA_character_,
    .groups = "drop"
  )

# Merge DOB for age calculation
students <- students %>%
  left_join(student_dob %>% select(`Student ID`, DOB), by = "Student ID") %>%
  mutate(
    age_at_study = if (!USE_DEID) {
      as.numeric(difftime(ymd("2025-04-01"), DOB, units = "days")) / 365.25
    } else {
      # DEID: age_at_study unavailable as exact value; set NA
      NA_real_
    }
  )

# Merge PANAS
students <- students %>%
  left_join(
    panas_per_student %>%
      select(student_id, PA_Score, NA_Score, AB_Score, Gender, n_panas_surveys = Response_Time),
    by = c("Student ID" = "student_id")
  ) %>%
  left_join(panas_counts, by = c("Student ID" = "student_id"))

message("  Students: ", nrow(students))
message("  Students with PANAS: ", sum(!is.na(students$PA_Score)))
message("  Students with 2+ PANAS: ", sum(students$n_panas >= 2, na.rm = TRUE))

# ====================================================================
# 5) CEILING CATEGORIES (for Figure 4)
# ====================================================================
sessions <- sessions %>%
  mutate(
    pre_int  = suppressWarnings(as.integer(round(mood_pre))),
    post_int = suppressWarnings(as.integer(round(mood_post))),
    high_start = pre_int >= 5L,
    low_start  = pre_int < 5L,
    joy_category = case_when(
      high_start & (post_int >= pre_int)      ~ "Joy Maintenance",
      high_start & (pre_int - post_int >= 1L) ~ "Joy Loss",
      low_start  & (post_int >= 5L)           ~ "Joy Attainment",
      low_start  & (post_int < 5L)            ~ "Joy Missed",
      TRUE ~ NA_character_
    )
  )

# ====================================================================
# 6) SAVE ANALYSIS-READY DATASETS
# ====================================================================
save_and_preview(sessions, "sessions_analytic.csv")
save_and_preview(students, "students_analytic.csv")

# Also save to environment for downstream scripts
message("✅ 03_prepare_analytic_data.R complete.")
message("  Key objects: sessions (", nrow(sessions), " rows), students (",
        nrow(students), " rows)\n")
