# ===============================================================
# 04_descriptives.R — Sample descriptives and Table 1
# Supports USE_DEID toggle from 00_setup.R
# ===============================================================

message("── 04_descriptives.R ──────────────────────────────────────")

# ====================================================================
# 1) SAMPLE OVERVIEW
# ====================================================================
cat("\n══════════════════════════════════════════════════════════════\n")
cat("SAMPLE OVERVIEW\n")
cat("══════════════════════════════════════════════════════════════\n")
cat(sprintf("Data source: %s\n", if (USE_DEID) "DEIDENTIFIED" else "RAW"))
cat(sprintf("Total paired sessions:   %d\n", nrow(sessions)))
cat(sprintf("Unique students:         %d\n", nrow(students)))
cat(sprintf("Sessions per student:    M=%.1f, Mdn=%.0f, range=[%d, %d]\n",
            mean(students$n_sessions), median(students$n_sessions),
            min(students$n_sessions), max(students$n_sessions)))

# ====================================================================
# 2) FREQUENCY COHORTS
# ====================================================================
cat("\n── Frequency Cohorts ──\n")
cohort_tab <- students %>%
  filter(!is.na(freq_group)) %>%
  count(freq_group) %>%
  mutate(
    pct = 100 * n / sum(n),
    sessions = map_int(freq_group, ~ sum(sessions$freq_group == .x, na.rm = TRUE))
  )
print(cohort_tab)

# ====================================================================
# 3) AGE
# ====================================================================
cat("\n── Age Distribution ──\n")

if (!USE_DEID) {
  # RAW MODE: continuous age available
  valid_ages <- students %>% filter(!is.na(age_at_study), age_at_study >= 4, age_at_study <= 18)
  cat(sprintf("  N with valid age: %d / %d\n", nrow(valid_ages), nrow(students)))
  cat(sprintf("  M=%.1f, SD=%.1f, Mdn=%.1f, range=[%.1f, %.1f]\n",
              mean(valid_ages$age_at_study), sd(valid_ages$age_at_study),
              median(valid_ages$age_at_study),
              min(valid_ages$age_at_study), max(valid_ages$age_at_study)))

  age_groups <- valid_ages %>%
    mutate(age_group = cut(age_at_study, breaks = c(4, 6, 8, 10, 12, 14, 18),
                           labels = c("5-6", "7-8", "9-10", "11-12", "13-14", "15-17"))) %>%
    count(age_group) %>%
    mutate(pct = 100 * n / sum(n))
  print(age_groups)

} else {
  # DEID MODE: only age bands available (from .deid_age_band in students)
  cat("  [DEID mode: exact ages unavailable; reporting age bands]\n")

  valid_bands <- c("5-8", "9-12", "13-15", "16-18")
  age_band_tab <- students %>%
    filter(.deid_age_band %in% valid_bands) %>%
    count(age_band = .deid_age_band) %>%
    mutate(
      age_band = factor(age_band, levels = valid_bands),
      pct = 100 * n / sum(n)
    ) %>%
    arrange(age_band)

  cat(sprintf("  N with valid age band: %d / %d\n", sum(age_band_tab$n), nrow(students)))
  print(age_band_tab)
}

# ====================================================================
# 4) GENDER (from PANAS respondents)
# ====================================================================
cat("\n── Gender (PANAS respondents) ──\n")
gender_tab <- students %>%
  filter(!is.na(Gender)) %>%
  count(Gender) %>%
  mutate(pct = 100 * n / sum(n))
print(gender_tab)
cat(sprintf("  Gender available for: %d / %d students\n",
            sum(!is.na(students$Gender)), nrow(students)))

# ====================================================================
# 5) PROFICIENCY
# ====================================================================
cat("\n── Student Proficiency ──\n")
prof_tab <- students %>%
  filter(!is.na(proficiency)) %>%
  count(proficiency) %>%
  mutate(pct = 100 * n / sum(n)) %>%
  arrange(match(proficiency, c("Beginner", "Intermediate", "Advanced", "Expert")))
print(prof_tab)

# ====================================================================
# 6) YEARS DANCING
# ====================================================================
cat("\n── Years of Dance Experience ──\n")
yrs <- students %>% filter(!is.na(years_dancing))
cat(sprintf("  N: %d, M=%.1f, SD=%.1f, range=[%.0f, %.0f]\n",
            nrow(yrs), mean(yrs$years_dancing), sd(yrs$years_dancing),
            min(yrs$years_dancing), max(yrs$years_dancing)))

# ====================================================================
# 7) CLASS TYPE
# ====================================================================
cat("\n── Class Type Distribution ──\n")
type_tab <- sessions %>%
  count(class_type, sort = TRUE) %>%
  mutate(
    pct = 100 * n / sum(n),
    n_students = map_int(class_type, ~ n_distinct(sessions$`Student ID`[sessions$class_type == .x]))
  )
print(type_tab)

# ====================================================================
# 8) STUDIO LOCATIONS
# ====================================================================
cat("\n── Studio Locations ──\n")
if (!USE_DEID) {
  loc_tab <- sessions %>%
    group_by(location) %>%
    summarise(sessions = n(), students = n_distinct(`Student ID`), .groups = "drop") %>%
    arrange(desc(sessions))
  print(loc_tab)
} else {
  cat("  [DEID mode: location codes removed for deidentification]\n")
  cat(sprintf("  All %d sessions coded as 'Deidentified'\n", nrow(sessions)))
}

# ====================================================================
# 9) INSTRUCTORS
# ====================================================================
cat("\n── Instructors ──\n")
inst_tab <- sessions %>%
  filter(!is.na(Instructor)) %>%
  group_by(Instructor, `Instructor Experience Level`, `Instructor Years Teaching`) %>%
  summarise(sessions = n(), students = n_distinct(`Student ID`), .groups = "drop") %>%
  arrange(desc(sessions))
cat(sprintf("  Unique instructors: %d\n", nrow(inst_tab)))
if (USE_DEID) {
  cat("  [DEID mode: instructor names replaced with anonymous codes]\n")
}
print(inst_tab)

# ====================================================================
# 10) MOOD DESCRIPTIVES
# ====================================================================
cat("\n── Mood Descriptives ──\n")
cat(sprintf("  Pre-class:   M=%.3f, SD=%.3f\n", mean(sessions$mood_pre), sd(sessions$mood_pre)))
cat(sprintf("  Post-class:  M=%.3f, SD=%.3f\n", mean(sessions$mood_post), sd(sessions$mood_post)))
cat(sprintf("  Delta:       M=%.3f, SD=%.3f\n", mean(sessions$mood_delta), sd(sessions$mood_delta)))

# ====================================================================
# 11) PANAS DESCRIPTIVES
# ====================================================================
cat("\n── PANAS-C Descriptives ──\n")
panas_students <- students %>% filter(!is.na(PA_Score))
cat(sprintf("  Students with PANAS: %d\n", nrow(panas_students)))
cat(sprintf("  PA Score: M=%.1f, SD=%.1f, range=[%.0f, %.0f]\n",
            mean(panas_students$PA_Score), sd(panas_students$PA_Score),
            min(panas_students$PA_Score), max(panas_students$PA_Score)))
cat(sprintf("  NA Score: M=%.1f, SD=%.1f, range=[%.0f, %.0f]\n",
            mean(panas_students$NA_Score), sd(panas_students$NA_Score),
            min(panas_students$NA_Score), max(panas_students$NA_Score)))

message("\n✅ 04_descriptives.R complete.\n")
