# ===============================================================
# DIAGNOSTIC: Run this AFTER 03_prepare_analytic_data.R completes
# and BEFORE 07_multilevel_models.R
# Paste output back to Claude
# ===============================================================

cat("\n══════════ DIAGNOSTIC START ══════════\n")
cat("USE_DEID:", USE_DEID, "\n")

# 1) Sessions object dimensions
cat("\n── sessions object ──\n")
cat("Rows:", nrow(sessions), "\n")
cat("Cols:", ncol(sessions), "\n")
cat("Column names:\n")
cat(paste(names(sessions), collapse = "\n"), "\n")

# 2) Key columns: NA counts
cat("\n── NA counts in sessions ──\n")
check_cols <- c("mood_pre", "mood_post", "freq_group", "Student Experience Level",
                "class_type", "day_of_week", "time_of_day", 
                "Instructor Experience Level", "Instructor")
for (col in check_cols) {
  if (col %in% names(sessions)) {
    cat(sprintf("  %-30s: %d NA / %d total (%.1f%% valid)\n",
                col, sum(is.na(sessions[[col]])), nrow(sessions),
                100 * mean(!is.na(sessions[[col]]))))
  } else {
    cat(sprintf("  %-30s: *** COLUMN MISSING ***\n", col))
  }
}

# 3) Factor levels
cat("\n── freq_group values ──\n")
print(table(sessions$freq_group, useNA = "always"))

cat("\n── class_type values ──\n")
print(table(sessions$class_type, useNA = "always"))

cat("\n── Instructor Experience Level values ──\n")
print(table(sessions$`Instructor Experience Level`, useNA = "always"))

cat("\n── Student Experience Level values ──\n")
print(table(sessions$`Student Experience Level`, useNA = "always"))

cat("\n── time_of_day values ──\n")
print(table(sessions$time_of_day, useNA = "always"))

cat("\n── day_of_week values ──\n")
print(table(sessions$day_of_week, useNA = "always"))

# 4) Sample the enrollment join
cat("\n── Enrollment ID join check ──\n")
cat("Sample Class Enrollment: Record ID values:\n")
print(head(sessions$`Class Enrollment: Record ID`, 5))
cat("Sample Instructor values after join:\n")
print(head(sessions$Instructor, 10))

# 5) Simulate the exact MLM filter chain
cat("\n── MLM filter chain simulation ──\n")
tmp <- sessions
cat(sprintf("Start: %d rows, %d students\n", nrow(tmp), n_distinct(tmp$`Student ID`)))

tmp <- tmp %>% filter(!is.na(mood_pre), !is.na(mood_post))
cat(sprintf("After mood filter: %d rows\n", nrow(tmp)))

tmp <- tmp %>% filter(!is.na(freq_group))
cat(sprintf("After freq_group filter: %d rows\n", nrow(tmp)))

tmp <- tmp %>% filter(!is.na(`Student Experience Level`))
cat(sprintf("After Student Exp filter: %d rows, %d students\n", nrow(tmp), n_distinct(tmp$`Student ID`)))

tmp <- tmp %>% filter(!is.na(class_type))
cat(sprintf("After class_type filter: %d rows\n", nrow(tmp)))

tmp <- tmp %>% filter(!is.na(day_of_week))
cat(sprintf("After day_of_week filter: %d rows\n", nrow(tmp)))

tmp <- tmp %>% filter(!is.na(time_of_day))
cat(sprintf("After time_of_day filter: %d rows\n", nrow(tmp)))

tmp <- tmp %>% filter(!is.na(`Instructor Experience Level`))
cat(sprintf("After Instructor Exp filter: %d rows, %d students\n", nrow(tmp), n_distinct(tmp$`Student ID`)))

tmp <- tmp %>% filter(!class_type %in% c("Tap", "Other"))
cat(sprintf("After Tap/Other exclusion: %d rows, %d students\n", nrow(tmp), n_distinct(tmp$`Student ID`)))

cat("\nFinal freq_group distribution:\n")
print(table(tmp$freq_group, useNA = "always"))

cat("\n══════════ DIAGNOSTIC END ══════════\n")
