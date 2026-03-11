# ===============================================================
# 06_validate.R — Validation harness
# Checks all key statistics and saves a validation log.
# Run this AFTER the full pipeline to confirm reproducibility.
# Supports USE_DEID toggle from 00_setup.R
# ===============================================================

message("── 06_validate.R ──────────────────────────────────────────")

log_file <- file.path(outputs_dir, "validation_log.txt")
log_con  <- file(log_file, open = "wt")
sink(log_con, type = "output")
sink(log_con, type = "message", append = TRUE)

say <- function(msg) cat(msg, "\n")

say("═══════════════════════════════════════════════════════════════")
say("VALIDATION LOG — Dance Mood Replication")
say(paste("Generated:", Sys.time()))
say(paste("Data source:", if (USE_DEID) "DEIDENTIFIED" else "RAW"))
say("═══════════════════════════════════════════════════════════════")

# ---- V1: Session count matches manuscript ----
say("\n── V1: Session count ──")
say(sprintf("Sessions in analytic dataset: %d", nrow(sessions)))
say(sprintf("Unique students: %d", n_distinct(sessions$`Student ID`)))
say(sprintf("Manuscript reports: 4,224 sessions from 256 students"))

# ---- V2: Session-level pre→post ----
say("\n── V2: Session-level paired t-test ──")
tt_sess <- t.test(sessions$mood_post, sessions$mood_pre, paired = TRUE)
d_sess  <- mean(sessions$mood_delta) / sd(sessions$mood_delta)
say(sprintf("n = %d", nrow(sessions)))
say(sprintf("M_pre = %.3f, SD_pre = %.3f", mean(sessions$mood_pre), sd(sessions$mood_pre)))
say(sprintf("M_post = %.3f, SD_post = %.3f", mean(sessions$mood_post), sd(sessions$mood_post)))
say(sprintf("Δ = %.3f", mean(sessions$mood_delta)))
say(sprintf("t(%d) = %.2f, p = %.2e", unname(tt_sess$parameter), unname(tt_sess$statistic), tt_sess$p.value))
say(sprintf("d = %.3f", d_sess))
say(sprintf("95%% CI: [%.4f, %.4f]", tt_sess$conf.int[1], tt_sess$conf.int[2]))

# ---- V3: Per-student paired t-test ----
say("\n── V3: Per-student paired t-test ──")
ps <- students %>% filter(!is.na(mean_mood_pre), !is.na(mean_mood_post)) %>%
  mutate(diff = mean_mood_post - mean_mood_pre)
tt_ps <- t.test(ps$mean_mood_post, ps$mean_mood_pre, paired = TRUE)
dz_ps <- mean(ps$diff) / sd(ps$diff)
say(sprintf("n = %d students", nrow(ps)))
say(sprintf("Δ = %.3f", mean(ps$diff)))
say(sprintf("t(%d) = %.2f, p = %.2e", unname(tt_ps$parameter), unname(tt_ps$statistic), tt_ps$p.value))
say(sprintf("dz = %.3f", dz_ps))
say(sprintf("95%% CI: [%.4f, %.4f]", tt_ps$conf.int[1], tt_ps$conf.int[2]))

# ---- V4: Frequency cohort distribution ----
say("\n── V4: Frequency cohort distribution ──")
cohort_check <- students %>% count(freq_group)
print(cohort_check)

# ---- V5: Ceiling-aware outcomes ----
say("\n── V5: Ceiling-aware outcomes ──")
joy_tab <- sessions %>%
  filter(!is.na(freq_group), !is.na(joy_category)) %>%
  count(freq_group, joy_category) %>%
  group_by(freq_group) %>%
  mutate(pct = 100 * n / sum(n)) %>%
  ungroup()
print(joy_tab %>% arrange(freq_group, joy_category))

# ---- V6: PANAS-C scoring validation ----
say("\n── V6: PANAS-C scoring ──")
say(sprintf("Total scored invitations in window: %d", nrow(panas_surveys)))
say(sprintf("Per-student (latest): %d students", nrow(panas_per_student)))
say(sprintf("PA range: [%.0f, %.0f] (theoretical: 12-60)", min(panas_per_student$PA_Score), max(panas_per_student$PA_Score)))
say(sprintf("NA range: [%.0f, %.0f] (theoretical: 15-75)", min(panas_per_student$NA_Score), max(panas_per_student$NA_Score)))
say(sprintf("Scores exceeding bounds: PA>60=%d, NA>75=%d",
            sum(panas_per_student$PA_Score > 60), sum(panas_per_student$NA_Score > 75)))

# ---- V7: PANAS convergent validity (overall) ----
say("\n── V7: Convergent validity ──")
if (exists("fig10_merged") && nrow(fig10_merged) > 0) {
  cv <- cor.test(fig10_merged$mean_mood_post_window, fig10_merged$PA_Score)
  say(sprintf("Overall: n=%d, r=%.3f, p=%.4f", nrow(fig10_merged), unname(cv$estimate), cv$p.value))
  if (exists("fig10_by_freq")) {
    say("By frequency group:")
    print(fig10_by_freq)
  }
} else {
  say("fig10_merged not available — run 05_figures.R first")
}

# ---- V8: Data completeness ----
say("\n── V8: Data completeness ──")
say(sprintf("Sessions with instructor data: %d / %d (%.1f%%)",
            sum(!is.na(sessions$Instructor)), nrow(sessions),
            100 * mean(!is.na(sessions$Instructor))))
say(sprintf("Sessions with class type: %d / %d (%.1f%%)",
            sum(!is.na(sessions$class_type)), nrow(sessions),
            100 * mean(!is.na(sessions$class_type))))
say(sprintf("Sessions with day of week: %d / %d (%.1f%%)",
            sum(!is.na(sessions$day_of_week)), nrow(sessions),
            100 * mean(!is.na(sessions$day_of_week))))
say(sprintf("Students with proficiency: %d / %d (%.1f%%)",
            sum(!is.na(students$proficiency)), nrow(students),
            100 * mean(!is.na(students$proficiency))))

if (!USE_DEID) {
  say(sprintf("Students with age: %d / %d (%.1f%%)",
              sum(!is.na(students$age_at_study)), nrow(students),
              100 * mean(!is.na(students$age_at_study))))
} else {
  n_with_band <- sum(!is.na(students$.deid_age_band) & students$.deid_age_band != "")
  say(sprintf("Students with age band (DEID): %d / %d (%.1f%%)",
              n_with_band, nrow(students),
              100 * n_with_band / nrow(students)))
}

say(sprintf("Students with PANAS: %d / %d (%.1f%%)",
            sum(!is.na(students$PA_Score)), nrow(students),
            100 * mean(!is.na(students$PA_Score))))

say("\n═══════════════════════════════════════════════════════════════")
say("VALIDATION COMPLETE")
say("═══════════════════════════════════════════════════════════════")

# Close the log
sink(type = "message")
sink(type = "output")
close(log_con)

# Also print to console
cat(readLines(log_file), sep = "\n")

message("\n✅ 06_validate.R complete. Log saved to ", log_file, "\n")
