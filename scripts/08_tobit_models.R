# ===============================================================
# 08_tobit_models.R — Censored (Tobit) regression for ceiling effects
#
# Rationale: Post-class mood is right-censored at 7 (scale max).
# 28.8% of sessions hit the ceiling (post = 7).
# Standard MLM treats 7 as the true value, but it may be
# "7 or higher" on the latent scale. Tobit regression
# models this censoring explicitly.
#
# This addresses a key limitation: the frequency effect
# may have been attenuated in standard MLM because
# higher-frequency dancers start higher and are more
# likely to be ceiling-compressed.
#
# Requires: AER, sandwich, lmtest
# ===============================================================

message("── 08_tobit_models.R ──────────────────────────────────────")

# ---- Install/load required packages ----
required_pkgs <- c("AER", "sandwich", "lmtest")
for (pkg in required_pkgs) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    message("  Installing ", pkg, "...")
    install.packages(pkg, repos = "https://cloud.r-project.org")
  }
}

suppressPackageStartupMessages({
  library(AER)
  library(sandwich)
  library(lmtest)
})

# ====================================================================
# 1) DOCUMENT THE CEILING PROBLEM
# ====================================================================

cat("\n══════════════════════════════════════════════════════════════\n")
cat("CEILING EFFECTS ANALYSIS\n")
cat("══════════════════════════════════════════════════════════════\n")

# Use the same filtered dataset from MLM
tobit_data <- sessions %>%
  filter(
    !is.na(mood_pre),
    !is.na(mood_post),
    !is.na(freq_group),
    !is.na(`Student Experience Level`),
    !is.na(class_type),
    !is.na(day_of_week),
    !is.na(time_of_day),
    !is.na(`Instructor Experience Level`),
    !class_type %in% c("Tap", "Other")
  ) %>%
  mutate(
    student_id = factor(`Student ID`),
    proficiency = factor(`Student Experience Level`,
                         levels = c("Beginner", "Intermediate", "Advanced", "Expert")),
    inst_exp = factor(`Instructor Experience Level`,
                      levels = c("Beginner", "Intermediate", "Advanced", "Expert")),
    class_type = factor(class_type),
    freq_group = factor(freq_group, levels = c("1-3", "4-6", "7+")),
    time_of_day = factor(time_of_day, levels = c("Morning", "Afternoon", "Evening")),
    day_of_week = factor(day_of_week),
    mood_pre_c = mood_pre - mean(mood_pre, na.rm = TRUE)
  )

# Ceiling summary
cat(sprintf("\nAnalytic sample: %d sessions from %d students\n", nrow(tobit_data), n_distinct(tobit_data$student_id)))
cat(sprintf("Right-censored (post = 7): %d (%.1f%%)\n",
            sum(tobit_data$mood_post == 7), 100 * mean(tobit_data$mood_post == 7)))
cat(sprintf("Left-censored  (post = 1): %d (%.1f%%)\n",
            sum(tobit_data$mood_post == 1), 100 * mean(tobit_data$mood_post == 1)))

# By frequency
cat("\nCeiling rates by frequency cohort:\n")
ceiling_by_freq <- tobit_data %>%
  group_by(freq_group) %>%
  summarise(
    n = n(),
    mean_pre = mean(mood_pre),
    mean_post = mean(mood_post),
    pct_pre_7 = 100 * mean(mood_pre == 7),
    pct_post_7 = 100 * mean(mood_post == 7),
    pct_pre_ge6 = 100 * mean(mood_pre >= 6),
    pct_post_ge6 = 100 * mean(mood_post >= 6),
    .groups = "drop"
  )
print(ceiling_by_freq)

# ====================================================================
# 2) TOBIT MODEL T1: Pre-mood + Frequency (comparable to MLM M2)
# Upper limit = 7, lower limit = 1
# ====================================================================

cat("\n── Tobit T1: Pre-Mood + Frequency ──────────────────────────\n")

t1 <- tobit(
  mood_post ~ mood_pre_c + freq_group,
  left = 1, right = 7,
  data = tobit_data
)

# Cluster-robust standard errors (clustered by student)
vcov_cl_t1 <- vcovCL(t1, cluster = tobit_data$student_id, type = "HC1")
ct1 <- coeftest(t1, vcov = vcov_cl_t1)

cat("Tobit T1 with cluster-robust SEs (clustered by student):\n")
print(ct1)

cat(sprintf("\nLog-likelihood: %.1f\n", logLik(t1)))
cat(sprintf("Scale (sigma):  %.4f\n", t1$scale))

# ====================================================================
# 3) TOBIT MODEL T2: Full covariates (comparable to MLM M3)
# ====================================================================

cat("\n── Tobit T2: Full Model ────────────────────────────────────\n")

t2 <- tobit(
  mood_post ~ mood_pre_c + freq_group + proficiency + class_type +
    time_of_day + day_of_week + inst_exp,
  left = 1, right = 7,
  data = tobit_data
)

vcov_cl_t2 <- vcovCL(t2, cluster = tobit_data$student_id, type = "HC1")
ct2 <- coeftest(t2, vcov = vcov_cl_t2)

cat("Tobit T2 with cluster-robust SEs (clustered by student):\n")
print(ct2)

cat(sprintf("\nLog-likelihood: %.1f\n", logLik(t2)))
cat(sprintf("Scale (sigma):  %.4f\n", t2$scale))

# ====================================================================
# 4) TOBIT MODEL T3: Interaction (frequency × pre-class mood)
# Tests: Does frequency moderate the pre→post relationship
# when ceiling compression is modeled?
# ====================================================================

cat("\n── Tobit T3: Frequency × Pre-Mood Interaction ─────────────\n")

t3 <- tobit(
  mood_post ~ mood_pre_c * freq_group + proficiency + class_type +
    time_of_day + day_of_week + inst_exp,
  left = 1, right = 7,
  data = tobit_data
)

vcov_cl_t3 <- vcovCL(t3, cluster = tobit_data$student_id, type = "HC1")
ct3 <- coeftest(t3, vcov = vcov_cl_t3)

cat("Tobit T3 with cluster-robust SEs:\n")
print(ct3)

# LR test: does interaction improve fit?
cat("\nLR test T2 vs T3 (interaction):\n")
print(lrtest(t2, t3))

# ====================================================================
# 5) COMPARE STANDARD MLM vs TOBIT ESTIMATES
# ====================================================================

cat("\n══════════════════════════════════════════════════════════════\n")
cat("COMPARISON: STANDARD MLM vs TOBIT\n")
cat("══════════════════════════════════════════════════════════════\n")

# Extract key coefficients
compare_df <- tibble(
  Term = c("Intercept", "Pre-mood (centered)", "Freq 4-6 vs 1-3", "Freq 7+ vs 1-3"),
  MLM_est = fixef(m3)[1:4],
  MLM_p = summary(m3)$coefficients[1:4, "Pr(>|t|)"],
  Tobit_est = coef(t2)[1:4],
  Tobit_p = ct2[1:4, "Pr(>|z|)"],
  Tobit_raw_se = summary(t2)$coefficients[1:4, "Std. Error"],
  Tobit_robust_se = ct2[1:4, "Std. Error"]
)

cat("\nKey coefficient comparison:\n")
print(compare_df, width = 120)

# ====================================================================
# 6) MARGINAL EFFECTS (Tobit-adjusted means by frequency)
# ====================================================================

cat("\n── Marginal Effects: Tobit-Adjusted Means ──────────────────\n")

# Predicted latent values (uncensored) by frequency
for (fg in c("1-3", "4-6", "7+")) {
  pred_data <- tobit_data %>%
    filter(freq_group == fg)
  
  # Predicted latent value (may exceed 7)
  latent_pred <- predict(t2, newdata = pred_data, type = "response")
  
  # Observed
  obs_mean <- mean(pred_data$mood_post)
  latent_mean <- mean(latent_pred)
  
  cat(sprintf("  %s/wk: Observed mean = %.3f, Tobit predicted = %.3f, Difference = %.3f\n",
              fg, obs_mean, latent_mean, latent_mean - obs_mean))
}

# ====================================================================
# 7) QUANTIFY CEILING COMPRESSION EFFECT
# ====================================================================

cat("\n── Ceiling Compression Analysis ────────────────────────────\n")

# For each frequency group, what proportion of the "true" effect
# is hidden by the ceiling?
for (fg in c("1-3", "4-6", "7+")) {
  sub <- tobit_data %>% filter(freq_group == fg)
  n_total <- nrow(sub)
  n_censored <- sum(sub$mood_post == 7)
  
  # Among censored observations, what was pre-class mood?
  censored_pre_mean <- mean(sub$mood_pre[sub$mood_post == 7])
  uncensored_delta <- mean(sub$mood_delta[sub$mood_post < 7])
  censored_delta <- mean(sub$mood_delta[sub$mood_post == 7])
  
  cat(sprintf("\n  %s/wk (n=%d, %d censored = %.1f%%):\n", 
              fg, n_total, n_censored, 100 * n_censored / n_total))
  cat(sprintf("    Uncensored sessions: mean Δ = %.3f (n=%d)\n",
              uncensored_delta, n_total - n_censored))
  cat(sprintf("    Censored sessions:   mean Δ = %.3f (n=%d, observed)\n",
              censored_delta, n_censored))
  cat(sprintf("    Censored pre-mean:   %.2f (these students started high)\n",
              censored_pre_mean))
  cat(sprintf("    Minimum hidden improvement: %.3f per censored session\n",
              7 - censored_pre_mean - censored_delta))
}

# ====================================================================
# 8) SAVE RESULTS
# ====================================================================

# Full output to file
sink(file.path(outputs_dir, "tobit_full_output.txt"))
cat("═══════════════════════════════════════════════════════════════\n")
cat("TOBIT (CENSORED) REGRESSION OUTPUT — Dance Mood Study\n")
cat(paste("Generated:", Sys.time(), "\n"))
cat("═══════════════════════════════════════════════════════════════\n")

cat("\n\n### CEILING SUMMARY ###\n")
print(ceiling_by_freq)

cat("\n\n### TOBIT T1: Pre-Mood + Frequency ###\n")
cat("Cluster-robust SEs:\n")
print(ct1)

cat("\n\n### TOBIT T2: Full Model ###\n")
cat("Cluster-robust SEs:\n")
print(ct2)

cat("\n\n### TOBIT T3: Interaction ###\n")
cat("Cluster-robust SEs:\n")
print(ct3)

cat("\n\n### MLM vs TOBIT COMPARISON ###\n")
print(compare_df)

sink()

save_and_preview(compare_df, "tobit_vs_mlm_comparison.csv")
save_and_preview(ceiling_by_freq, "ceiling_rates_by_freq.csv")

message("\n✅ 08_tobit_models.R complete.")
message("  Full output: ", file.path(outputs_dir, "tobit_full_output.txt"))
message("  Comparison:  ", file.path(outputs_dir, "tobit_vs_mlm_comparison.csv"))
message("  Ceiling:     ", file.path(outputs_dir, "ceiling_rates_by_freq.csv"), "\n")