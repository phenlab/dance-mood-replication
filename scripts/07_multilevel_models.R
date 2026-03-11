# ===============================================================
# 07_multilevel_models.R — Multilevel (mixed-effects) models
#
# Addresses Reviewer 4's core demand:
#   "simple pre-posts do not work... there is a lot of nuance
#    that is smoothed out by just reporting the pre-post scores.
#    Need statistical consultation."
#
# Structure: Sessions (Level 1) nested within Students (Level 2)
# Outcome: Post-class mood (with pre-class mood as covariate)
# Covariates: class type, frequency cohort, proficiency,
#   day of week, time of day, instructor experience
#
# Requires: lme4, lmerTest, performance, MuMIn
# ===============================================================

message("── 07_multilevel_models.R ──────────────────────────────────")

# ---- Install/load required packages ----
required_pkgs <- c("lme4", "lmerTest", "performance", "MuMIn")
for (pkg in required_pkgs) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    message("  Installing ", pkg, "...")
    install.packages(pkg, repos = "https://cloud.r-project.org")
  }
}

suppressPackageStartupMessages({
  library(lme4)
  library(lmerTest)  # overrides lme4's lmer with p-values via Satterthwaite
  library(performance)
  library(MuMIn)
})

# ====================================================================
# 1) PREPARE MODELING DATASET
# ====================================================================

# Start from the sessions object created in 03_prepare_analytic_data.R
mlm_data <- sessions %>%
  filter(
    !is.na(mood_pre),
    !is.na(mood_post),
    !is.na(freq_group),
    !is.na(`Student Experience Level`),
    !is.na(class_type),
    !is.na(day_of_week),
    !is.na(time_of_day),
    !is.na(`Instructor Experience Level`),
    !class_type %in% c("Tap", "Other")  # too few observations
  ) %>%
  mutate(
    # Factor coding
    student_id = factor(`Student ID`),
    instructor = factor(Instructor),
    proficiency = factor(`Student Experience Level`,
                         levels = c("Beginner", "Intermediate", "Advanced", "Expert")),
    inst_exp = factor(`Instructor Experience Level`,
                      levels = c("Beginner", "Intermediate", "Advanced", "Expert")),
    class_type = factor(class_type),
    freq_group = factor(freq_group, levels = c("1-3", "4-6", "7+")),
    time_of_day = factor(time_of_day, levels = c("Morning", "Afternoon", "Evening")),
    day_of_week = factor(day_of_week),
    # Grand-mean center pre-class mood (aids interpretation)
    mood_pre_c = mood_pre - mean(mood_pre, na.rm = TRUE)
  )

cat("\n══════════════════════════════════════════════════════════════\n")
cat("MULTILEVEL MODELING — ANALYTIC SAMPLE\n")
cat("══════════════════════════════════════════════════════════════\n")
cat(sprintf("Sessions:  %d\n", nrow(mlm_data)))
cat(sprintf("Students:  %d\n", n_distinct(mlm_data$student_id)))
cat(sprintf("Instructors: %d\n", n_distinct(mlm_data$instructor)))
cat(sprintf("\nSessions per student: M=%.1f, Mdn=%.0f, range=[%d, %d]\n",
            mean(table(mlm_data$student_id)),
            median(table(mlm_data$student_id)),
            min(table(mlm_data$student_id)),
            max(table(mlm_data$student_id))))

# ====================================================================
# MODEL 0: NULL (unconditional means) model
# Purpose: Estimate ICC — how much mood variance is between vs within students
# ====================================================================

cat("\n── Model 0: Null (Unconditional Means) ─────────────────────\n")

m0 <- lmer(mood_post ~ 1 + (1 | student_id), data = mlm_data, REML = TRUE)

icc_val <- performance::icc(m0)
cat(sprintf("ICC (adjusted):  %.3f\n", icc_val$ICC_adjusted))
cat(sprintf("ICC (conditional): %.3f\n", icc_val$ICC_conditional))
cat("Interpretation: %.0f%% of variance in post-class mood is between students;\n")
cat(sprintf("  %.0f%% is within students (session-to-session).\n",
            100 * (1 - icc_val$ICC_adjusted)))

cat("\nVariance components:\n")
vc0 <- as.data.frame(VarCorr(m0))
cat(sprintf("  Between-student (τ²): %.4f\n", vc0$vcov[1]))
cat(sprintf("  Within-student  (σ²): %.4f\n", vc0$vcov[2]))

# ====================================================================
# MODEL 1: Pre-class mood only (ANCOVA-style)
# Purpose: Baseline — does post-class mood differ after controlling for entry mood?
# ====================================================================

cat("\n── Model 1: Pre-Class Mood as Covariate ────────────────────\n")

m1 <- lmer(mood_post ~ mood_pre_c + (1 | student_id), data = mlm_data, REML = TRUE)

cat("Fixed effects:\n")
print(summary(m1)$coefficients)
cat(sprintf("\nMarginal R²:     %.3f\n", r.squaredGLMM(m1)[1, "R2m"]))
cat(sprintf("Conditional R²:  %.3f\n", r.squaredGLMM(m1)[1, "R2c"]))

# ====================================================================
# MODEL 2: Add frequency cohort
# Purpose: Test dose-response after controlling for entry mood
# ====================================================================

cat("\n── Model 2: + Frequency Cohort ─────────────────────────────\n")

m2 <- lmer(mood_post ~ mood_pre_c + freq_group + (1 | student_id), data = mlm_data, REML = TRUE)

cat("Fixed effects:\n")
print(summary(m2)$coefficients)
cat(sprintf("\nMarginal R²:     %.3f\n", r.squaredGLMM(m2)[1, "R2m"]))
cat(sprintf("Conditional R²:  %.3f\n", r.squaredGLMM(m2)[1, "R2c"]))

# Likelihood ratio test: does frequency improve fit?
cat("\nLR test M1 vs M2 (frequency effect):\n")
print(anova(m1, m2, refit = FALSE))

# ====================================================================
# MODEL 3: Full model with all Level-1 covariates
# Purpose: Address R4 — include class type, day, time, instructor
# ====================================================================

cat("\n── Model 3: Full Model (All Covariates) ────────────────────\n")

m3 <- lmer(
  mood_post ~ mood_pre_c + freq_group + proficiency + class_type +
    time_of_day + day_of_week + inst_exp + (1 | student_id),
  data = mlm_data, REML = TRUE
)

cat("Fixed effects:\n")
s3 <- summary(m3)
print(s3$coefficients)
cat(sprintf("\nMarginal R²:     %.3f\n", r.squaredGLMM(m3)[1, "R2m"]))
cat(sprintf("Conditional R²:  %.3f\n", r.squaredGLMM(m3)[1, "R2c"]))

# LR test: do covariates improve over frequency-only?
cat("\nLR test M2 vs M3 (covariates):\n")
print(anova(m2, m3, refit = FALSE))

# ====================================================================
# MODEL 4: Add random slopes for pre-class mood
# Purpose: Test whether the pre→post relationship varies by student
# ====================================================================

cat("\n── Model 4: Random Slopes for Pre-Class Mood ───────────────\n")

m4 <- lmer(
  mood_post ~ mood_pre_c + freq_group + proficiency + class_type +
    time_of_day + day_of_week + inst_exp + (1 + mood_pre_c | student_id),
  data = mlm_data, REML = TRUE,
  control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 100000))
)

cat("Fixed effects:\n")
print(summary(m4)$coefficients)
cat(sprintf("\nMarginal R²:     %.3f\n", r.squaredGLMM(m4)[1, "R2m"]))
cat(sprintf("Conditional R²:  %.3f\n", r.squaredGLMM(m4)[1, "R2c"]))

# LR test: do random slopes improve fit?
cat("\nLR test M3 vs M4 (random slopes):\n")
print(anova(m3, m4, refit = FALSE))

# Random effects summary
cat("\nRandom effects variance:\n")
vc4 <- as.data.frame(VarCorr(m4))
print(vc4)

# ====================================================================
# MODEL 5: Crossed random effects (student + instructor)
# Purpose: Partition instructor-level variance
# ====================================================================

cat("\n── Model 5: Crossed Random Effects (Student + Instructor) ──\n")

m5 <- lmer(
  mood_post ~ mood_pre_c + freq_group + proficiency + class_type +
    time_of_day + day_of_week + inst_exp +
    (1 | student_id) + (1 | instructor),
  data = mlm_data, REML = TRUE
)

cat("Fixed effects:\n")
print(summary(m5)$coefficients)
cat(sprintf("\nMarginal R²:     %.3f\n", r.squaredGLMM(m5)[1, "R2m"]))
cat(sprintf("Conditional R²:  %.3f\n", r.squaredGLMM(m5)[1, "R2c"]))

cat("\nRandom effects:\n")
vc5 <- as.data.frame(VarCorr(m5))
cat(sprintf("  Student  (τ²): %.4f (SD=%.4f)\n", vc5$vcov[vc5$grp == "student_id"], vc5$sdcor[vc5$grp == "student_id"]))
cat(sprintf("  Instructor (τ²): %.4f (SD=%.4f)\n", vc5$vcov[vc5$grp == "instructor"], vc5$sdcor[vc5$grp == "instructor"]))
cat(sprintf("  Residual (σ²): %.4f (SD=%.4f)\n", vc5$vcov[vc5$grp == "Residual"], vc5$sdcor[vc5$grp == "Residual"]))

# LR test
cat("\nLR test M3 vs M5 (adding instructor random effect):\n")
print(anova(m3, m5, refit = FALSE))

# ====================================================================
# MODEL COMPARISON TABLE
# ====================================================================

cat("\n══════════════════════════════════════════════════════════════\n")
cat("MODEL COMPARISON SUMMARY\n")
cat("══════════════════════════════════════════════════════════════\n")

model_comp <- tibble(
  Model = c("M0: Null", "M1: Pre-mood", "M2: + Frequency",
            "M3: + All covariates", "M4: + Random slopes", "M5: + Instructor RE"),
  AIC = c(AIC(m0), AIC(m1), AIC(m2), AIC(m3), AIC(m4), AIC(m5)),
  BIC = c(BIC(m0), BIC(m1), BIC(m2), BIC(m3), BIC(m4), BIC(m5)),
  R2_marginal = c(
    0, r.squaredGLMM(m1)[1, "R2m"], r.squaredGLMM(m2)[1, "R2m"],
    r.squaredGLMM(m3)[1, "R2m"], r.squaredGLMM(m4)[1, "R2m"],
    r.squaredGLMM(m5)[1, "R2m"]
  ),
  R2_conditional = c(
    r.squaredGLMM(m0)[1, "R2c"], r.squaredGLMM(m1)[1, "R2c"],
    r.squaredGLMM(m2)[1, "R2c"], r.squaredGLMM(m3)[1, "R2c"],
    r.squaredGLMM(m4)[1, "R2c"], r.squaredGLMM(m5)[1, "R2c"]
  )
)

print(model_comp)

# ====================================================================
# EFFECT SIZES AND CONFIDENCE INTERVALS FOR BEST MODEL
# ====================================================================

cat("\n── Effect Sizes: Best Model (M3) Fixed Effects ─────────────\n")

# Use confint for 95% CIs (Wald method for speed)
ci3 <- confint(m3, method = "Wald", oldNames = FALSE)
fe3 <- fixef(m3)
se3 <- summary(m3)$coefficients[, "Std. Error"]

effects_table <- tibble(
  Term = names(fe3),
  Estimate = unname(fe3),
  SE = unname(se3),
  CI_lower = ci3[names(fe3), 1],
  CI_upper = ci3[names(fe3), 2],
  t_value = unname(summary(m3)$coefficients[, "t value"]),
  p_value = unname(summary(m3)$coefficients[, "Pr(>|t|)"])
) %>%
  mutate(
    sig = case_when(
      p_value < .001 ~ "***",
      p_value < .01  ~ "**",
      p_value < .05  ~ "*",
      p_value < .10  ~ "†",
      TRUE ~ ""
    )
  )

print(effects_table, n = 30)

save_and_preview(effects_table, "mlm_model3_effects.csv")
save_and_preview(model_comp, "mlm_model_comparison.csv")

# ====================================================================
# SAVE KEY OBJECTS
# ====================================================================

# Save full model summaries to text file
sink(file.path(outputs_dir, "mlm_full_output.txt"))
cat("═══════════════════════════════════════════════════════════════\n")
cat("MULTILEVEL MODEL OUTPUT — Dance Mood Study\n")
cat(paste("Generated:", Sys.time(), "\n"))
cat("═══════════════════════════════════════════════════════════════\n")

cat("\n\n### MODEL 0: NULL ###\n")
print(summary(m0))

cat("\n\n### MODEL 1: PRE-MOOD ###\n")
print(summary(m1))

cat("\n\n### MODEL 2: + FREQUENCY ###\n")
print(summary(m2))

cat("\n\n### MODEL 3: FULL COVARIATES ###\n")
print(summary(m3))

cat("\n\n### MODEL 4: RANDOM SLOPES ###\n")
print(summary(m4))

cat("\n\n### MODEL 5: CROSSED RE ###\n")
print(summary(m5))

cat("\n\n### MODEL COMPARISON ###\n")
print(model_comp)

cat("\n\n### ANOVA: M1 vs M2 ###\n")
print(anova(m1, m2, refit = FALSE))

cat("\n\n### ANOVA: M2 vs M3 ###\n")
print(anova(m2, m3, refit = FALSE))

cat("\n\n### ANOVA: M3 vs M4 ###\n")
print(anova(m3, m4, refit = FALSE))

cat("\n\n### ANOVA: M3 vs M5 ###\n")
print(anova(m3, m5, refit = FALSE))

sink()

message("\n✅ 07_multilevel_models.R complete.")
message("  Full output: ", file.path(outputs_dir, "mlm_full_output.txt"))
message("  Effects:     ", file.path(outputs_dir, "mlm_model3_effects.csv"))
message("  Comparison:  ", file.path(outputs_dir, "mlm_model_comparison.csv"), "\n")