# ===============================================================
# 05_figures_revised.R — Publication figures (R4 revision)
#
# Addresses Reviewer 4 demands:
#   - Violin/box plots for distributional spread (Figs 2-4, 7)
#   - Freestanding figure legends
#   - Consistent color palette
#   - Convergent validity redesigned (no fake 4th time-series point)
#   - Change score distribution with density
#   - Covariates visualized (class type, proficiency, day, time)
#
# Figure order matches manuscript placement:
#   Fig 1  — App screenshot (not generated here; placed in Methods 2.3)
#   Fig 2  — Session-level pre→post violin       [Section 3.1]
#   Fig 3  — Per-student averaged pre→post violin [Section 3.1]
#   Fig 4  — Frequency cohort pre→post violin     [Section 3.2]
#   Fig 5  — Ceiling-aware mood outcomes           [Section 3.4]
#   Fig 6  — Mood change density by cohort         [Section 3.5, after Baseline mood]
#   Fig 7  — Class type violin                     [Section 3.5, after Class type]
#   Fig 8  — Temporal patterns (day + time)        [Section 3.5, after Time/scheduling]
#   Fig 9  — Proficiency violin                    [Section 3.5, after Proficiency]
#   Fig 10 — Convergent validity scatter           [Section 3.6]
#   Fig 11 — Convergent validity forest plot       [Section 3.6]
#   Fig S1 — Instructor experience violin          [Supplementary]
# ===============================================================

message("── 05_figures_revised.R ────────────────────────────────────")

library(ggplot2)
library(purrr)  # for map2_dbl in convergent validity CIs

# ---- Global theme and palette ----
theme_pub <- theme_minimal(base_size = 13) +
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    plot.title = element_text(face = "bold", size = 14, hjust = 0),
    plot.subtitle = element_text(size = 10, color = "gray40"),
    plot.caption = element_text(size = 8, color = "gray50", hjust = 0),
    legend.position = "bottom",
    strip.text = element_text(face = "bold")
  )

pal_prepost <- c("Pre-class" = "#B0B0B0", "Post-class" = "#366AAE")
pal_freq    <- c("1-3" = "#366AAE", "4-6" = "#2E8B57", "7+" = "#E57A00")
pal_joy     <- c("Joy Maintenance" = "#2E8B57", "Joy Loss" = "#D64545",
                 "Joy Attainment" = "#366AAE", "Joy Missed" = "#B0B0B0")

# ====================================================================
# FIGURE 2: Session-level pre→post (violin + box)
# R4: "provide box plots or violin plots to show data spread"
# ====================================================================

fig2_long <- sessions %>%
  select(`Student ID`, mood_pre, mood_post) %>%
  pivot_longer(cols = c(mood_pre, mood_post), names_to = "phase", values_to = "mood") %>%
  mutate(phase = factor(
    if_else(phase == "mood_pre", "Pre-class", "Post-class"),
    levels = c("Pre-class", "Post-class")
  ))

fig2_means <- fig2_long %>%
  group_by(phase) %>%
  summarise(mean_mood = mean(mood), .groups = "drop")

tt2 <- t.test(sessions$mood_post, sessions$mood_pre, paired = TRUE)
d2  <- mean(sessions$mood_delta) / sd(sessions$mood_delta)

p2 <- ggplot(fig2_long, aes(x = phase, y = mood, fill = phase)) +
  geom_violin(alpha = 0.3, width = 0.8, color = NA) +
  geom_boxplot(width = 0.15, outlier.size = 0.5, outlier.alpha = 0.3) +
  geom_point(data = fig2_means, aes(x = phase, y = mean_mood),
             shape = 18, size = 4, color = "black") +
  scale_fill_manual(values = pal_prepost) +
  scale_y_continuous(breaks = 1:7, limits = c(1, 7)) +
  labs(
    title = "Figure 2. Session-Level Mood Before and After Dance Class",
    subtitle = paste0(
      "N = ", format(nrow(sessions), big.mark = ","), " paired sessions from ",
      n_distinct(sessions$`Student ID`), " students. ",
      "Diamonds indicate group means."
    ),
    caption = paste0(
      "Paired t-test: t(", unname(tt2$parameter), ") = ", sprintf("%.2f", unname(tt2$statistic)),
      ", p < .001, Cohen's d = ", sprintf("%.2f", d2),
      ", 95% CI [", sprintf("%.3f", tt2$conf.int[1]), ", ", sprintf("%.3f", tt2$conf.int[2]), "].\n",
      "Mood measured on a 1–7 emoji scale (1 = very sad, 7 = very happy). ",
      "Violin widths reflect the density of observations at each score."
    ),
    y = "Mood Rating (1–7)", x = NULL
  ) +
  theme_pub +
  theme(legend.position = "none")
ggsave(file.path(figures_dir, "Fig2_session_prepost_violin.png"), p2, width = 8, height = 7, dpi = 300)
message("  Saved Fig 2: session-level violin")

# ====================================================================
# FIGURE 3: Per-student averaged pre→post (violin + box)
# R4: "provide box plots or violin plots to show data spread"
# ====================================================================

fig3_long <- students %>%
  filter(!is.na(mean_mood_pre), !is.na(mean_mood_post)) %>%
  select(`Student ID`, mean_mood_pre, mean_mood_post) %>%
  pivot_longer(cols = c(mean_mood_pre, mean_mood_post), names_to = "phase", values_to = "mood") %>%
  mutate(phase = factor(
    if_else(phase == "mean_mood_pre", "Pre-class", "Post-class"),
    levels = c("Pre-class", "Post-class")
  ))

fig3_means <- fig3_long %>%
  group_by(phase) %>%
  summarise(mean_mood = mean(mood), .groups = "drop")

ps_data <- students %>% filter(!is.na(mean_mood_pre), !is.na(mean_mood_post)) %>%
  mutate(diff = mean_mood_post - mean_mood_pre)
tt3 <- t.test(ps_data$mean_mood_post, ps_data$mean_mood_pre, paired = TRUE)
dz3 <- mean(ps_data$diff) / sd(ps_data$diff)

p3 <- ggplot(fig3_long, aes(x = phase, y = mood, fill = phase)) +
  geom_violin(alpha = 0.3, width = 0.8, color = NA) +
  geom_boxplot(width = 0.15, outlier.size = 0.8, outlier.alpha = 0.5) +
  geom_point(data = fig3_means, aes(x = phase, y = mean_mood),
             shape = 18, size = 4, color = "black") +
  scale_fill_manual(values = pal_prepost) +
  scale_y_continuous(breaks = 1:7, limits = c(1, 7)) +
  labs(
    title = "Figure 3. Per-Student Averaged Mood Before and After Dance Class",
    subtitle = paste0(
      "N = ", nrow(ps_data), " students. Each student's pre- and post-class mood averaged across all sessions. ",
      "Diamonds indicate group means."
    ),
    caption = paste0(
      "Paired t-test: t(", unname(tt3$parameter), ") = ", sprintf("%.2f", unname(tt3$statistic)),
      ", p < .001, Cohen's dz = ", sprintf("%.2f", dz3),
      ", 95% CI [", sprintf("%.3f", tt3$conf.int[1]), ", ", sprintf("%.3f", tt3$conf.int[2]), "].\n",
      "Each data point represents one student's mean across all attended sessions during the study period (Mar–May 2025)."
    ),
    y = "Mean Mood Rating (1–7)", x = NULL
  ) +
  theme_pub +
  theme(legend.position = "none")
ggsave(file.path(figures_dir, "Fig3_student_prepost_violin.png"), p3, width = 9, height = 7, dpi = 300)
message("  Saved Fig 3: per-student violin")

# ====================================================================
# FIGURE 4: Pre→post by frequency cohort (violin + box, faceted)
# R4: "provide box plots or violin plots to show data spread"
# R4: "why did colors change here?"
# ====================================================================

fig4_long <- sessions %>%
  filter(!is.na(freq_group)) %>%
  select(`Student ID`, freq_group, mood_pre, mood_post) %>%
  pivot_longer(cols = c(mood_pre, mood_post), names_to = "phase", values_to = "mood") %>%
  mutate(phase = factor(
    if_else(phase == "mood_pre", "Pre-class", "Post-class"),
    levels = c("Pre-class", "Post-class")
  ))

# Compute means and stats per cohort
fig4_stats <- sessions %>%
  filter(!is.na(freq_group)) %>%
  group_by(freq_group) %>%
  summarise(
    n = n(),
    n_students = n_distinct(`Student ID`),
    m_pre = mean(mood_pre), m_post = mean(mood_post),
    delta = mean(mood_delta),
    d = mean(mood_delta) / sd(mood_delta),
    .groups = "drop"
  )

# Facet labels with sample info
cohort_labels <- setNames(
  paste0(fig4_stats$freq_group, " classes/week (n = ",
         format(fig4_stats$n, big.mark = ","), " sessions, ",
         fig4_stats$n_students, " students)"),
  fig4_stats$freq_group
)

p4 <- ggplot(fig4_long, aes(x = phase, y = mood, fill = phase)) +
  geom_violin(alpha = 0.3, width = 0.8, color = NA) +
  geom_boxplot(width = 0.15, outlier.size = 0.5, outlier.alpha = 0.3) +
  facet_wrap(~ freq_group, labeller = labeller(freq_group = cohort_labels)) +
  scale_fill_manual(values = pal_prepost) +
  scale_y_continuous(breaks = 1:7, limits = c(1, 7)) +
  labs(
    title = "Figure 4. Mood Change by Weekly Dance Class Frequency",
    subtitle = "Pre- and post-class mood distributions shown separately for each frequency cohort.",
    caption = paste0(
      "Effect sizes: 1–3/wk d = ", sprintf("%.2f", fig4_stats$d[1]),
      "; 4–6/wk d = ", sprintf("%.2f", fig4_stats$d[2]),
      "; 7+/wk d = ", sprintf("%.2f", fig4_stats$d[3]), ".\n",
      "Frequency cohorts defined by scheduled classes per week. ",
      "Box plots show median, IQR, and 1.5×IQR whiskers. Violin widths reflect observation density."
    ),
    y = "Mood Rating (1–7)", x = NULL
  ) +
  theme_pub +
  theme(legend.position = "none")
ggsave(file.path(figures_dir, "Fig4_freq_cohort_violin.png"), p4, width = 12, height = 6, dpi = 300)
message("  Saved Fig 4: frequency cohort violin")

# ====================================================================
# FIGURE 5: Ceiling-aware outcomes by frequency
# (Already a line plot — keep but improve with error bars and caption)
# ====================================================================

fig5_data <- sessions %>%
  filter(!is.na(freq_group), !is.na(joy_category))

fig5_pct <- fig5_data %>%
  count(freq_group, joy_category) %>%
  group_by(freq_group) %>%
  mutate(pct = 100 * n / sum(n), N = sum(n)) %>%
  ungroup() %>%
  mutate(joy_category = factor(joy_category,
                               levels = c("Joy Maintenance", "Joy Loss", "Joy Attainment", "Joy Missed")))

p5 <- ggplot(fig5_pct, aes(x = freq_group, y = pct, group = joy_category, color = joy_category)) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  geom_text(aes(label = sprintf("%.0f%%", pct)), vjust = -0.8, size = 3.2, show.legend = FALSE) +
  scale_color_manual(values = pal_joy) +
  scale_y_continuous(name = "Percentage of Sessions (%)", limits = c(0, 90)) +
  labs(
    title = "Figure 5. Ceiling-Aware Mood Outcomes by Weekly Dance Class Frequency",
    subtitle = paste0(
      "Sessions categorized by starting mood (high: pre ≥ 5; low: pre < 5) and outcome. ",
      "N = ", format(nrow(fig5_data), big.mark = ","), " sessions."
    ),
    caption = paste0(
      "Joy Maintenance: started ≥ 5 and did not drop. Joy Loss: started ≥ 5 and dropped ≥ 1 point.\n",
      "Joy Attainment: started < 5 and rose to ≥ 5. Joy Missed: started < 5 and remained < 5.\n",
      "This framework addresses the ceiling effect: ",
      sprintf("%.0f%%", 100 * mean(sessions$mood_pre >= 5, na.rm = TRUE)),
      " of sessions started at mood ≥ 5, limiting upward change."
    ),
    x = "Scheduled Classes per Week", color = "Outcome Category"
  ) +
  theme_pub
ggsave(file.path(figures_dir, "Fig5_ceiling_aware.png"), p5, width = 10, height = 6, dpi = 300)
message("  Saved Fig 5: ceiling-aware outcomes")

# ====================================================================
# FIGURE 6: Distribution of mood change scores (density plot)
#   [Formerly Fig 8 — renumbered to match document order]
#   Manuscript placement: Section 3.5, after "Baseline mood" paragraph
# R4: "What is the added value of the histogram here?"
# Replaced with density + rug, split by frequency cohort
# ====================================================================

fig6_data <- sessions %>% filter(!is.na(freq_group))

p6 <- ggplot(fig6_data, aes(x = mood_delta, fill = freq_group)) +
  geom_density(alpha = 0.4, color = NA) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray30") +
  geom_vline(
    data = fig6_data %>% group_by(freq_group) %>% summarise(m = mean(mood_delta)),
    aes(xintercept = m, color = freq_group), linetype = "solid", linewidth = 0.8
  ) +
  scale_fill_manual(values = pal_freq) +
  scale_color_manual(values = pal_freq) +
  scale_x_continuous(breaks = seq(-6, 6, 2), limits = c(-6, 6)) +
  labs(
    title = "Figure 6. Distribution of Session-Level Mood Change by Frequency Cohort",
    subtitle = "Density curves show the distribution of mood change (post − pre) for each cohort. Solid vertical lines = cohort means.",
    caption = paste0(
      "Dashed line = zero change. Positive values indicate mood improvement.\n",
      "N = ", format(nrow(fig6_data), big.mark = ","), " sessions. ",
      "All cohorts show right-skewed distributions centered above zero."
    ),
    x = "Mood Change (Post − Pre)", y = "Density",
    fill = "Classes/Week", color = "Classes/Week"
  ) +
  theme_pub
ggsave(file.path(figures_dir, "Fig6_mood_change_density.png"), p6, width = 9, height = 5, dpi = 300)
message("  Saved Fig 6: change score density")

# ====================================================================
# FIGURE 7: Mood change by class type (violin + box)
#   [Formerly Fig 6 — renumbered to match document order]
#   Manuscript placement: Section 3.5, after "Class type" paragraph
# R4: "provide box plots or violin plots to show data spread"
# R4: "would there be a difference in findings based on class types"
# ====================================================================

# Exclude Tap (n=15) and Other
fig7_data <- sessions %>%
  filter(!class_type %in% c("Tap", "Other")) %>%
  mutate(class_type = fct_reorder(class_type, mood_delta, .fun = median))

fig7_stats <- fig7_data %>%
  group_by(class_type) %>%
  summarise(
    n = n(),
    mean_delta = mean(mood_delta),
    d = mean(mood_delta) / sd(mood_delta),
    .groups = "drop"
  ) %>%
  arrange(desc(mean_delta))

p7 <- ggplot(fig7_data, aes(x = class_type, y = mood_delta, fill = class_type)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_violin(alpha = 0.3, width = 0.8, color = NA) +
  geom_boxplot(width = 0.15, outlier.size = 0.5, outlier.alpha = 0.3, fill = "white") +
  stat_summary(fun = mean, geom = "point", shape = 18, size = 3, color = "black") +
  coord_flip() +
  scale_fill_brewer(palette = "Set2") +
  labs(
    title = "Figure 7. Session-Level Mood Change by Dance Genre",
    subtitle = paste0(
      "Distribution of mood change (post − pre) across ", n_distinct(fig7_data$class_type),
      " dance genres. Diamonds = means. Dashed line = no change."
    ),
    caption = paste0(
      "Tap excluded (n = 15 sessions). Genres ordered by median mood change.\n",
      "Box plots show median, IQR, and 1.5×IQR whiskers. Violin widths reflect observation density.\n",
      "N per genre: ",
      paste(fig7_stats$class_type, "=", format(fig7_stats$n, big.mark = ","), collapse = "; "), "."
    ),
    y = "Mood Change (Post − Pre)", x = NULL
  ) +
  theme_pub +
  theme(legend.position = "none")
ggsave(file.path(figures_dir, "Fig7_class_type_violin.png"), p7, width = 10, height = 6, dpi = 300)
message("  Saved Fig 7: class type violin")

save_and_preview(fig7_stats, "figure7_class_type_stats.csv")

# ====================================================================
# FIGURE 8: Day-of-week and time-of-day effects
#   [Formerly Fig 9 — renumbered to match document order]
#   Manuscript placement: Section 3.5, after "Time and scheduling"
# R4: "If day of week affects mood outcomes — need to be in analyses"
# Panels: day-of-week and time-of-day
# ====================================================================

# Panel A: Day of week
fig8a_data <- sessions %>%
  filter(!is.na(day_of_week)) %>%
  group_by(day_of_week) %>%
  summarise(
    n = n(),
    mean_delta = mean(mood_delta),
    se = sd(mood_delta) / sqrt(n()),
    .groups = "drop"
  )

p8a <- ggplot(fig8a_data, aes(x = day_of_week, y = mean_delta)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_col(fill = "#366AAE", alpha = 0.7, width = 0.6) +
  geom_errorbar(aes(ymin = mean_delta - 1.96 * se, ymax = mean_delta + 1.96 * se),
                width = 0.15, linewidth = 0.6) +
  geom_text(aes(label = sprintf("%.2f", mean_delta)),
            vjust = if_else(fig8a_data$mean_delta >= 0, -1.5, 1.5), size = 3) +
  labs(
    title = "Panel A: Mood Change by Day of Week",
    subtitle = paste0("Mean session-level mood change (post − pre) with 95% CI. ",
                      "N = ", format(sum(fig8a_data$n), big.mark = ","), " sessions."),
    y = "Mean Mood Change", x = NULL
  ) +
  theme_pub

# Panel B: Time of day
fig8b_data <- sessions %>%
  filter(!is.na(time_of_day)) %>%
  mutate(time_of_day = factor(time_of_day, levels = c("Morning", "Afternoon", "Evening"))) %>%
  group_by(time_of_day) %>%
  summarise(
    n = n(),
    mean_delta = mean(mood_delta),
    se = sd(mood_delta) / sqrt(n()),
    .groups = "drop"
  )

p8b <- ggplot(fig8b_data, aes(x = time_of_day, y = mean_delta)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_col(fill = "#2E8B57", alpha = 0.7, width = 0.5) +
  geom_errorbar(aes(ymin = mean_delta - 1.96 * se, ymax = mean_delta + 1.96 * se),
                width = 0.12, linewidth = 0.6) +
  geom_text(aes(label = paste0(sprintf("%.2f", mean_delta), "\n(n=", format(n, big.mark = ","), ")")),
            vjust = -0.8, size = 3) +
  labs(
    title = "Panel B: Mood Change by Time of Day",
    subtitle = "Morning (< 12pm), Afternoon (12–4pm), Evening (≥ 4pm).",
    y = "Mean Mood Change", x = NULL
  ) +
  theme_pub

# Combine panels
library(patchwork)
p8_combined <- (p8a / p8b) +
  plot_annotation(
    title = "Figure 8. Temporal Patterns in Mood Change",
    caption = paste0(
      "Error bars represent 95% confidence intervals. Dashed line = no change.\n",
      "These temporal patterns are included as covariates in multilevel models (see Results)."
    ),
    theme = theme(
      plot.title = element_text(face = "bold", size = 14),
      plot.caption = element_text(size = 8, color = "gray50", hjust = 0)
    )
  )
ggsave(file.path(figures_dir, "Fig8_temporal_patterns.png"), p8_combined, width = 9, height = 10, dpi = 300)
message("  Saved Fig 8: temporal patterns")

# ====================================================================
# FIGURE 9: Mood change by student proficiency (violin + box)
#   [Formerly Fig 7 — renumbered to match document order]
#   Manuscript placement: Section 3.5, after "Proficiency and experience"
# R4: "if there are differences based on student proficiency,
#      years of experience, and instructor experience, these need
#      to be factored into the analyses"
# ====================================================================

fig9_data <- sessions %>%
  filter(!is.na(`Student Experience Level`)) %>%
  mutate(`Student Experience Level` = factor(`Student Experience Level`,
                                             levels = c("Beginner", "Intermediate", "Advanced", "Expert")))

fig9_stats <- fig9_data %>%
  group_by(`Student Experience Level`) %>%
  summarise(
    n = n(), n_students = n_distinct(`Student ID`),
    mean_delta = mean(mood_delta), d = mean(mood_delta) / sd(mood_delta),
    .groups = "drop"
  )

p9 <- ggplot(fig9_data, aes(x = `Student Experience Level`, y = mood_delta,
                            fill = `Student Experience Level`)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_violin(alpha = 0.3, width = 0.8, color = NA) +
  geom_boxplot(width = 0.15, outlier.size = 0.5, outlier.alpha = 0.3, fill = "white") +
  stat_summary(fun = mean, geom = "point", shape = 18, size = 3, color = "black") +
  scale_fill_brewer(palette = "Blues") +
  labs(
    title = "Figure 9. Session-Level Mood Change by Student Proficiency",
    subtitle = "Distribution of mood change across proficiency levels. Diamonds = means.",
    caption = paste0(
      "N per level: ",
      paste(fig9_stats$`Student Experience Level`, "=", fig9_stats$n,
            paste0("(", fig9_stats$n_students, " students)"), collapse = "; "), ".\n",
      "Proficiency levels assigned by instructors based on technical skill and class placement."
    ),
    y = "Mood Change (Post − Pre)", x = "Student Proficiency Level"
  ) +
  theme_pub +
  theme(legend.position = "none")
ggsave(file.path(figures_dir, "Fig9_proficiency_violin.png"), p9, width = 8, height = 6, dpi = 300)
message("  Saved Fig 9: proficiency violin")

save_and_preview(fig9_stats, "figure9_proficiency_stats.csv")

# ====================================================================
# FIGURE 10: Convergent validity — scatter plots by frequency
# R4: "separate — there is a lot of information here"
# R4: "need measures of variability"
# R4: "the 4th datapoint is not a time-series"
# ====================================================================

# Build fig10_merged using closest-response strategy:
# For students with multiple PANAS responses, select the response
# closest in time to their median mood session date. This prevents
# late-window responses (e.g., summer) from anchoring students whose
# mood sessions are in spring, which would push them outside the
# ±14-day convergent validity window.
# Build fig10_merged using closest-response strategy (always rebuild):
{
  
  # Step 1: Each student's median session date
  student_median_date <- sessions %>%
    group_by(`Student ID`) %>%
    summarise(median_session = median(as.Date(session_date), na.rm = TRUE),
              .groups = "drop")
  
  # Step 2: All valid PANAS responses (not just latest)
  all_panas <- panas_surveys %>%
    select(student_id, panas_date = Response_Time, PA_Score = Positive) %>%
    filter(!is.na(PA_Score), !is.na(panas_date))
  
  # Step 3: For each student, pick the PANAS response closest to median session
  closest_panas <- all_panas %>%
    inner_join(student_median_date, by = c("student_id" = "Student ID")) %>%
    mutate(gap = abs(as.numeric(as.Date(panas_date) - median_session))) %>%
    arrange(student_id, gap) %>%
    group_by(student_id) %>%
    slice(1) %>%
    ungroup()
  
  # Step 4: Merge mood sessions within ±14 days of the closest PANAS
  sessions_windowed <- sessions %>%
    inner_join(closest_panas %>% select(student_id, panas_date),
               by = c("Student ID" = "student_id")) %>%
    filter(session_date >= as.Date(panas_date) - 14,
           session_date <= as.Date(panas_date) + 14)
  
  mood_in_window <- sessions_windowed %>%
    group_by(`Student ID`) %>%
    summarise(
      mean_mood_post_window = mean(mood_post, na.rm = TRUE),
      n_sessions_window = n(),
      .groups = "drop"
    )
  
  fig10_merged <- mood_in_window %>%
    inner_join(closest_panas %>% select(student_id, PA_Score),
               by = c("Student ID" = "student_id")) %>%
    inner_join(students %>% select(`Student ID`, freq_group), by = "Student ID") %>%
    filter(!is.na(freq_group), !is.na(PA_Score), !is.na(mean_mood_post_window))
  
  message(sprintf("  Convergent validity: n=%d (closest-response strategy)", nrow(fig10_merged)))
}

# ---- Helper: Fisher z-transformation confidence interval for r ----
fisher_ci <- function(r, n, conf.level = 0.95) {
  z <- atanh(r)                          # Fisher z-transform
  se <- 1 / sqrt(n - 3)                  # SE of z
  crit <- qnorm((1 + conf.level) / 2)
  c(lo = tanh(z - crit * se), hi = tanh(z + crit * se))
}

# ---- Per-cohort correlations ----
fig10_by_freq <- fig10_merged %>%
  group_by(freq_group) %>%
  summarise(
    n = n(),
    r = if (n() >= 3) cor(mean_mood_post_window, PA_Score, use = "complete.obs") else NA_real_,
    p = if (n() >= 3) cor.test(mean_mood_post_window, PA_Score)$p.value else NA_real_,
    .groups = "drop"
  ) %>%
  filter(!is.na(r), n >= 4) %>%
  mutate(
    lo = map2_dbl(r, n, ~ fisher_ci(.x, .y)["lo"]),
    hi = map2_dbl(r, n, ~ fisher_ci(.x, .y)["hi"])
  )

save_and_preview(fig10_by_freq, "figure10_correlations_by_freq.csv")

# Overall stats
fig10_overall <- cor.test(fig10_merged$mean_mood_post_window, fig10_merged$PA_Score)

p10 <- ggplot(fig10_merged, aes(x = PA_Score, y = mean_mood_post_window)) +
  geom_point(aes(color = freq_group), alpha = 0.5, size = 2) +
  geom_smooth(method = "lm", se = TRUE, color = "black", linewidth = 0.7, alpha = 0.15) +
  geom_smooth(aes(color = freq_group), method = "lm", se = FALSE, linewidth = 0.6, linetype = "dashed") +
  scale_color_manual(values = pal_freq) +
  scale_x_continuous(limits = c(12, 60)) +
  scale_y_continuous(limits = c(1, 7), breaks = 1:7) +
  labs(
    title = "Figure 10. Convergent Validity: PANAS-C Positive Affect and Post-Class Mood",
    subtitle = paste0(
      "Each point = one student (n = ", nrow(fig10_merged), "). ",
      "Black line = overall regression; dashed lines = per-cohort regressions."
    ),
    caption = paste0(
      "Overall: r = ", sprintf("%.2f", unname(fig10_overall$estimate)),
      ", p = ", sprintf("%.3f", fig10_overall$p.value),
      ". By cohort: 1–3/wk r = ", sprintf("%.2f", fig10_by_freq$r[fig10_by_freq$freq_group == "1-3"]),
      "; 4–6/wk r = ", sprintf("%.2f", fig10_by_freq$r[fig10_by_freq$freq_group == "4-6"]),
      "; 7+/wk r = ", sprintf("%.2f", fig10_by_freq$r[fig10_by_freq$freq_group == "7+"]), ".\n",
      "PANAS-C Positive Affect scored from 12 validated items (range 12–60; Laurent et al., 1999).\n",
      "Post-class mood averaged within ±14 days of each student's PANAS-C response date."
    ),
    x = "PANAS-C Positive Affect Score", y = "Mean Post-Class Mood (1–7)",
    color = "Classes/Week"
  ) +
  theme_pub
ggsave(file.path(figures_dir, "Fig10_convergent_validity_scatter.png"), p10, width = 9, height = 6, dpi = 300)
message("  Saved Fig 10: convergent validity scatter")

# ====================================================================
# FIGURE 11: Convergent validity forest plot (by frequency)
# Clean alternative to the old line-with-4th-point
# ====================================================================

fig11_data <- fig10_by_freq %>%
  filter(!is.na(r)) %>%
  bind_rows(tibble(
    freq_group = factor("Overall"),
    n = nrow(fig10_merged),
    r = unname(fig10_overall$estimate),
    p = fig10_overall$p.value,
    lo = fisher_ci(unname(fig10_overall$estimate), nrow(fig10_merged))["lo"],
    hi = fisher_ci(unname(fig10_overall$estimate), nrow(fig10_merged))["hi"]
  )) %>%
  mutate(
    label = paste0(freq_group, " (n = ", n, ")"),
    label = fct_rev(factor(label, levels = label)),
    sig = if_else(p < .05, "p < .05", "ns")
  )

p11 <- ggplot(fig11_data, aes(x = r, y = label, color = sig)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray50") +
  geom_errorbarh(aes(xmin = lo, xmax = hi), height = 0.2, linewidth = 0.7) +
  geom_point(size = 3.5) +
  geom_text(aes(label = sprintf("r = %.2f", r)), hjust = -0.3, vjust = -0.8, size = 3.5) +
  scale_color_manual(values = c("p < .05" = "#E57A00", "ns" = "#366AAE")) +
  scale_x_continuous(limits = c(-0.2, 1.0)) +
  labs(
    title = "Figure 11. Convergent Validity by Frequency Cohort (Forest Plot)",
    subtitle = "Pearson correlation between PANAS-C Positive Affect and mean post-class mood.",
    caption = paste0(
      "Error bars = 95% confidence intervals (Fisher z-transformation).\n",
      "Orange = statistically significant (p < .05); blue = not significant."
    ),
    x = "Correlation (r)", y = NULL, color = NULL
  ) +
  theme_pub +
  theme(legend.position = "right")
ggsave(file.path(figures_dir, "Fig11_convergent_forest.png"), p11, width = 9, height = 4, dpi = 300)
message("  Saved Fig 11: convergent validity forest")

# ====================================================================
# FIGURE S1: Instructor experience (supplementary)
# ====================================================================

figS1_data <- sessions %>%
  filter(!is.na(`Instructor Experience Level`)) %>%
  mutate(`Instructor Experience Level` = factor(`Instructor Experience Level`,
                                                levels = c("Beginner", "Intermediate", "Advanced", "Expert")))

figS1_stats <- figS1_data %>%
  group_by(`Instructor Experience Level`) %>%
  summarise(n = n(), mean_delta = mean(mood_delta),
            d = mean(mood_delta) / sd(mood_delta), .groups = "drop")

pS1 <- ggplot(figS1_data, aes(x = `Instructor Experience Level`, y = mood_delta,
                              fill = `Instructor Experience Level`)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_violin(alpha = 0.3, width = 0.8, color = NA) +
  geom_boxplot(width = 0.15, outlier.size = 0.5, outlier.alpha = 0.3, fill = "white") +
  stat_summary(fun = mean, geom = "point", shape = 18, size = 3, color = "black") +
  scale_fill_brewer(palette = "Oranges") +
  labs(
    title = "Figure S1. Session-Level Mood Change by Instructor Experience",
    subtitle = "Distribution of mood change across instructor experience levels. Diamonds = means.",
    caption = paste0(
      "N per level: ",
      paste(figS1_stats$`Instructor Experience Level`, "=",
            format(figS1_stats$n, big.mark = ","), collapse = "; "), ".\n",
      "Instructor experience levels assigned by studio management."
    ),
    y = "Mood Change (Post − Pre)", x = "Instructor Experience Level"
  ) +
  theme_pub +
  theme(legend.position = "none")
ggsave(file.path(figures_dir, "FigS1_instructor_exp_violin.png"), pS1, width = 8, height = 6, dpi = 300)
message("  Saved Fig S1: instructor experience violin")

save_and_preview(figS1_stats, "figureS1_instructor_stats.csv")

# ====================================================================
# Save all figure stats
# ====================================================================
save_and_preview(fig4_stats, "figure4_freq_stats.csv")
save_and_preview(fig5_pct, "figure5_ceiling_pct.csv")
save_and_preview(fig10_by_freq, "figure10_correlations_by_freq.csv")

message("\n✅ 05_figures_revised.R complete. All figures saved to ", figures_dir, "\n")
