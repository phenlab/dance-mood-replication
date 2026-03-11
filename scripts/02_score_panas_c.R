# ===============================================================
# 02_score_panas_c.R — Score PANAS-C from item-level data
# Uses the 27-item PANAS-C (Laurent et al., 1999), excluding
# Alert, Fearless, and Daring (not validated for child populations).
# 12 Positive Affect items (incl. Calm), 15 Negative Affect items.
# ===============================================================

message("── 02_score_panas_c.R ──────────────────────────────────────")

# ---- 1) Define validated item lists ----
PA_ITEMS <- c(
  "Interested", "Excited", "Happy", "Strong", "Energetic", "Calm",
  "Cheerful", "Active", "Proud", "Joyful", "Delighted", "Lively"
)
NA_ITEMS <- c(
  "Sad", "Frightened", "Ashamed", "Upset", "Nervous", "Guilty", "Scared",
  "Miserable", "Jittery", "Afraid", "Lonely", "Mad", "Disgusted", "Blue", "Gloomy"
)
EXCLUDED_ITEMS <- c("Alert", "Fearless", "Daring")
ALL_27 <- c(PA_ITEMS, NA_ITEMS)

# ---- 2) Clean and filter items ----
panas_items <- panas_items_raw %>%
  mutate(
    Question = str_squish(str_trim(str_to_title(`Survey Question: Question`))),
    Answer_num = suppressWarnings(as.numeric(Answer)),
    Response_Time = suppressWarnings(mdy_hm(`Response Time`))
  ) %>%
  # Keep only validated 27 items with valid 1-5 answers
  filter(
    Question %in% ALL_27,
    !is.na(Answer_num),
    Answer_num >= 1,
    Answer_num <= 5
  ) %>%
  # Assign correct type (override whatever Salesforce says)
  mutate(
    Correct_Type = case_when(
      Question %in% PA_ITEMS ~ "Positive",
      Question %in% NA_ITEMS ~ "Negative"
    )
  )

# ---- 3) Deduplicate: keep latest response per invitation × question ----
panas_items_clean <- panas_items %>%
  arrange(
    `Survey Invitation: Survey Invitation Number`,
    Question,
    desc(Response_Time),
    desc(`Survey Response: Survey Response Number`)
  ) %>%
  distinct(
    `Survey Invitation: Survey Invitation Number`,
    Question,
    .keep_all = TRUE
  )

# ---- 4) Guardrails: verify item counts ----
per_inv_counts <- panas_items_clean %>%
  count(`Survey Invitation: Survey Invitation Number`, Correct_Type) %>%
  pivot_wider(names_from = Correct_Type, values_from = n, values_fill = 0)

n_bad_pa <- sum(per_inv_counts$Positive > 12)
n_bad_na <- sum(per_inv_counts$Negative > 15)
if (n_bad_pa > 0 || n_bad_na > 0) {
  warning("Item count violations: ", n_bad_pa, " invitations with >12 PA, ",
          n_bad_na, " with >15 NA")
} else {
  message("  ✓ All invitations have valid item counts (≤12 PA, ≤15 NA)")
}

# ---- 5) Score per invitation ----
panas_scored <- panas_items_clean %>%
  group_by(`Survey Invitation: Survey Invitation Number`, Correct_Type) %>%
  summarise(Total = sum(Answer_num), .groups = "drop") %>%
  pivot_wider(names_from = Correct_Type, values_from = Total, values_fill = 0) %>%
  mutate(Affect_Balance = Positive - Negative)

# Verify score ranges
stopifnot(
  all(panas_scored$Positive >= 12 & panas_scored$Positive <= 60),
  all(panas_scored$Negative >= 15 & panas_scored$Negative <= 75)
)
message("  ✓ All scores within theoretical bounds (PA: 12-60, NA: 15-75)")
message("  Scored invitations: ", nrow(panas_scored))

# ---- 6) Map invitations to students ----
inv_map <- panas_invites_raw %>%
  filter(Status == "Responded") %>%
  mutate(Response_Time = suppressWarnings(mdy_hm(`Response Time`))) %>%
  arrange(desc(Response_Time)) %>%
  distinct(`Survey Invitation: Survey Invitation Number`, .keep_all = TRUE) %>%
  select(
    `Survey Invitation: Survey Invitation Number`,
    student_id = `Student: Student ID`,
    Response_Time,
    Gender = `Student: Gender`,
    DOB = `Student: Date Of Birth`,
    Status,
    # Carry DEID age band through if present (NULL column ignored in raw mode)
    any_of(".deid_age_band")
  )

panas_surveys <- panas_scored %>%
  left_join(inv_map, by = "Survey Invitation: Survey Invitation Number") %>%
  filter(
    !is.na(Response_Time),
    Status == "Responded"
  )

# Study window extended to 8/7 to match original data collection period (was erroneously 5/31)
panas_surveys <- panas_surveys %>%
  filter(
    Response_Time >= ymd("2025-03-01"),
    Response_Time <= ymd("2025-08-7")
  )
message("  Surveys in study window: ", nrow(panas_surveys))

# ---- 7b) Filter to consented, age-eligible students only ----
# Consent filter
consented_ids <- enrollment_raw %>%
  filter(Consented == 1) %>%
  pull(`Student ID`) %>%
  unique()

panas_surveys <- panas_surveys %>%
  filter(student_id %in% consented_ids)

message("  After consent filter: ", nrow(panas_surveys), " surveys")

# Age filter: must be 5-17 at time of PANAS response
if (!USE_DEID) {
  # RAW MODE: exact DOB available → compute precise age
  panas_surveys <- panas_surveys %>%
    mutate(
      DOB_parsed = suppressWarnings(mdy(DOB)),
      age_at_response = as.numeric(difftime(as.Date(Response_Time), DOB_parsed, units = "days")) / 365.25
    ) %>%
    filter(age_at_response >= 5, age_at_response < 18)
} else {
  # DEID MODE: DOB dropped; use age_band from deidentified invites
  # Valid bands: "5-8", "9-12", "13-15", "16-18" (exclude "Under 5" and "19+")
  valid_age_bands <- c("5-8", "9-12", "13-15", "16-18")
  panas_surveys <- panas_surveys %>%
    filter(.deid_age_band %in% valid_age_bands) %>%
    mutate(
      DOB_parsed = NA_Date_,
      age_at_response = NA_real_
    )
}

message("  After age filter (5-17 at response): ", nrow(panas_surveys), " surveys")

# ---- 8) Per-student: keep latest survey in window ----
panas_per_student <- panas_surveys %>%
  arrange(desc(Response_Time)) %>%
  group_by(student_id) %>%
  slice(1) %>%
  ungroup() %>%
  rename(PA_Score = Positive, NA_Score = Negative, AB_Score = Affect_Balance)

message("  Unique students with clean PANAS: ", nrow(panas_per_student))

# ---- 9) Count surveys per student (for STRICT filter later) ----
panas_counts <- panas_surveys %>%
  count(student_id, name = "n_panas")

# ---- 10) Save scored outputs ----
save_and_preview(panas_per_student, "panas_student_clean.csv")

message("✅ 02_score_panas_c.R complete.\n")
