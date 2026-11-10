# ==============================================================================
# SECTION 1b: TIMESTAMP CLEANING + CANCELLATION TIMING VALIDITY  (v2)
# Run AFTER Section 1 of outreach_evaluation_revised.R (needs eval_dat with
# clean_outcome, trial_arm, dna_risk, t2_patient_intent).
#
# Protocol assumed (verified in diagnostic D2, not just trusted):
#   T1 text: 7 days before appointment, all patients (standard care)
#   T2 text: 5 days before appointment, interactive (intervention) or passive (control)
# So the intervention can only change behaviour from 5 days before the appointment.
# ==============================================================================
suppressPackageStartupMessages({
  library(readxl)
  library(readr)
  library(dplyr)
  library(lubridate)
  library(tidyr)
  library(stringr)
  library(purrr)
  library(yardstick)
  library(lmtest)
  library(sandwich)
  library(broom)
  library(ggplot2)
  library(ggforce)   # facet_col(): top strips with panel height proportional to rows
})
# ---- Settings ----------------------------------------------------------------

TZ              <- "Europe/London"   # use a tz, never a fixed offset (BST ends 25 Oct 2026)
T1_DAYS         <- 7
T2_DAYS         <- 5
ADVANCE_DAYS    <- 2                 # PRIMARY threshold: minimum notice (days) that lets the slot be
                                     # refilled. Pre-specify. Must be <= T2_DAYS (see note below).
THRESHOLDS_DAYS <- c(0, 1, 2, 3, 5)  # sensitivity analysis grid
CANCEL_TS_IS_TRUE_UTC <- FALSE       # readxl labels Excel datetimes "UTC" even when they are local
                                     # clock time. TRUE only if the EHR export is genuinely UTC.
t2_overrides <- c("04.096.26 12.41" = "04.09.26 12:41")   # assumed typo: confirm with coordinator

# NOTE on the threshold: a T2 text sent 5 days out cannot create cancellations with MORE than
# ~5 days' notice. A threshold above 5 days would make the endpoint impossible for the
# intervention to move, so keep ADVANCE_DAYS (and the grid) at 5 or below.

# ------------------------------------------------------------------------------
# 1. PARSING HELPERS
# ------------------------------------------------------------------------------
# Tier 2 text timestamp holds (a) Excel serials, (b) typed dd.mm.yy strings and
# (c) non-dates ("NO", "No available mobile number...", "N/A - Not in Trial") which are
# protocol deviations, so they are classed rather than set to NA.
parse_t2 <- function(x, tz = TZ) {
  x <- str_squish(as.character(x))
  x <- coalesce(unname(t2_overrides[x]), x)

  serial   <- suppressWarnings(as.numeric(x))
  serial   <- if_else(str_detect(x, "^\\d{5}(\\.\\d+)?$"), serial, NA_real_)
  t_serial <- as.POSIXct((serial - 25569) * 86400, origin = "1970-01-01", tz = "UTC") %>%
    force_tz(tz) %>% round_date("minute")

  m  <- str_match(x, "^(\\d{1,2})[.\\-/]+(\\d{1,3})[.\\-/]+(\\d{2,4})[\\s\\-]+(\\d{1,2})[.:](\\d{2})$")
  yr <- as.integer(m[, 4]); yr <- if_else(yr < 100L, yr + 2000L, yr)
  t_text <- make_datetime(yr, as.integer(m[, 3]), as.integer(m[, 2]),
                          as.integer(m[, 5]), as.integer(m[, 6]), tz = tz)

  t2_time <- coalesce(t_serial, t_text)
  tibble(
    t2_time   = t2_time,
    t2_status = case_when(
      !is.na(t2_time)                                                   ~ "Sent (timestamp)",
      is.na(x) | x == ""                                                ~ "Blank",
      str_detect(x, regex("not in trial", ignore_case = TRUE))          ~ "Not in trial",
      str_detect(x, regex("no available mobile", ignore_case = TRUE))   ~ "No mobile (call instead)",
      str_to_upper(x) %in% c("NO", "N")                                 ~ "Not sent (recorded NO)",
      TRUE                                                              ~ "UNPARSED - review"
    )
  )
}

parse_cancel <- function(x, tz = TZ) {
  raw <- if (inherits(x, "POSIXct")) x else
    ymd_hms(str_remove(as.character(x), "\\s*UTC$"), tz = "UTC", quiet = TRUE)
  if (CANCEL_TS_IS_TRUE_UTC) with_tz(raw, tz) else force_tz(raw, tz)
}

to_date <- function(x) {
  if (inherits(x, "Date"))    return(x)
  if (inherits(x, "POSIXct")) return(as.Date(x))
  x <- str_squish(as.character(x))
  serial   <- suppressWarnings(as.numeric(x))
  d_serial <- as.Date(if_else(str_detect(x, "^\\d{5}(\\.\\d+)?$"), serial, NA_real_), origin = "1899-12-30")
  d_text   <- as.Date(parse_date_time(x, orders = c("Ymd HMS", "Ymd HM", "Ymd", "dmY", "dmy"),
                                      tz = "UTC", quiet = TRUE))
  coalesce(d_serial, d_text)
}


# ------------------------------------------------------------------------------
# SECTION 1: DATA INGESTION & DERIVATION
# ------------------------------------------------------------------------------

dat <- read_excel("data/initial_outcomes.xlsx", sheet = "Data")
eval_dat <- dat %>%
  mutate(
    dna_risk  = as.numeric(dna_risk),
    age       = as.numeric(age),
    imd       = as.numeric(imd),
    trial_arm = factor(str_to_lower(str_trim(trial_arm)),
                       levels = c("not in trial", "control", "intervention")),
    raw_status = coalesce(Att_Status, appointment_outcome, ""),

    clean_outcome = case_when(
      # LOGIC: hospital cancellations are not patient behaviour and cannot be
      # influenced by the outreach, so they get their own category and are
      # excluded from the endpoints below (previously counted as cancellations).
      str_detect(raw_status, "Cancelled by Hospital")                          ~ "Hospital cancelled",
      str_detect(raw_status, "Cancelled by Patient")                           ~ "Cancelled",
      str_detect(raw_status, "Did Not Attend|Patient Late / Not Seen")         ~ "DNA",
      str_detect(raw_status, "Attended|Patient Late / Seen")                   ~ "Attended",
      TRUE ~ NA_character_
    ),

    # Endpoint 1: patient cancelled in advance (1) vs attended/DNA (0)
    cancellation_outcome = case_when(
      clean_outcome == "Cancelled"                ~ 1,
      clean_outcome %in% c("DNA", "Attended")     ~ 0,
      TRUE                                        ~ NA_real_
    ),

    # Endpoint 2 (PRIMARY): DNA among everyone randomised and not hospital-cancelled.
    # An advance cancellation counts as 0 here because the slot can be re-used.
    # LOGIC: this keeps the randomised comparison intact. Dropping cancellers
    # (the original approach) conditions on a post-randomisation outcome.
    dna_outcome_all = case_when(
      clean_outcome == "DNA"                      ~ 1,
      clean_outcome %in% c("Attended", "Cancelled") ~ 0,
      TRUE                                        ~ NA_real_
    ),

    # Endpoint 3 (SECONDARY, conditional): DNA among those who stayed booked
    dna_outcome_booked = case_when(
      clean_outcome == "DNA"      ~ 1,
      clean_outcome == "Attended" ~ 0,
      TRUE                        ~ NA_real_
    ),

    # Exposure actually received (per-protocol strata)
    pp_exposure = case_when(
      trial_arm == "control"                                      ~ "1_Control",
      trial_arm == "intervention" & tier3_phone_attempt == "yes"  ~ "3_Tier3_Call_Attempted",
      trial_arm == "intervention" & !is.na(t2_patient_intent)     ~ "2_Tier2_Text_Processed",
      trial_arm == "intervention"                                 ~ "2_Tier2_Text_Sent",
      TRUE ~ NA_character_
    ) %>% factor()
  )

if (anyNA(eval_dat$trial_arm)) {
  warning(sum(is.na(eval_dat$trial_arm)), " rows have an unrecognised trial_arm value.")
}

# ---- Data checks -------------------------------------------------------------
cat("\n=== Status mapping check (look for unexpected NA mappings) ===\n")
eval_dat %>% count(raw_status, clean_outcome, sort = TRUE) %>% print(n = Inf)

valid_all <- eval_dat %>% filter(clean_outcome %in% c("Attended", "DNA", "Cancelled"))

cat("\n=== Cohort profile by arm (is 'not in trial' comparable to the trial arms?) ===\n")
arm_summary <- valid_all %>%
  group_by(trial_arm) %>%
  summarise(
    n                  = n(),
    risk_available_pct = 100 * mean(!is.na(dna_risk)),
    mean_risk          = mean(dna_risk, na.rm = TRUE),
    median_risk        = median(dna_risk, na.rm = TRUE),
    mean_age           = mean(age, na.rm = TRUE),
    mean_imd           = mean(imd, na.rm = TRUE),
    cancel_pct         = 100 * mean(clean_outcome == "Cancelled"),
    dna_pct_all        = 100 * mean(clean_outcome == "DNA"),
    dna_pct_booked     = 100 * sum(clean_outcome == "DNA") /
                               sum(clean_outcome %in% c("DNA", "Attended")),
    .groups = "drop"
  ) %>%
  mutate(across(where(is.numeric), ~ round(.x, 2)))
print(arm_summary, width = Inf)

# ---- Analysis population for the trial comparisons ---------------------------
# LOGIC: 'not in trial' patients were not randomised, so they are not a valid
# comparator. In the original code they were the factor reference level, which
# meant "intervention" and "control" were both estimated vs 'not in trial' (while
# the label said "vs Control"), and Model 3 used a different reference/sample.
randomised    <- eval_dat %>% filter(trial_arm %in% c("control", "intervention"))
valid_outcome <- randomised %>% filter(clean_outcome %in% c("Attended", "DNA", "Cancelled"))

trial_dat <- valid_outcome %>%
  filter(!is.na(dna_risk)) %>%                      # same complete-case set for every model
  mutate(
    trial_arm = factor(as.character(trial_arm), levels = c("control", "intervention")),
    log_risk  = log(pmax(dna_risk, 0.001))
  )

cat("\n=== Participant flow ===\n")
tibble(
  step = c("All appointment rows", "Randomised (control + intervention)",
           "Patient-attributable outcome (excl. hospital cancelled / unmapped)",
           "Baseline DNA risk available (analysis set)"),
  n    = c(nrow(eval_dat), nrow(randomised), nrow(valid_outcome), nrow(trial_dat))
) %>% print()

cat("\nExclusions among randomised patients, by arm (check for imbalance):\n")
randomised %>%
  count(trial_arm = droplevels(trial_arm),
        outcome = coalesce(clean_outcome, "Unmapped")) %>%
  print(n = Inf)

# ------------------------------------------------------------------------------
# 2. DERIVE DATES AND CANCELLATION WINDOWS
# ------------------------------------------------------------------------------
eval_dat <- eval_dat %>%
  bind_cols(parse_t2(.$tier2_text_timestamp)) %>%
  mutate(
    appt_date        = to_date(appointment_date),
    cancel_time      = parse_cancel(`Cancelled Date`),
    cancel_date      = as.Date(cancel_time, tz = TZ),
    notice_days      = as.numeric(Cancelled_to_Appt_Days),              # days of notice given
    notice_days_calc = as.numeric(appt_date - cancel_date),             # independent re-derivation
    t2_days_before   = as.numeric(appt_date - as.Date(t2_time, tz = TZ)),  # when T2 actually went

    # Windows are defined relative to the T2 text, which is the only thing that differs by arm.
    # Notice > 5 days = cancelled before T2 day: no T2 text can have influenced it.
    cancel_window = case_when(
      !(clean_outcome %in% "Cancelled") ~ NA_character_,
      is.na(notice_days)                ~ "Timing unknown",
      notice_days < 0                   ~ "After appointment (check)",
      notice_days > T2_DAYS             ~ "Before T2 day",
      TRUE                              ~ "T2 day or later"
    )
  )

# ------------------------------------------------------------------------------
# 3. DIAGNOSTICS: read these before analysing
# ------------------------------------------------------------------------------
cat("\n=== D1. Tier 2 status by arm (control should be passive-text 'Sent'; check for gaps) ===\n")
eval_dat %>% count(trial_arm, t2_status) %>% print(n = Inf)
unparsed <- eval_dat %>% filter(t2_status == "UNPARSED - review") %>% distinct(tier2_text_timestamp)
if (nrow(unparsed) > 0) { cat("\nUnparsed values, fix by hand in t2_overrides:\n"); print(unparsed) }

cat("\n=== D2. Did T2 go out 5 days before the appointment, in both arms? ===\n")
eval_dat %>%
  filter(trial_arm %in% c("control", "intervention"), t2_status == "Sent (timestamp)") %>%
  count(trial_arm, days_before_appt = t2_days_before) %>% print(n = Inf)
cat("\nControl patients with a recorded T2 patient intent (should be 0: contamination):",
    sum(eval_dat$trial_arm == "control" & !is.na(eval_dat$t2_patient_intent), na.rm = TRUE), "\n")

cat("\n=== D3. Is Cancelled_to_Appt_Days consistent with the dates? (diff should be 0) ===\n")
eval_dat %>% filter(clean_outcome == "Cancelled") %>%
  count(diff_vs_dates = notice_days - notice_days_calc) %>% print(n = Inf)
cat("Whole-number notice values only:",
    all(eval_dat$notice_days == round(eval_dat$notice_days), na.rm = TRUE), "\n")
eval_dat %>% count(clean_outcome, has_cancel_time = !is.na(cancel_time), has_notice = !is.na(notice_days)) %>%
  print(n = Inf)

cat("\n=== D4. Cancellation window by arm (is 'Timing unknown' balanced?) ===\n")
eval_dat %>% filter(clean_outcome == "Cancelled") %>% count(trial_arm, cancel_window) %>% print(n = Inf)

cat("\n=== D5. Hospital-coded cancellations by arm and patient intent ===\n")
cat("(If coordinators cancel on a patient's behalf, the EHR may code it 'by Hospital'.\n",
    " More of these in the intervention arm = patient-driven cancellations being excluded.)\n")
eval_dat %>% filter(clean_outcome == "Hospital cancelled") %>%
  count(trial_arm, t2_patient_intent) %>% print(n = Inf)

cat("\n=== D6. Recording source proxy: seconds = 00 usually means a hand-keyed time ===\n")
eval_dat %>% filter(!is.na(cancel_time)) %>%
  count(trial_arm, likely_manual_entry = second(cancel_time) == 0) %>% print()

cat("\n=== D7. Follow-up completeness ===\n")
eval_dat %>% summarise(last_cancel_recorded = max(cancel_date, na.rm = TRUE),
                       last_appt = max(appt_date, na.rm = TRUE)) %>% print(width = Inf)
eval_dat %>%
  filter(trial_arm %in% c("control", "intervention")) %>%
  mutate(appt_week = floor_date(appt_date, "week", week_start = 1)) %>%
  group_by(appt_week) %>%
  summarise(n = n(),
            pct_with_outcome = round(100 * mean(!is.na(clean_outcome)), 1),
            pct_cancelled    = round(100 * mean(clean_outcome == "Cancelled", na.rm = TRUE), 1),
            .groups = "drop") %>% print(n = Inf)

# ------------------------------------------------------------------------------
# 4. ANALYSIS SET AND ENDPOINTS
# ------------------------------------------------------------------------------
trial_dat <- eval_dat %>%
  filter(trial_arm %in% c("control", "intervention"),
         clean_outcome %in% c("Attended", "DNA", "Cancelled"),
         !is.na(dna_risk)) %>%
  mutate(trial_arm = factor(as.character(trial_arm), levels = c("control", "intervention")),
         log_risk  = log(pmax(dna_risk, 0.001)),
         # Negative-control / landmark flags. Same rule for both arms.
         cancel_pre_t2 = case_when(clean_outcome %in% c("DNA", "Attended") ~ 0,
                                   cancel_window == "Before T2 day"        ~ 1,
                                   cancel_window == "T2 day or later"      ~ 0,
                                   TRUE ~ NA_real_),
         cancel_from_t2 = case_when(clean_outcome %in% c("DNA", "Attended") ~ 0,
                                    cancel_window == "T2 day or later"      ~ 1,
                                    cancel_window == "Before T2 day"        ~ 0,
                                    TRUE ~ NA_real_))

# advance_cancel : 1 = cancelled with >= h days' notice (slot recoverable)
# wasted_slot    : 1 = DNA, or cancelled with < h days' notice (slot lost)
# Unknown timing / cancelled-after-appointment rows are NA: check D3 and D4 first.
timing_outcomes <- function(d, h) {
  d %>% mutate(
    advance_cancel = case_when(
      clean_outcome %in% c("DNA", "Attended")                                    ~ 0,
      clean_outcome == "Cancelled" & !is.na(notice_days) & notice_days >= h      ~ 1,
      clean_outcome == "Cancelled" & !is.na(notice_days) & notice_days >= 0      ~ 0,
      TRUE ~ NA_real_),
    wasted_slot = case_when(
      clean_outcome == "DNA"                                                     ~ 1,
      clean_outcome == "Attended"                                                ~ 0,
      clean_outcome == "Cancelled" & !is.na(notice_days) & notice_days >= h      ~ 0,
      clean_outcome == "Cancelled" & !is.na(notice_days) & notice_days >= 0      ~ 1,
      TRUE ~ NA_real_)
  )
}

# Primary endpoints for Section 3 of the main script: feed these to fit_rr() in place of
# cancellation_outcome / dna_outcome_all.
trial_dat <- timing_outcomes(trial_dat, ADVANCE_DAYS)

rr_arm <- function(data, outcome) {
  d   <- data %>% filter(!is.na(.data[[outcome]]))
  fit <- glm(reformulate(c("trial_arm", "log_risk"), response = outcome),
             family = poisson(link = "log"), data = d)
  ct  <- coeftest(fit, vcov. = vcovHC(fit, type = "HC1"))
  b   <- ct["trial_armintervention", "Estimate"]; se <- ct["trial_armintervention", "Std. Error"]
  tibble(n = nrow(d), events = sum(d[[outcome]]),
         RR = exp(b), conf.low = exp(b - 1.96 * se), conf.high = exp(b + 1.96 * se),
         p = ct["trial_armintervention", "Pr(>|z|)"])
}

# ---- Negative control ---------------------------------------------------------
cat("\n=== Negative control: cancellations BEFORE T2 day should not differ by arm (RR ~ 1) ===\n")
bind_rows(
  rr_arm(trial_dat, "cancel_pre_t2")  %>% mutate(window = "Cancelled > 5 days out (before T2; expect RR ~ 1)"),
  rr_arm(trial_dat, "cancel_from_t2") %>% mutate(window = "Cancelled 0-5 days out (T2 day or later)")
) %>% mutate(across(where(is.numeric), ~ round(.x, 3))) %>% print(width = Inf)

# ---- Where do cancellations fall, by arm? ------------------------------------
notice_profile <- trial_dat %>%
  group_by(trial_arm) %>% mutate(n_arm = n()) %>% ungroup() %>%
  filter(clean_outcome == "Cancelled", !is.na(notice_days), notice_days >= 0) %>%
  mutate(notice_days = pmin(notice_days, 14)) %>%
  count(trial_arm, n_arm, notice_days) %>%
  mutate(rate = 100 * n / n_arm)

notice_plot <- ggplot(notice_profile, aes(notice_days, rate, fill = trial_arm)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.75) +
  geom_vline(xintercept = c(T1_DAYS, T2_DAYS), linetype = "dashed", colour = "grey40") +
  annotate("text", x = T1_DAYS, y = Inf, label = "T1 text", vjust = 1.5, hjust = -0.1, size = 3.3, colour = "grey30") +
  annotate("text", x = T2_DAYS, y = Inf, label = "T2 text", vjust = 1.5, hjust = -0.1, size = 3.3, colour = "grey30") +
  scale_x_reverse(breaks = 0:14, labels = c(0:13, "14+")) +
  scale_fill_manual(values = c(control = "#94A3B8", intervention = "#1d4ed8"), name = NULL) +
  labs(title = "When do patients cancel? Timing relative to the text reminders",
       subtitle = "Cancellations per 100 randomised patients, by days' notice. Arms should match left of T2.",
       x = "Days between cancellation and appointment (time runs left to right)",
       y = "Cancellations per 100 randomised") +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"), panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank(), legend.position = "bottom")
print(notice_plot)
dir.create("outputs", showWarnings = FALSE)
ggsave("outputs/cancellation_timing_by_arm.png", notice_plot, width = 10, height = 5.5, dpi = 300, bg = "white")

# ---- Threshold + population sensitivity ---------------------------------------
sens_grid <- expand_grid(
  threshold_days = THRESHOLDS_DAYS,
  population     = c("All randomised", "Landmark: still booked on T2 day")
)

timing_sens <- pmap(sens_grid, function(threshold_days, population) {
  d <- timing_outcomes(trial_dat, threshold_days)
  if (population != "All randomised") d <- d %>% filter(cancel_pre_t2 == 0)
  bind_rows(
    rr_arm(d, "advance_cancel") %>% mutate(endpoint = "Advance cancellation (RR > 1 good)"),
    rr_arm(d, "wasted_slot")    %>% mutate(endpoint = "Wasted slot: DNA or late cancel (RR < 1 good)")
  ) %>% mutate(threshold_days = threshold_days, population = population)
}) %>% bind_rows()

cat("\n=== Intervention vs control across 'advance' thresholds (days of notice) ===\n")
timing_sens %>% mutate(across(where(is.numeric), ~ round(.x, 3))) %>% print(n = Inf, width = Inf)

sens_plot <- ggplot(timing_sens, aes(factor(threshold_days), RR, ymin = conf.low, ymax = conf.high)) +
  geom_hline(yintercept = 1, linetype = "dashed", colour = "grey50") +
  geom_pointrange(colour = "#1d4ed8", linewidth = 0.7) +
  scale_y_log10() +
  facet_grid(endpoint ~ population, scales = "free_y", labeller = label_wrap_gen(28)) +
  labs(title = "Is the result robust to what counts as an 'advance' cancellation?",
       subtitle = "Risk ratio, intervention vs control, 95% CI (modified Poisson, adjusted for baseline DNA risk)",
       x = "Minimum notice to count as advance (days)", y = "Risk ratio (log scale)") +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"), strip.text = element_text(face = "bold"),
        panel.grid.minor = element_blank())
print(sens_plot)
ggsave("outputs/threshold_sensitivity.png", sens_plot, width = 10, height = 6.5, dpi = 300, bg = "white")



# ------------------------------------------------------------------------------
# SECTION 2: PROSPECTIVE MODEL AUDIT & CALIBRATION
# ------------------------------------------------------------------------------
message("--- Phase 1: Prospective model evaluation ---")
 
# LOGIC: (a) only DNA vs Attended is scored. Cancelled patients never had the
# chance to DNA, and the original code silently labelled them "Attended".
# (b) The intervention is designed to change DNA behaviour, which contaminates
# a performance audit, so the headline population is usual care
# (not in trial + control). All-patients is shown for comparison.
audit_model <- function(d, population) {
  d <- d %>% mutate(
    y     = as.integer(clean_outcome == "DNA"),
    y_fct = factor(if_else(y == 1, "DNA", "Attended"), levels = c("DNA", "Attended")),
    lp    = qlogis(pmin(pmax(dna_risk, 0.001), 0.999))
  )
  slope_fit <- glm(y ~ lp,          family = binomial, data = d)
  citl_fit  <- glm(y ~ offset(lp),  family = binomial, data = d)
  prev      <- mean(d$y)
  brier     <- mean((d$y - d$dna_risk)^2)
 
  tibble(
    population     = population,
    n              = nrow(d),
    dna_events     = sum(d$y),
    observed_rate  = prev,
    mean_predicted = mean(d$dna_risk),
    OE_ratio       = sum(d$y) / sum(d$dna_risk),          # 1 = perfect, <1 = over-predicts
    roc_auc        = roc_auc(d, y_fct, dna_risk, event_level = "first")$.estimate,
    pr_auc         = pr_auc(d,  y_fct, dna_risk, event_level = "first")$.estimate,
    brier          = brier,
    brier_skill    = 1 - brier / (prev * (1 - prev)),     # vs predicting the base rate
    cal_intercept  = unname(coef(citl_fit)[1]),           # calibration-in-the-large (0 = ideal)
    cal_slope      = unname(coef(slope_fit)["lp"])        # 1 = ideal, <1 = over-confident
  )
}
 
audit_base <- eval_dat %>%
  filter(clean_outcome %in% c("DNA", "Attended"), !is.na(dna_risk))
 
audit_usual_care <- audit_base %>% filter(trial_arm %in% c("not in trial", "control"))
 
audit_tbl <- bind_rows(
  audit_model(audit_usual_care,                                "Usual care (not in trial + control)"),
  audit_model(audit_base %>% filter(trial_arm == "control"),   "Control arm only"),
  audit_model(audit_base,                                      "All patients (incl. intervention)")
) %>% mutate(across(where(is.numeric), ~ round(.x, 3)))
 
cat("\n=== Prospective model performance ===\n")
cat("(PR-AUC should be read against observed_rate, which is the no-skill baseline)\n")
print(audit_tbl, width = Inf)
write_csv(audit_tbl, "outputs/model_audit.csv")
 
# ---- Calibration plot (usual-care population) --------------------------------
cal_bins <- audit_usual_care %>%
  mutate(y = as.integer(clean_outcome == "DNA"), bin = ntile(dna_risk, 10)) %>%
  group_by(bin) %>%
  summarise(n = n(), events = sum(y), pred = mean(dna_risk), obs = mean(y), .groups = "drop") %>%
  mutate(
    ci = map2(events, n, ~ binom.test(.x, .y)$conf.int),
    lo = map_dbl(ci, 1),
    hi = map_dbl(ci, 2)
  )
 
cal_lim <- min(1, ceiling(max(cal_bins$hi, cal_bins$pred) * 10) / 10)
a1      <- audit_tbl[1, ]
 
cal_plot <- ggplot(cal_bins, aes(pred, obs)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "grey55") +
  geom_linerange(aes(ymin = lo, ymax = hi), colour = "#64748B", linewidth = 0.7) +
  geom_point(aes(size = n), colour = "#1d4ed8", alpha = 0.9) +
  scale_size(range = c(2.5, 6), name = "Patients per decile") +
  scale_x_continuous(labels = scales::label_percent(accuracy = 1)) +
  scale_y_continuous(labels = scales::label_percent(accuracy = 1)) +
  coord_equal(xlim = c(0, cal_lim), ylim = c(0, cal_lim), expand = FALSE) +
  labs(
    title    = "DNA risk model: calibration in usual-care patients",
    subtitle = sprintf("n = %s  |  ROC-AUC %.2f  |  PR-AUC %.2f (baseline %.2f)  |  slope %.2f  |  O:E %.2f",
                       scales::comma(a1$n), a1$roc_auc, a1$pr_auc, a1$observed_rate,
                       a1$cal_slope, a1$OE_ratio),
    x = "Predicted DNA risk (decile mean)",
    y = "Observed DNA rate (95% CI)",
    caption = "Points on the dashed line = perfectly calibrated. Not-in-trial and control patients only."
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title       = element_text(face = "bold", size = 14),
    plot.subtitle    = element_text(colour = "grey35", size = 10),
    plot.caption     = element_text(colour = "grey45", hjust = 0),
    panel.grid.minor = element_blank(),
    legend.position  = "bottom"
  )
print(cal_plot)
ggsave("outputs/calibration_plot.png", cal_plot, width = 7, height = 7.5, dpi = 300, bg = "white")
 
# ------------------------------------------------------------------------------
# SECTION 3: RISK RATIO MODELS (MODIFIED POISSON, ROBUST SEs)
# ------------------------------------------------------------------------------
message("--- Phase 2: ITT and per-protocol models ---")
 
# Every model adjusts for log baseline risk with a free slope. This replaces the
# mix of a linear term (Model 1) and a fixed-slope offset (Model 2/3), so the
# models are comparable and don't assume the risk score is perfectly calibrated.
fit_rr <- function(data, outcome, exposure, analysis, favourable, covars = "log_risk") {
  data <- data %>% filter(!is.na(.data[[outcome]]))
  fit <- glm(reformulate(c(exposure, covars), response = outcome),
             family = poisson(link = "log"), data = data)
  ct  <- coeftest(fit, vcov. = vcovHC(fit, type = "HC1"))
  z   <- qnorm(0.975)
 
  counts <- data %>%
    group_by(level = .data[[exposure]]) %>%
    summarise(n_group = n(), events_group = sum(.data[[outcome]]), .groups = "drop") %>%
    mutate(term = paste0(exposure, as.character(level))) %>%
    select(term, n_group, events_group)
 
  tidy(ct) %>%
    filter(str_starts(term, exposure)) %>%                 # drop intercept & covariate
    mutate(
      RR        = exp(estimate),
      conf.low  = exp(estimate - z * std.error),
      conf.high = exp(estimate + z * std.error),
      analysis  = analysis,
      favourable = favourable                              # which direction is "good"
    ) %>%
    left_join(counts, by = "term")
}
 
label_terms <- c(
  trial_armintervention             = "Intervention vs control",
  pp_exposure2_Tier2_Text_Sent      = "Tier 2 text sent only",
  pp_exposure2_Tier2_Text_Processed = "Tier 2 text, patient intent recorded",
  pp_exposure3_Tier3_Call_Attempted = "Tier 3 coordinator call attempted"
)
 
results <- bind_rows(
  fit_rr(trial_dat, "advance_cancel", "trial_arm",
       sprintf("A. Cancellations with %d+ days' notice (ITT)", ADVANCE_DAYS), "up"),
fit_rr(trial_dat, "wasted_slot", "trial_arm",
       sprintf("B. Wasted slots: DNA or <%d days' notice (ITT, primary)", ADVANCE_DAYS), "down"),
fit_rr(trial_dat %>% filter(clean_outcome %in% c("DNA", "Attended")), "dna_outcome_booked", "trial_arm",
       "C. DNA rate among patients who stayed booked (ITT, conditional)", "down"),
fit_rr(trial_dat, "wasted_slot", "pp_exposure",
       "D. Wasted slots by exposure received (per-protocol, exploratory)", "down")
) %>%
  mutate(
    label = coalesce(unname(label_terms[term]), term),
    p_str = if_else(p.value < 0.001, "< 0.001", paste0("= ", sprintf("%.3f", p.value)))
  )
 
# ---- Tidy console / CSV table ------------------------------------------------
results_tbl <- results %>%
  transmute(
    Analysis        = analysis,
    Comparison      = label,
    `n (group)`     = n_group,
    `Events (group)` = events_group,
    `RR (95% CI)`   = sprintf("%.2f (%.2f to %.2f)", RR, conf.low, conf.high),
    p               = sub("^= ", "", p_str)
  )
 
cat("\n=== Risk ratios (reference = control arm; adjusted for log baseline DNA risk) ===\n")
print(results_tbl, n = Inf, width = Inf)
write_csv(results, "outputs/risk_ratio_results.csv")
 
# ------------------------------------------------------------------------------
# SECTION 4: FOREST PLOT
# ------------------------------------------------------------------------------
plot_df <- results %>%
  mutate(
    analysis = factor(analysis, levels = unique(analysis)),
    verdict = case_when(
      conf.low <= 1 & conf.high >= 1                                      ~ "No clear difference",
      (favourable == "up" & RR > 1) | (favourable == "down" & RR < 1)     ~ "Favourable",
      TRUE                                                                ~ "Unfavourable"
    ),
    verdict    = factor(verdict, levels = c("Favourable", "No clear difference", "Unfavourable")),
    row_label  = paste0(label, " (n = ", scales::comma(n_group), ")"),
    row_label  = factor(row_label, levels = rev(unique(row_label))),
    stat_label = sprintf("  %.2f (%.2f\u2013%.2f)   p %s", RR, conf.low, conf.high, p_str)
  )
 
x_lo <- max(0.05, min(0.5, min(plot_df$conf.low))  * 0.9)
x_hi <- min(20,   max(2.0, max(plot_df$conf.high)) * 1.1)
 
forest_plot <- ggplot(plot_df, aes(x = RR, y = row_label, colour = verdict)) +
  geom_vline(xintercept = 1, linetype = "dashed", colour = "grey50", linewidth = 0.5) +
  geom_linerange(aes(xmin = conf.low, xmax = conf.high), orientation = "y", linewidth = 1) +
  geom_point(shape = 18, size = 4.5) +
  geom_text(aes(x = Inf, label = stat_label), hjust = 0, size = 3.5,
            colour = "#1e293b", show.legend = FALSE) +
  ggforce::facet_col(vars(analysis), scales = "free_y", space = "free") +
  scale_x_log10(
    limits = c(x_lo, x_hi),
    breaks = c(0.1, 0.25, 0.5, 0.75, 1, 1.5, 2, 3, 5, 10),
    labels = scales::label_number(accuracy = 0.01, drop0trailing = TRUE),
    oob    = scales::squish
  ) +
  scale_colour_manual(
    values = c("Favourable" = "#0F766E", "No clear difference" = "#64748B", "Unfavourable" = "#B91C1C"),
    name = NULL, drop = FALSE
  ) +
  coord_cartesian(clip = "off") +
  labs(
    title    = "Outpatient outreach intervention: effect on advance cancellations and DNAs",
    subtitle = "Risk ratios vs control arm, 95% CI (modified Poisson, robust HC1 standard errors, adjusted for baseline DNA risk)",
    x        = "Risk ratio vs control (log scale)",
    y        = NULL,
    caption  = paste(
      "A: advance cancellations = slots recovered (RR > 1 favourable). B-D: fewer wasted slots (RR < 1 favourable).",
      "C conditions on remaining booked, so is not a randomised comparison.",
      "D compares self-selected exposure groups and is exploratory.",
      sep = "\n")
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title         = element_text(face = "bold", size = 14),
    plot.subtitle      = element_text(colour = "grey35", size = 9.5),
    plot.caption       = element_text(colour = "grey45", size = 8.5, hjust = 0),
    plot.caption.position = "plot",
    strip.text         = element_text(face = "bold", hjust = 0, size = 11, colour = "#0f172a"),
    panel.grid.minor   = element_blank(),
    panel.grid.major.y = element_blank(),
    panel.spacing.y    = unit(1, "lines"),
    axis.text.y        = element_text(colour = "#334155", size = 10.5),
    legend.position    = "bottom",
    plot.margin        = margin(10, 175, 10, 10)   # room for the RR (CI) / p column
  )
 
print(forest_plot)
ggsave("outputs/forest_plot.png", forest_plot,
       width = 12, height = max(5, 2.6 + 0.55 * nrow(plot_df)), dpi = 300, bg = "white")
