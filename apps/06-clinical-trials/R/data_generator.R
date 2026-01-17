# Clinical Trial Data Generator
# Generates realistic synthetic clinical trial data

generate_patient_data <- function(n_patients = 500, seed = 42) {
  set.seed(seed)

  # Treatment arms
  treatments <- c("Treatment A", "Treatment B", "Placebo")
  treatment_weights <- c(0.4, 0.4, 0.2)

  # Sites
  sites <- paste0("Site ", sprintf("%02d", 1:10))

  # Generate patient demographics
  patients <- data.frame(
    patient_id = paste0("PT-", sprintf("%04d", 1:n_patients)),
    site = sample(sites, n_patients, replace = TRUE),
    treatment_arm = sample(treatments, n_patients, replace = TRUE, prob = treatment_weights),
    age = round(rnorm(n_patients, mean = 55, sd = 12)),
    sex = sample(c("Male", "Female"), n_patients, replace = TRUE, prob = c(0.55, 0.45)),
    weight_kg = round(rnorm(n_patients, mean = 75, sd = 15), 1),
    stringsAsFactors = FALSE
  )

  # Ensure age is realistic
  patients$age <- pmax(18, pmin(85, patients$age))
  patients$weight_kg <- pmax(45, pmin(150, patients$weight_kg))

  # Add baseline measurements
  patients$baseline_score <- round(rnorm(n_patients, mean = 50, sd = 10), 1)
  patients$baseline_score <- pmax(20, pmin(80, patients$baseline_score))

  # Enrollment dates (over 18 months)
  start_date <- as.Date("2023-01-01")
  patients$enrollment_date <- start_date + sample(0:540, n_patients, replace = TRUE)

  # Calculate follow-up time and events
  # Treatment effects: A > B > Placebo
  hazard_ratio <- ifelse(patients$treatment_arm == "Treatment A", 0.6,
                        ifelse(patients$treatment_arm == "Treatment B", 0.75, 1.0))

  # Base survival time in days
  base_time <- rexp(n_patients, rate = 0.003)  # ~333 days median
  patients$time_to_event <- round(base_time / hazard_ratio)

  # Censoring
  max_follow_up <- as.numeric(Sys.Date() - start_date)
  follow_up_time <- as.numeric(Sys.Date() - patients$enrollment_date)

  patients$event <- ifelse(patients$time_to_event <= follow_up_time, 1, 0)
  patients$follow_up_days <- pmin(patients$time_to_event, follow_up_time)
  patients$follow_up_days <- pmax(1, patients$follow_up_days)

  # Status
  patients$status <- ifelse(patients$event == 1, "Event",
                           ifelse(patients$follow_up_days < 30, "Active", "Ongoing"))

  # Response at week 12 (if patient followed long enough)
  response_prob <- ifelse(patients$treatment_arm == "Treatment A", 0.65,
                         ifelse(patients$treatment_arm == "Treatment B", 0.50, 0.30))
  patients$week12_response <- ifelse(
    patients$follow_up_days >= 84,
    ifelse(runif(n_patients) < response_prob, "Responder", "Non-responder"),
    "Pending"
  )

  # Add endpoint score (improvement from baseline)
  improvement <- ifelse(patients$treatment_arm == "Treatment A", rnorm(n_patients, -15, 8),
                       ifelse(patients$treatment_arm == "Treatment B", rnorm(n_patients, -10, 8),
                              rnorm(n_patients, -5, 8)))
  patients$endpoint_score <- round(patients$baseline_score + improvement, 1)
  patients$endpoint_score <- pmax(10, pmin(90, patients$endpoint_score))
  patients$change_from_baseline <- round(patients$endpoint_score - patients$baseline_score, 1)

  # Adverse events count
  ae_rate <- ifelse(patients$treatment_arm == "Treatment A", 0.4,
                   ifelse(patients$treatment_arm == "Treatment B", 0.35, 0.20))
  patients$adverse_events <- rpois(n_patients, lambda = ae_rate * 2)

  # Serious adverse events
  patients$serious_ae <- rbinom(n_patients, 1, prob = ae_rate * 0.1)

  patients
}

# Generate adverse events detail data
generate_adverse_events <- function(patients, seed = 42) {
  set.seed(seed)

  # AE types
  ae_types <- c(
    "Headache", "Nausea", "Fatigue", "Dizziness", "Rash",
    "Diarrhea", "Insomnia", "Arthralgia", "Back pain", "Cough"
  )

  ae_severity <- c("Mild", "Moderate", "Severe")
  ae_severity_weights <- c(0.6, 0.3, 0.1)

  # Generate AEs based on patient AE counts
  ae_list <- lapply(1:nrow(patients), function(i) {
    n_ae <- patients$adverse_events[i]
    if (n_ae == 0) return(NULL)

    data.frame(
      patient_id = patients$patient_id[i],
      treatment_arm = patients$treatment_arm[i],
      ae_type = sample(ae_types, n_ae, replace = TRUE),
      severity = sample(ae_severity, n_ae, replace = TRUE, prob = ae_severity_weights),
      days_from_enrollment = sample(1:min(patients$follow_up_days[i], 365), n_ae, replace = TRUE),
      stringsAsFactors = FALSE
    )
  })

  ae_data <- do.call(rbind, ae_list)
  if (is.null(ae_data)) {
    ae_data <- data.frame(
      patient_id = character(),
      treatment_arm = character(),
      ae_type = character(),
      severity = character(),
      days_from_enrollment = integer(),
      stringsAsFactors = FALSE
    )
  }

  ae_data
}

# Generate lab values over time
generate_lab_data <- function(patients, seed = 42) {
  set.seed(seed)

  # Generate lab values at baseline, week 4, week 8, week 12
  timepoints <- c(0, 28, 56, 84)

  lab_list <- lapply(1:nrow(patients), function(i) {
    pt <- patients[i, ]
    valid_timepoints <- timepoints[timepoints <= pt$follow_up_days]

    if (length(valid_timepoints) == 0) return(NULL)

    # Biomarker trend based on treatment
    trend <- if (pt$treatment_arm == "Treatment A") -0.8
             else if (pt$treatment_arm == "Treatment B") -0.5
             else -0.1

    baseline_biomarker <- rnorm(1, mean = 100, sd = 20)

    data.frame(
      patient_id = pt$patient_id,
      treatment_arm = pt$treatment_arm,
      day = valid_timepoints,
      visit = paste0("Week ", valid_timepoints / 7),
      biomarker = round(baseline_biomarker + trend * valid_timepoints / 7 + rnorm(length(valid_timepoints), 0, 5), 1),
      hemoglobin = round(rnorm(length(valid_timepoints), mean = 13.5, sd = 1.5), 1),
      wbc = round(rnorm(length(valid_timepoints), mean = 7, sd = 2), 1),
      stringsAsFactors = FALSE
    )
  })

  lab_data <- do.call(rbind, lab_list)
  lab_data$visit[lab_data$day == 0] <- "Baseline"
  lab_data
}

# Summary statistics helper
get_trial_summary <- function(patients) {
  list(
    total_enrolled = nrow(patients),
    by_treatment = table(patients$treatment_arm),
    by_site = table(patients$site),
    events = sum(patients$event),
    event_rate = mean(patients$event),
    median_follow_up = median(patients$follow_up_days),
    response_rate = mean(patients$week12_response == "Responder", na.rm = TRUE)
  )
}
