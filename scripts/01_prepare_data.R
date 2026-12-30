# libraries
library(tidyverse)
library(here)

# configuration
eyetracking_folder <- "~/Desktop/Fall26_Eyetracking_DinoGame/data/tidy"
reaction_time_minimum <- 200
reaction_time_maximum <- 5000
bin_width <- 50
time_course_start <- -200
time_course_end <- 500
eye_movement_delay <- 200
eyetracking_learners <- "Eye-tracking, L2 learners"
within_limits <- function(reaction_time) {
  if_else(reaction_time >= reaction_time_minimum & reaction_time <= reaction_time_maximum,
          reaction_time, NA_real_)
}

# eye-tracking study, trials with the time of each event in ms from sentence onset
# the first syllable of the verb ends at the third consonant when the verb has one (can-ta)
# and at the second consonant when it does not (la-va)
eyetracking_trials <- read_csv(file.path(eyetracking_folder, "gaze_trials.csv"), show_col_types = FALSE) %>%
  filter(trial_type == "experimental", test == "pre") %>%
  mutate(
    first_syllable_marker = if_else(is.na(ms_word3_C3), "word3_C2", "word3_C3"),
    first_syllable_offset = coalesce(ms_word3_C3, ms_word3_C2),
    window_length = ms_word3_suffix - first_syllable_offset
  )

eyetracking_behavior <- eyetracking_trials %>%
  transmute(
    study = eyetracking_learners,
    number = participant,
    participant = paste("Eye-tracking", number),
    test,
    item = paste("Eye-tracking", verb),
    stress,
    correct = accuracy,
    reaction_time = within_limits(ms_KEYBOARD_RESPONSE - ms_word3_suffix)
  )

eyetracking_verbs <- eyetracking_trials %>%
  group_by(verb, stress, first_syllable_marker) %>%
  summarise(
    first_syllable_offset = mean(first_syllable_offset - ms_word3_C1V1),
    suffix_onset = mean(ms_word3_suffix - ms_word3_C1V1),
    window_length = mean(window_length),
    .groups = "drop"
  )

# eye-tracking study, gaze samples in ms from the first syllable offset of the verb
eyetracking_samples <- read_csv(
  file.path(eyetracking_folder, "gaze_samples_pre.csv.gz"), show_col_types = FALSE,
  col_types = cols_only(participant = col_integer(), test = col_character(),
                        trial = col_integer(), ms = col_integer(), aoi = col_character())
) %>%
  inner_join(select(eyetracking_trials, participant, test, trial, verb, stress,
                    first_syllable_offset, window_length),
             by = c("participant", "test", "trial")) %>%
  mutate(time = ms - first_syllable_offset)

count_looks <- function(samples, ...) {
  samples %>%
    group_by(participant, test, trial, verb, stress, ...) %>%
    summarise(target = sum(aoi == "target"), distractor = sum(aoi == "distractor"), .groups = "drop") %>%
    filter(target != distractor) %>%
    transmute(
      study = eyetracking_learners,
      number = participant,
      participant = paste("Eye-tracking", number),
      test, trial,
      item = paste("Eye-tracking", verb),
      stress, ...,
      target_look = as.integer(target > distractor)
    )
}

# 50 ms bins from 200 ms before to 500 ms after the first syllable offset
eyetracking_bins <- eyetracking_samples %>%
  filter(time >= time_course_start, time < time_course_end) %>%
  mutate(time = time_course_start + bin_width * ((time - time_course_start) %/% bin_width)) %>%
  count_looks(time)

# prediction window, from 200 ms after the first syllable offset to 200 ms after suffix onset
eyetracking_window <- eyetracking_samples %>%
  filter(time >= eye_movement_delay, time < window_length + eye_movement_delay) %>%
  count_looks(window_length)

# letter-number sequencing scores
read_memory <- function(file, study_name) {
  read_csv(file, show_col_types = FALSE) %>%
    transmute(study = study_name, number = participant, raw_score, floor)
}

memory_scores <- read_memory(file.path(eyetracking_folder, "letter_number_sequencing_scores.csv"), eyetracking_learners)

# lextale-esp scores, number of words accepted minus twice the number of nonwords accepted
read_lextale <- function(file, study_name) {
  read_csv(file, show_col_types = FALSE) %>%
    transmute(study = study_name, number = participant, lextale = score)
}

lextale_scores <- read_lextale(file.path(eyetracking_folder, "lextale_esp_scores.csv"), eyetracking_learners)

participants <- eyetracking_behavior %>%
  distinct(study, number, participant) %>%
  left_join(memory_scores, by = c("study", "number")) %>%
  left_join(lextale_scores, by = c("study", "number")) %>%
  arrange(study, number)

# files
write_csv(participants, here("data", "participants.csv"))
write_csv(eyetracking_behavior, here("data", "eyetracking_tense_judgment_trials.csv"))
write_csv(eyetracking_verbs, here("data", "eyetracking_verbs.csv"))
write_csv(eyetracking_bins, here("data", "eyetracking_fixation_bins.csv.gz"))
write_csv(eyetracking_window, here("data", "eyetracking_prediction_window.csv"))

print(count(participants, study, memory_score = !is.na(raw_score), floor, lextale_score = !is.na(lextale)))
