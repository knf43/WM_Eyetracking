# WM_Eyetracking

Working memory in the Fall 2026 eye-tracking study (BLiNK Lab, Rutgers). The analysis tests whether working memory (letter-number sequencing raw score) is related to the use of verb stress to predict the verb suffix in the second language learners at pre-test. The EEG study has its own repository (`WM_EEG_Eyetracking`).

## Page

- `index.Rmd` is the results page (`index.html`). Every number, table and figure is calculated when the page is knitted.

## Folders

- `data/participants.csv` has one row per participant, with the participant number, the letter-number sequencing raw score, whether the score is a floor score (0 or 1), and the LexTALE-Esp score.
- `data/language_use.csv` has the language use score of each participant who answered the background questionnaire, by participant number. The score is the mean percentage of Spanish use at home, at work, with friends, and in the media. `scripts/01_prepare_data.R` does not write this file.
- `data/eyetracking_tense_judgment_trials.csv` has one row per response, with the verb stress, accuracy, and the reaction time from suffix onset. Reaction times outside 200 to 5,000 ms are empty.
- `data/eyetracking_verbs.csv` has the 16 verbs with the marker of the first syllable offset and the length of the prediction window.
- `data/eyetracking_fixation_bins.csv.gz` has one row per 50 ms bin of each trial, from 200 ms before to 500 ms after the first syllable offset of the verb, coded as a look to the target or to the distractor.
- `data/eyetracking_prediction_window.csv` has one row per trial with the word fixated from 200 ms after the first syllable offset to 200 ms after suffix onset.
- `figures/` has the figures as png files.

## Scripts

- `run_all.R` runs everything and knits the page.
- `scripts/01_prepare_data.R` reads the files of the eye-tracking project and writes the files in `data/`.
- `scripts/02_models.R` reads the files in `data/`, fits the models and makes the figures. `index.Rmd` runs it.

## Updating

Open `WM_Eyetracking.Rproj` in RStudio and run `source("run_all.R")`. Then commit and push in GitHub Desktop.

`scripts/01_prepare_data.R` reads these files, which have to be up to date first.

| File |
|---|
| `~/Desktop/Fall26_Eyetracking_DinoGame/data/tidy/gaze_trials.csv` |
| `~/Desktop/Fall26_Eyetracking_DinoGame/data/tidy/gaze_samples_pre.csv.gz` |
| `~/Desktop/Fall26_Eyetracking_DinoGame/data/tidy/letter_number_sequencing_scores.csv` |
| `~/Desktop/Fall26_Eyetracking_DinoGame/data/tidy/lextale_esp_scores.csv` |

## Notes

- Participants are identified by number only, from 201.
- The fixations come from the gaze samples extracted from the recordings (`scripts/00_extract_gaze_from_edf.py` of the eye-tracking project), not from the Data Viewer reports. The first syllable of the verb ends at `word3_C3` when the verb has that marker and at `word3_C2` when it does not. The prediction window of mandar is about 15 ms long because its /d/ is that short; the marker was checked in the recordings `S03_C1.wav` and `S03_C2.wav`.
- Reaction time is measured from suffix onset.
- A letter-number sequencing raw score of 0 or 1 is a floor score and is kept. Scores more than 2.5 standard deviations below the mean of all scores are outliers and are excluded (`outlier_sd` in `scripts/02_models.R`).
- The LexTALE-Esp score is the number of words accepted minus twice the number of nonwords accepted. It comes from the quiz "LexTALE-ESP (pre)" of the Spanish course, and from the form done in the lab when the quiz was not finished.
