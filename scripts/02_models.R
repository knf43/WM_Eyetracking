# libraries
library(tidyverse)
library(here)
library(lme4)
library(mgcv)

# configuration
study_name <- "Eye-tracking, L2 learners"
outlier_sd <- 2.5
reliability_splits <- 100
time_knots <- 8
random_knots <- 5
eye_movement_delay <- 200
stress_colors <- c(Paroxytone = "#0072B2", Oxytone = "#D55E00")

score_terms <- c("memory", "condition_memory", "memory_proficiency")
model_terms <- c("condition_code", "memory", "condition_memory", "proficiency", "memory_proficiency")
# the models with language use add two terms to the terms of each group
use_terms <- c("use", "memory_use")

# random effects, from the maximal structure to the most reduced one
random_structures <- c(
  "slopes and correlations by participant and by item" =
    "(1 + condition_code | participant) + (1 + condition_code | item)",
  "slopes by participant and by item, no correlations" =
    "(1 + condition_code || participant) + (1 + condition_code || item)",
  "slope by participant, no correlation" =
    "(1 + condition_code || participant) + (1 | item)"
)

# one row per outcome
outcomes <- tribble(
  ~study,                      ~outcome,            ~family,    ~condition,    ~high,        ~low,         ~unit,
  "Eye-tracking, L2 learners", "Prediction window", "binomial", "Verb Stress", "oxytone",    "paroxytone", "%",
  "Eye-tracking, L2 learners", "Accuracy",          "binomial", "Verb Stress", "oxytone",    "paroxytone", "%",
  "Eye-tracking, L2 learners", "Reaction time",     "gaussian", "Verb Stress", "oxytone",    "paroxytone", "ms"
)

theme_set(theme_minimal(base_size = 12) +
            theme(plot.caption = element_text(hjust = 0), plot.caption.position = "plot",
                  panel.grid.minor = element_blank(), legend.position = "top"))

# functions
save_figure <- function(figure, name, width, height) {
  print(figure)
  ggsave(here("figures", name), figure, width = width, height = height, dpi = 300, bg = "white")
}

fit_model <- function(formula, data, family) {
  if (family == "binomial") {
    glmer(formula, data = data, family = binomial,
          control = glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5)))
  } else {
    lmer(formula, data = data, REML = FALSE, control = lmerControl(optimizer = "bobyqa"))
  }
}

# full model with the first random effects structure that is not singular,
# and a nested model comparison for each term
analyze <- function(data, family, terms = model_terms) {
  data <- data %>%
    filter(!is.na(y)) %>%
    mutate(condition_memory = condition_code * memory, memory_proficiency = memory * proficiency,
           memory_use = memory * use)
  for (structure in names(random_structures)) {
    random <- random_structures[[structure]]
    full <- fit_model(as.formula(paste("y ~", paste(terms, collapse = " + "), "+", random)), data, family)
    if (!isSingular(full)) break
  }
  coefficients <- coef(summary(full))
  comparisons <- map_dfr(terms, function(term) {
    reduced <- fit_model(as.formula(paste("y ~", paste(setdiff(terms, term), collapse = " + "), "+", random)),
                         data, family)
    comparison <- anova(reduced, full)
    tibble(term = term, chi_square = comparison$Chisq[2], p = comparison$`Pr(>Chisq)`[2])
  })
  effects <- tibble(
    term = rownames(coefficients),
    estimate = coefficients[, "Estimate"],
    se = coefficients[, "Std. Error"],
    lower = estimate - qnorm(.975) * se,
    upper = estimate + qnorm(.975) * se
  ) %>%
    left_join(comparisons, by = "term")
  summary <- tibble(
    observations = nobs(full),
    participants = ngrps(full)[["participant"]],
    items = ngrps(full)[["item"]],
    random_effects = structure,
    singular = isSingular(full)
  )
  list(effects = effects, summary = summary)
}

# split-half reliability with the Spearman-Brown correction, from random halves of the trials
spearman_brown <- function(r) 2 * r / (1 + r)

reliability <- function(data) {
  data <- filter(data, !is.na(y))
  one_split <- function() {
    halves <- data %>%
      group_by(participant, condition_code) %>%
      mutate(half = sample(row_number()) %% 2) %>%
      group_by(participant, half, condition_code) %>%
      summarise(y = mean(y), .groups = "drop") %>%
      group_by(participant, half) %>%
      filter(n() == 2) %>%
      summarise(overall = mean(y), difference = y[condition_code > 0] - y[condition_code < 0], .groups = "drop") %>%
      pivot_wider(names_from = half, values_from = c(overall, difference))
    c(overall = cor(halves$overall_0, halves$overall_1, use = "complete.obs"),
      difference = cor(halves$difference_0, halves$difference_1, use = "complete.obs"))
  }
  correlations <- rowMeans(replicate(reliability_splits, one_split()), na.rm = TRUE)
  tibble(overall = spearman_brown(correlations[["overall"]]),
         difference = spearman_brown(correlations[["difference"]]))
}

# working memory, proficiency and language use scores
# language use is the mean percentage of spanish use at home, at work, with friends and in the media
language_use <- read_csv(here("data", "language_use.csv"), show_col_types = FALSE) %>%
  select(participant, spanish_use)

participants <- read_csv(here("data", "participants.csv"), show_col_types = FALSE) %>%
  filter(study == study_name) %>%
  left_join(language_use, by = "participant")

with_score <- filter(participants, !is.na(raw_score))
outlier_limit <- mean(with_score$raw_score) - outlier_sd * sd(with_score$raw_score)

participants <- participants %>%
  mutate(
    memory_status = case_when(
      is.na(raw_score) ~ "No score",
      raw_score < outlier_limit ~ "Outlier",
      TRUE ~ "Valid"
    ),
    analyzed = memory_status == "Valid" & !is.na(lextale)
  )

outliers <- filter(participants, memory_status == "Outlier")

# scores standardized within each study
scores <- participants %>%
  filter(analyzed) %>%
  group_by(study) %>%
  mutate(memory = as.numeric(scale(raw_score)), proficiency = as.numeric(scale(lextale)),
         use = as.numeric(scale(spanish_use))) %>%
  ungroup() %>%
  select(study, participant, raw_score, lextale, spanish_use, memory, proficiency, use)

participant_counts <- participants %>%
  group_by(study) %>%
  summarise(
    learners = n(),
    floor_scores = sum(floor & !is.na(raw_score)),
    outliers = sum(memory_status == "Outlier"),
    no_proficiency = sum(memory_status == "Valid" & is.na(lextale)),
    analyzed = sum(analyzed),
    .groups = "drop"
  )

score_descriptives <- scores %>%
  pivot_longer(c(raw_score, lextale), names_to = "score") %>%
  group_by(study, score) %>%
  summarise(mean = mean(value), sd = sd(value), minimum = min(value), maximum = max(value), .groups = "drop")

score_correlations <- scores %>%
  group_by(study) %>%
  summarise(
    participants = n(),
    r = cor(raw_score, lextale),
    p = cor.test(raw_score, lextale)$p.value,
    .groups = "drop"
  )

use_descriptives <- scores %>%
  group_by(study) %>%
  summarise(
    participants = n(),
    with_use = sum(!is.na(spanish_use)),
    mean = mean(spanish_use, na.rm = TRUE), sd = sd(spanish_use, na.rm = TRUE),
    minimum = min(spanish_use, na.rm = TRUE), maximum = max(spanish_use, na.rm = TRUE),
    memory_r = cor(raw_score, spanish_use, use = "complete.obs"),
    proficiency_r = if (all(is.na(lextale))) NA_real_ else cor(lextale, spanish_use, use = "complete.obs"),
    .groups = "drop"
  )

figure_scores <- scores %>%
  ggplot(aes(x = raw_score, y = lextale)) +
  geom_point(size = 2, alpha = 0.7) +
  labs(x = "Letter-number sequencing raw score", y = "LexTALE-Esp score")
save_figure(figure_scores, "scores.png", 4.5, 3.5)

# data of each outcome, with the outcome in y and the condition coded -0.5 and 0.5
with_scores <- function(data) inner_join(data, select(scores, participant, memory, proficiency, use), by = "participant")

eyetracking_behavior <- read_csv(here("data", "eyetracking_tense_judgment_trials.csv"), show_col_types = FALSE)
eyetracking_window <- read_csv(here("data", "eyetracking_prediction_window.csv"), show_col_types = FALSE)
eyetracking_bins <- read_csv(here("data", "eyetracking_fixation_bins.csv.gz"), show_col_types = FALSE)
eyetracking_verbs <- read_csv(here("data", "eyetracking_verbs.csv"), show_col_types = FALSE)

log_reaction_time <- function(data) if_else(data$correct == 1, log(data$reaction_time), NA_real_)

outcome_data <- bind_rows(
  eyetracking_window %>% mutate(outcome = "Prediction window", y = target_look, level = stress),
  eyetracking_behavior %>% mutate(outcome = "Accuracy", y = correct, level = stress),
  eyetracking_behavior %>% mutate(outcome = "Reaction time", y = log_reaction_time(.), level = stress)
) %>%
  select(study, participant, test, outcome, item, level, y) %>%
  inner_join(outcomes, by = c("study", "outcome")) %>%
  mutate(condition_code = if_else(level == high, 0.5, -0.5)) %>%
  with_scores()

# descriptive statistics of each condition, from the participant means
to_unit <- function(y, outcome, family) {
  case_when(family == "binomial" ~ 100 * y, outcome == "Reaction time" ~ exp(y), TRUE ~ y)
}

participant_means <- outcome_data %>%
  filter(!is.na(y)) %>%
  group_by(study, test, outcome, family, participant, level) %>%
  summarise(value = mean(y), .groups = "drop") %>%
  mutate(value = to_unit(value, outcome, family)) %>%
  inner_join(select(scores, participant, raw_score, lextale), by = "participant")

condition_means <- participant_means %>%
  group_by(study, test, outcome, level) %>%
  summarise(participants = n(), mean = mean(value), sd = sd(value), .groups = "drop")

# mixed effects models
set.seed(26)

models <- outcome_data %>%
  group_by(study, test, outcome, family) %>%
  nest() %>%
  ungroup() %>%
  mutate(
    result = map2(data, family, analyze),
    reliability = map(data, reliability)
  )

effects <- models %>%
  transmute(study, test, outcome, effects = map(result, "effects")) %>%
  unnest(effects)

summaries <- models %>%
  transmute(study, test, outcome, summary = map(result, "summary")) %>%
  unnest(summary)

reliabilities <- models %>%
  select(study, test, outcome, reliability) %>%
  unnest(reliability)

# models with language use, for the participants with a language use score
use_models <- outcome_data %>%
  filter(!is.na(use)) %>%
  group_by(study, test, outcome, family) %>%
  nest() %>%
  ungroup() %>%
  mutate(result = map2(data, family, ~ analyze(.x, .y, c(model_terms, use_terms))))

use_effects <- use_models %>%
  transmute(study, test, outcome, effects = map(result, "effects")) %>%
  unnest(effects)

use_summaries <- use_models %>%
  transmute(study, test, outcome, summary = map(result, "summary")) %>%
  unnest(summary)

# time course of target fixations, 50 ms bins around the first syllable offset of the verb
gamm_data <- eyetracking_bins %>%
  with_scores() %>%
  arrange(test, participant, trial, time) %>%
  group_by(test, participant, trial) %>%
  mutate(trial_start = row_number() == 1) %>%
  ungroup() %>%
  mutate(
    oxytone = as.numeric(stress == "oxytone"),
    memory_oxytone = memory * oxytone,
    memory_proficiency = memory * proficiency,
    memory_use = memory * use,
    stress_ordered = factor(stress, levels = c("paroxytone", "oxytone"), ordered = TRUE),
    participant = factor(participant),
    item = factor(item)
  )

contrasts(gamm_data$stress_ordered) <- "contr.treatment"

gamm_formula <- target_look ~ s(time, k = time_knots) + s(time, by = oxytone, k = time_knots) +
  s(time, by = memory, k = time_knots) + s(time, by = memory_oxytone, k = time_knots) +
  s(time, by = proficiency, k = time_knots) + s(time, by = memory_proficiency, k = time_knots) +
  s(time, participant, bs = "fs", m = 1, k = random_knots) +
  s(time, participant, by = stress_ordered, bs = "fs", m = 1, k = random_knots) +
  s(item, bs = "re")

gamm_terms <- c(
  "s(time):oxytone" = "condition_code",
  "s(time):memory" = "memory",
  "s(time):memory_oxytone" = "condition_memory",
  "s(time):proficiency" = "proficiency",
  "s(time):memory_proficiency" = "memory_proficiency",
  "s(time):use" = "use",
  "s(time):memory_use" = "memory_use"
)

# time course model with language use
gamm_use_formula <- update(gamm_formula, . ~ . + s(time, by = use, k = time_knots) +
                             s(time, by = memory_use, k = time_knots))

# logistic gamm with an AR1 error model for the bins of each trial
fit_gamm <- function(data, formula = gamm_formula) {
  environment(formula) <- environment()
  without_ar1 <- bam(formula, data = data, family = binomial, discrete = TRUE)
  residuals_without_ar1 <- resid(without_ar1)
  same_trial <- !data$trial_start[-1]
  rho <- cor(residuals_without_ar1[-1][same_trial], residuals_without_ar1[-nrow(data)][same_trial])
  bam(formula, data = data, family = binomial, discrete = TRUE, rho = rho, AR.start = data$trial_start)
}

# mean of each term over the window in log-odds, for the direction of the effect
gamm_effects <- function(model) {
  grid <- tibble(
    time = sort(unique(model$model$time)), oxytone = 1, memory = 1, memory_oxytone = 1,
    proficiency = 1, memory_proficiency = 1, use = 1, memory_use = 1,
    participant = model$model$participant[1], item = model$model$item[1],
    stress_ordered = model$model$stress_ordered[1]
  )
  term_means <- colMeans(predict(model, grid, type = "terms"))
  summary(model)$s.table %>%
    as_tibble(rownames = "smooth") %>%
    filter(smooth %in% names(gamm_terms)) %>%
    transmute(term = unname(gamm_terms[smooth]), estimate = unname(term_means[smooth]),
              edf, chi_square = Chi.sq, p = `p-value`)
}

gamm_models <- tibble(test = "pre") %>%
  mutate(
    data = list(gamm_data),
    model = map(data, fit_gamm),
    effects = map(model, gamm_effects),
    observations = map_int(data, nrow),
    participants = map_int(data, ~ n_distinct(.x$participant)),
    trials = map_int(data, ~ nrow(distinct(.x, participant, trial)))
  )

gamm_results <- gamm_models %>% select(test, effects) %>% unnest(effects)

gamm_use_model <- fit_gamm(filter(gamm_data, !is.na(use)), gamm_use_formula)
gamm_use_results <- gamm_effects(gamm_use_model) %>% mutate(test = "pre")

time_course <- gamm_data %>%
  group_by(test, participant, stress, time) %>%
  summarise(percent_target = 100 * mean(target_look), .groups = "drop") %>%
  group_by(test, stress, time) %>%
  summarise(participants = n(), mean = mean(percent_target), se = sd(percent_target) / sqrt(participants),
            .groups = "drop") %>%
  mutate(stress = factor(str_to_title(stress), levels = names(stress_colors)))

figure_time_course <- time_course %>%
  ggplot(aes(x = time, y = mean, color = stress, fill = stress)) +
  geom_hline(yintercept = 50, linetype = "dashed", color = "grey50") +
  geom_vline(xintercept = 0, color = "grey50") +
  geom_vline(xintercept = eye_movement_delay, linetype = "dotted", color = "grey50") +
  geom_ribbon(aes(ymin = mean - se, ymax = mean + se), alpha = 0.2, color = NA) +
  geom_line(linewidth = 0.8) +
  scale_color_manual(values = stress_colors, name = "Verb stress") +
  scale_fill_manual(values = stress_colors, name = "Verb stress") +
  labs(x = "Time from the first syllable offset of the verb (ms)", y = "Target fixations (%)")
save_figure(figure_time_course, "time_course.png", 5.5, 4)

# figures of each outcome against the working memory score
plot_outcomes <- function(selected_study, selected_test, colors, legend) {
  axis_labels <- outcomes %>%
    filter(study == selected_study) %>%
    transmute(outcome, panel = paste0(outcome, " (", unit, ")"))
  participant_means %>%
    filter(study == selected_study, test == selected_test) %>%
    inner_join(axis_labels, by = "outcome") %>%
    mutate(panel = factor(panel, levels = axis_labels$panel),
           level = factor(str_to_title(level), levels = names(colors))) %>%
    ggplot(aes(x = raw_score, y = value, color = level)) +
    geom_point(size = 1.8, alpha = 0.7) +
    geom_smooth(method = "lm", formula = y ~ x, se = FALSE, linewidth = 0.8) +
    facet_wrap(~ panel, scales = "free_y") +
    scale_color_manual(values = colors, name = legend) +
    labs(x = "Letter-number sequencing raw score", y = NULL)
}

figure_eyetracking <- plot_outcomes(study_name, "pre", stress_colors, "Verb stress")
save_figure(figure_eyetracking, "eyetracking_outcomes.png", 8, 3.2)

print(participant_counts)
print(summaries, n = Inf)
print(effects, n = Inf)
print(gamm_results, n = Inf)
print(reliabilities, n = Inf)
