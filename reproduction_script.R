# ==============================================================================
# COMPUTATIONAL REPRODUCTION
#
# Gimenez et al. (2022). Pelvic floor muscle function differs between supine and
# standing positions in women with stress urinary incontinence: an experimental
# crossover study. Journal of Physiotherapy, 68, 51-60.
#
# HOW TO RUN
#   Open this script in RStudio, set the working directory to the folder that
#   contains pkg/ and paper/, and run the script from top to bottom. The files in
#   pkg/ are only read, never changed. Results are saved in a new folder called
#   reproduction_output/.
#
# PAGE NUMBERS
#   Page numbers are the journal's page numbers (page 51 is page 1 of the PDF).
#   "eAddenda" refers to the Word file in pkg/ (Tables 3, 5, 7 and 9).
#
# CONTENTS
#    1. Packages
#    2. Read and prepare the data
#    3. Sample size calculation            (page 56, Data analysis)
#    4. Participant numbers                (page 52, Figure 1; page 56, Results)
#    5. Table 1: participant percentages   (page 56)
#    6. Normality tests                    (page 56, Data analysis)
#    7. Tables 2 and 3: manometry          (page 56; eAddenda)
#    8. Tables 4 and 5: vaginal palpation  (page 57; eAddenda)
#    9. Figure 6: boxplots                 (page 57)
#   10. Tables 6 and 7: dynamometry        (page 58; eAddenda)
#   11. Tables 8 and 9: electromyography   (page 58; eAddenda)
#   12. Correlations                       (page 57, Results text)
#   13. Abstract                           (page 51)
#   14. Compare every result with the paper
#
# WHAT CANNOT BE REPRODUCED (the data were not shared)
#   - Table 1, page 56: all means, SDs, medians and IQRs (such as age and BMI).
#     The counts cannot be checked either, only the percentages based on them.
#   - Page 53: the pilot reliability results (weighted kappa, Cronbach's alpha).
#   - Figure 1, page 52: the 105 women contacted, the 4 women who were not
#     randomised, and the device that caused each woman's discomfort.
#
# ABBREVIATIONS
#   mvc = maximum voluntary contraction     emg = electromyography
#   sd  = standard deviation                ci  = confidence interval
# ==============================================================================


# 1. PACKAGES ------------------------------------------------------------------

# Install these once if needed:
# install.packages(c("tidyverse", "readxl"))

library(tidyverse) # data preparation, tables and figures
library(readxl)    # reading Excel files

# These settings only change how results are shown in the console: wider tables
# and 4 significant digits. They do not change any calculation.
options(width = 180, pillar.sigfig = 4)


# 2. READ AND PREPARE THE DATA -------------------------------------------------

# eAddenda Table 10 contains one row per woman. The first three rows of the
# sheet are headers, so the data are in rows 4 to 104. We give every column a
# clear name ourselves.
column_names <- c(
  "participant_number",
  "measurement_order",
  "resting_pressure_supine",  "resting_pressure_standing",
  "mvc_pressure_supine",      "mvc_pressure_standing",
  "oxford_scale_supine",      "oxford_scale_standing",
  "endurance_supine",         "endurance_standing",
  "fast_contractions_supine", "fast_contractions_standing",
  "passive_force_supine",     "passive_force_standing",
  "active_force_supine",      "active_force_standing",
  "resting_emg_supine",       "resting_emg_standing",
  "mvc_emg_supine",           "mvc_emg_standing",
  "exclusion_reason"
)

# Column 1 is a number, column 2 is text, columns 3 to 20 are the 18 outcome
# measurements, and column 21 is text.
column_types <- c("numeric", "text", rep("numeric", times = 18), "text")

all_participants <- read_excel(
  path = "pkg/1-s2.0-S1836955321001387-mmc1.xlsx",
  sheet = "Individual outcome data ", # the sheet name really ends with a space
  range = "A4:U104",
  col_names = column_names,
  col_types = column_types,
  na = ""                             # empty cells are missing values
)

# Group 1 was assessed in supine first, Group 2 in standing first (page 53).
all_participants <- all_participants |>
  mutate(
    randomised_group = case_when(
      measurement_order == "Supine then standing" ~ "Group 1",
      measurement_order == "Standing then supine" ~ "Group 2"
    )
  )

# The paper analyses the women who were not excluded because of discomfort
# (n = 89). Women without an exclusion reason are the ones who were analysed.
analysed_participants <- all_participants |>
  filter(is.na(exclusion_reason))

# Reshape the data to one row per woman per outcome, with the supine and the
# standing score next to each other. For example, the columns
# mvc_pressure_supine and mvc_pressure_standing become one row with
# outcome = "mvc_pressure" and the columns "supine" and "standing".
analysed_outcomes <- analysed_participants |>
  pivot_longer(
    cols = ends_with(c("_supine", "_standing")),
    names_to = c("outcome", ".value"),
    names_pattern = "(.*)_(supine|standing)"
  ) |>
  # The paper always reports standing relative to supine. A negative difference
  # therefore means that the score was lower in standing.
  mutate(difference = standing - supine) |>
  select(
    participant_number, randomised_group, outcome,
    supine, standing, difference
  )

print(analysed_outcomes)


# 3. SAMPLE SIZE CALCULATION ---------------------------------------------------
# Page 56, Data analysis: "at least 63 patients", based on a difference of
# 2 cmH2O, SD 4, two-tailed alpha of 0.05 and 80% power.

# The paper does not say which formula was used, so three options are shown.

# Option A: a paired t-test, which fits the design of this study. This assumes
# that 4 is the SD of the differences between the two positions.
sample_size_paired_t_test <- power.t.test(
  n = NULL, # NULL means: calculate this value
  delta = 2,
  sd = 4,
  sig.level = 0.05,
  power = 0.80,
  type = "paired",
  alternative = "two.sided"
)
print(sample_size_paired_t_test) # 33.4, so 34 women

# Option B: a t-test that compares two separate groups of women.
sample_size_independent_t_test <- power.t.test(
  n = NULL,
  delta = 2,
  sd = 4,
  sig.level = 0.05,
  power = 0.80,
  type = "two.sample",
  alternative = "two.sided"
)
print(sample_size_independent_t_test) # 63.8, so 64 women per group

# Option C: the textbook formula for two separate groups that uses the normal
# distribution: n per group = 2 * (z_alpha + z_power)^2 * sd^2 / difference^2.
# This is the option that gives the 63 reported in the paper.
z_value_alpha <- qnorm(p = 1 - 0.05 / 2, mean = 0, sd = 1) # 1.96
z_value_power <- qnorm(p = 0.80, mean = 0, sd = 1)         # 0.84

sample_size_normal_formula <-
  2 * (z_value_alpha + z_value_power)^2 * 4^2 / 2^2
print(sample_size_normal_formula) # 62.8, so 63

sample_size_reproduced <- tibble(
  outcome = "required sample size",
  participants = "All participants",
  sample_size = as.character(ceiling(sample_size_normal_formula)) # round up
)

sample_size_reported <- tibble(
  outcome = "required sample size",
  participants = "All participants",
  sample_size = "63"
)


# 4. PARTICIPANT NUMBERS -------------------------------------------------------
# Page 52, Figure 1 and page 56, Results, "Participants".

participant_numbers_per_group <- all_participants |>
  group_by(randomised_group) |>
  summarise(
    randomised = n(),
    excluded = sum(!is.na(exclusion_reason)),
    analysed = sum(is.na(exclusion_reason))
  ) |>
  rename(participants = randomised_group)

participant_numbers_total <- participant_numbers_per_group |>
  summarise(
    participants = "All participants",
    randomised = sum(randomised),
    excluded = sum(excluded),
    analysed = sum(analysed)
  )

participant_numbers_reproduced <- bind_rows(
  participant_numbers_total,
  participant_numbers_per_group
) |>
  mutate(
    outcome = "number of women",
    # Stored as text so that all results can be compared in section 14
    across(.cols = c(randomised, excluded, analysed), .fns = as.character)
  )
print(participant_numbers_reproduced)

participant_numbers_reported <- tribble(
  ~outcome,          ~participants,      ~randomised, ~excluded, ~analysed,
  "number of women", "All participants", "101",       "12",      "89",
  "number of women", "Group 1",          "52",        "7",       "45",
  "number of women", "Group 2",          "49",        "5",       "44"
)


# 5. TABLE 1: PARTICIPANT PERCENTAGES ------------------------------------------
# Page 56, Table 1. The individual data behind this table were not shared. We
# can only check whether the printed percentages follow from the printed counts.

# The counts and percentages below were typed over from Table 1.
table_1_printed_values <- tribble(
  ~outcome,                       ~participants,      ~count, ~percentage,
  "marital status: single",       "All participants", 19,     "19",
  "marital status: single",       "Group 1",          9,      "17",
  "marital status: single",       "Group 2",          10,     "20",
  "marital status: married",      "All participants", 62,     "61",
  "marital status: married",      "Group 1",          32,     "62",
  "marital status: married",      "Group 2",          30,     "61",
  "marital status: divorced",     "All participants", 12,     "12",
  "marital status: divorced",     "Group 1",          7,      "14",
  "marital status: divorced",     "Group 2",          5,      "10",
  "marital status: widowed",      "All participants", 8,      "8",
  "marital status: widowed",      "Group 1",          4,      "8",
  "marital status: widowed",      "Group 2",          4,      "8",
  "education: primary/secondary", "All participants", 86,     "85",
  "education: primary/secondary", "Group 1",          44,     "85",
  "education: primary/secondary", "Group 2",          42,     "86",
  "education: university",        "All participants", 15,     "15",
  "education: university",        "Group 1",          8,      "15",
  "education: university",        "Group 2",          7,      "14",
  "ethnicity: Asian",             "All participants", 1,      "1",
  "ethnicity: Asian",             "Group 1",          1,      "2",
  "ethnicity: Asian",             "Group 2",          0,      "0",
  "ethnicity: Black",             "All participants", 7,      "7",
  "ethnicity: Black",             "Group 1",          2,      "4",
  "ethnicity: Black",             "Group 2",          5,      "10",
  "ethnicity: Caucasian",         "All participants", 49,     "49",
  "ethnicity: Caucasian",         "Group 1",          25,     "48",
  "ethnicity: Caucasian",         "Group 2",          24,     "49",
  "ethnicity: mixed race",        "All participants", 44,     "44",
  "ethnicity: mixed race",        "Group 1",          24,     "46",
  "ethnicity: mixed race",        "Group 2",          20,     "41",
  "incontinence type: stress",    "All participants", 51,     "51",
  "incontinence type: stress",    "Group 1",          24,     "46",
  "incontinence type: stress",    "Group 2",          27,     "55",
  "incontinence type: mixed",     "All participants", 50,     "50",
  "incontinence type: mixed",     "Group 1",          28,     "54",
  "incontinence type: mixed",     "Group 2",          22,     "45",
  "positive cough test",          "All participants", 101,    "100",
  "positive cough test",          "Group 1",          52,     "100",
  "positive cough test",          "Group 2",          49,     "100"
)

table_1_reported <- table_1_printed_values |>
  select(outcome, participants, percentage)

# Divide each count by the number of randomised women in that column of Table 1.
# In sprintf(), "%.0f" means: show this number with 0 decimals.
table_1_reproduced <- table_1_printed_values |>
  mutate(
    number_of_women = case_when(
      participants == "All participants" ~ 101,
      participants == "Group 1" ~ 52,
      participants == "Group 2" ~ 49
    ),
    percentage = sprintf(fmt = "%.0f", 100 * count / number_of_women)
  ) |>
  select(outcome, participants, percentage)

# Check that the counts of Group 1 and Group 2 add up to the total count.
table_1_count_check <- table_1_printed_values |>
  select(outcome, participants, count) |>
  pivot_wider(names_from = participants, values_from = count) |>
  mutate(
    groups_add_up_to_total = `Group 1` + `Group 2` == `All participants`
  )
print(table_1_count_check, n = Inf)


# 6. NORMALITY TESTS -----------------------------------------------------------
# Page 56, Data analysis: normality was tested with the Kolmogorov-Smirnov test,
# and the Wilcoxon test replaced the paired t-test "where applicable".
# The paper does not report these results, so there is nothing to compare with.

# Each set of scores is compared with a normal distribution ("pnorm") that has
# the same mean and SD. A p-value below 0.05 suggests the scores are not normal.
# suppressWarnings() hides the warning that some women have identical scores.
# Because of those ties, and because the mean and SD are estimated from the same
# data, these p-values are approximate.
normality_tests <- analysed_outcomes |>
  pivot_longer(
    cols = c(supine, standing, difference),
    names_to = "score_type",
    values_to = "score"
  ) |>
  group_by(outcome, score_type) |>
  summarise(
    kolmogorov_smirnov_p_value = suppressWarnings(
      ks.test(
        x = score,
        y = "pnorm",
        mean = mean(score),
        sd = sd(score),
        alternative = "two.sided"
      )$p.value
    ),
    .groups = "drop"
  ) |>
  mutate(not_normally_distributed = kolmogorov_smirnov_p_value < 0.05)
print(normality_tests, n = Inf)


# 7. TABLES 2 AND 3: MANOMETRY -------------------------------------------------

## Table 2, page 56: all participants ----
# Also reported in the Results text on pages 56 and 57.
# MVC pressure is the primary outcome of the study.

# The paired t-test for the primary outcome, written out in full. The same test
# is used inside summarise() for the other outcomes below.
mvc_pressure_t_test <- t.test(
  x = analysed_participants$mvc_pressure_standing,
  y = analysed_participants$mvc_pressure_supine,
  alternative = "two.sided",
  mu = 0,            # the difference if body position has no effect
  paired = TRUE,     # both measurements come from the same woman
  conf.level = 0.95
)
print(mvc_pressure_t_test)

# The unrounded results. conf.int[1] is the lower limit of the confidence
# interval and conf.int[2] is the upper limit.
table_2_unrounded <- analysed_outcomes |>
  filter(outcome %in% c("resting_pressure", "mvc_pressure")) |>
  group_by(outcome) |>
  summarise(
    number_of_women = n(),
    supine_mean = mean(supine),
    supine_sd = sd(supine),
    standing_mean = mean(standing),
    standing_sd = sd(standing),
    mean_difference = mean(difference),
    ci_lower = t.test(
      x = standing, y = supine, paired = TRUE, conf.level = 0.95
    )$conf.int[1],
    ci_upper = t.test(
      x = standing, y = supine, paired = TRUE, conf.level = 0.95
    )$conf.int[2]
  )
print(table_2_unrounded, width = Inf)

# The same results, written as they are printed in the paper (0 decimals).
table_2_reproduced <- table_2_unrounded |>
  mutate(
    participants = "All participants",
    supine = sprintf("%.0f (%.0f)", supine_mean, supine_sd),
    standing = sprintf("%.0f (%.0f)", standing_mean, standing_sd),
    difference = sprintf(
      "%.0f (%.0f to %.0f)", mean_difference, ci_lower, ci_upper
    )
  ) |>
  select(outcome, participants, supine, standing, difference)
print(table_2_reproduced)

table_2_reported <- tribble(
  ~outcome,           ~participants,      ~supine,   ~standing, ~difference,
  "resting_pressure", "All participants", "33 (9)",  "40 (9)",  "7 (5 to 10)",
  "mvc_pressure",     "All participants", "32 (18)", "25 (13)", "-7 (-10 to -4)"
)

## Table 3, eAddenda: by randomised group ----
# The code is the same as for Table 2, but also grouped by randomised_group.

table_3_unrounded <- analysed_outcomes |>
  filter(outcome %in% c("resting_pressure", "mvc_pressure")) |>
  group_by(outcome, randomised_group) |>
  summarise(
    number_of_women = n(),
    supine_mean = mean(supine),
    supine_sd = sd(supine),
    standing_mean = mean(standing),
    standing_sd = sd(standing),
    mean_difference = mean(difference),
    ci_lower = t.test(
      x = standing, y = supine, paired = TRUE, conf.level = 0.95
    )$conf.int[1],
    ci_upper = t.test(
      x = standing, y = supine, paired = TRUE, conf.level = 0.95
    )$conf.int[2],
    .groups = "drop"
  )
print(table_3_unrounded, width = Inf)

table_3_reproduced <- table_3_unrounded |>
  mutate(
    participants = randomised_group,
    supine = sprintf("%.0f (%.0f)", supine_mean, supine_sd),
    standing = sprintf("%.0f (%.0f)", standing_mean, standing_sd),
    difference = sprintf(
      "%.0f (%.0f to %.0f)", mean_difference, ci_lower, ci_upper
    )
  ) |>
  select(outcome, participants, supine, standing, difference)
print(table_3_reproduced)

table_3_reported <- tribble(
  ~outcome,           ~participants, ~supine,   ~standing, ~difference,
  "resting_pressure", "Group 1",     "32 (10)", "39 (10)", "7 (4 to 10)",
  "resting_pressure", "Group 2",     "34 (8)",  "42 (8)",  "8 (5 to 11)",
  "mvc_pressure",     "Group 1",     "33 (20)", "26 (14)", "-7 (-11 to -3)",
  "mvc_pressure",     "Group 2",     "31 (17)", "24 (11)", "-7 (-11 to -3)"
)


# 8. TABLES 4 AND 5: VAGINAL PALPATION -----------------------------------------

## Table 4, page 57: all participants ----
# Also reported in the Results text on page 57.

# CHOICE 1: QUARTILES
#   The IQR is printed as the 25th to the 75th percentile. There are several ways
#   to calculate percentiles and the paper does not say which one was used.
#   We use type = 2, because it reproduces all printed quartiles in Tables 4 and
#   5. With R's default (type = 7), one printed quartile would be different: the
#   75th percentile of fast contractions in standing in Group 2 (Table 5).
#
# CHOICE 2: CONFIDENCE INTERVAL OF THE MEDIAN DIFFERENCE
#   The paper does not say how this was calculated. The interval that belongs to
#   the sign test reproduces Table 4. It works as follows:
#     a. Sort the 89 differences from low to high.
#     b. Use the binomial distribution to find which position in that sorted list
#        is the lower limit. If the true median is 0, each difference has a 50%
#        chance (prob = 0.5) of being above or below it.
#     c. Count the same number of positions from the end for the upper limit.

table_4_unrounded <- analysed_outcomes |>
  filter(outcome %in% c("oxford_scale", "endurance", "fast_contractions")) |>
  group_by(outcome) |>
  summarise(
    number_of_women = n(),
    supine_median = median(supine),
    supine_quartile_1 = quantile(supine, probs = 0.25, type = 2),
    supine_quartile_3 = quantile(supine, probs = 0.75, type = 2),
    standing_median = median(standing),
    standing_quartile_1 = quantile(standing, probs = 0.25, type = 2),
    standing_quartile_3 = quantile(standing, probs = 0.75, type = 2),
    median_difference = median(difference),
    # Step b: the position of the lower limit in the sorted list
    ci_lower_position = qbinom(p = 0.025, size = number_of_women, prob = 0.5),
    # Step c: the position of the upper limit in the sorted list
    ci_upper_position = number_of_women - ci_lower_position + 1,
    # Step a: sort the differences, then take the values at those positions
    ci_lower = sort(difference)[ci_lower_position],
    ci_upper = sort(difference)[ci_upper_position]
  )
print(table_4_unrounded, width = Inf)

table_4_reproduced <- table_4_unrounded |>
  mutate(
    participants = "All participants",
    supine = sprintf(
      "%.0f (%.0f to %.0f)",
      supine_median, supine_quartile_1, supine_quartile_3
    ),
    standing = sprintf(
      "%.0f (%.0f to %.0f)",
      standing_median, standing_quartile_1, standing_quartile_3
    ),
    difference = sprintf(
      "%.0f (%.0f to %.0f)", median_difference, ci_lower, ci_upper
    )
  ) |>
  select(outcome, participants, supine, standing, difference)
print(table_4_reproduced)

table_4_reported <- tribble(
  ~outcome,            ~participants,      ~supine,      ~standing,    ~difference,
  "oxford_scale",      "All participants", "2 (2 to 3)", "2 (1 to 2)", "0 (-1 to 0)",
  "endurance",         "All participants", "4 (3 to 4)", "2 (2 to 3)", "-1 (-1 to -1)",
  "fast_contractions", "All participants", "6 (4 to 8)", "3 (2 to 5)", "-2 (-3 to -2)"
)

## Table 5, eAddenda: by randomised group ----
# The caption of Table 5 announces median differences with confidence intervals,
# but the table itself shows p-values of the Wilcoxon test. We reproduce the
# p-values.

table_5_unrounded <- analysed_outcomes |>
  filter(outcome %in% c("oxford_scale", "endurance", "fast_contractions")) |>
  group_by(outcome, randomised_group) |>
  summarise(
    number_of_women = n(),
    supine_median = median(supine),
    supine_quartile_1 = quantile(supine, probs = 0.25, type = 2),
    supine_quartile_3 = quantile(supine, probs = 0.75, type = 2),
    standing_median = median(standing),
    standing_quartile_1 = quantile(standing, probs = 0.25, type = 2),
    standing_quartile_3 = quantile(standing, probs = 0.75, type = 2),
    wilcoxon_p_value = wilcox.test(
      x = standing,
      y = supine,
      alternative = "two.sided",
      mu = 0,
      paired = TRUE,
      exact = FALSE,  # an exact p-value is not possible with tied scores
      correct = FALSE # no continuity correction
    )$p.value,
    .groups = "drop"
  )
print(table_5_unrounded, width = Inf)

# One quartile is exactly 4.5, which the paper prints as 5. R would print it as
# 4, because R rounds halves to the nearest even number. Adding 0.5 and then
# rounding down with floor() always rounds halves up, as the paper does.
table_5_reproduced <- table_5_unrounded |>
  mutate(
    across(
      .cols = contains(c("median", "quartile")),
      .fns = ~ floor(.x + 0.5)
    ),
    participants = randomised_group,
    supine = sprintf(
      "%.0f (%.0f to %.0f)",
      supine_median, supine_quartile_1, supine_quartile_3
    ),
    standing = sprintf(
      "%.0f (%.0f to %.0f)",
      standing_median, standing_quartile_1, standing_quartile_3
    ),
    wilcoxon_p_value = if_else(
      condition = wilcoxon_p_value < 0.001,
      true = "< 0.001",
      false = sprintf("%.3f", wilcoxon_p_value)
    )
  ) |>
  select(outcome, participants, supine, standing, wilcoxon_p_value)
print(table_5_reproduced)

table_5_reported <- tribble(
  ~outcome,            ~participants, ~supine,      ~standing,    ~wilcoxon_p_value,
  "oxford_scale",      "Group 1",     "2 (2 to 3)", "2 (1 to 2)", "< 0.001",
  "oxford_scale",      "Group 2",     "2 (2 to 3)", "2 (1 to 2)", "< 0.001",
  "endurance",         "Group 1",     "3 (3 to 4)", "2 (2 to 3)", "< 0.001",
  "endurance",         "Group 2",     "4 (3 to 5)", "2 (2 to 3)", "< 0.001",
  "fast_contractions", "Group 1",     "6 (4 to 8)", "3 (2 to 5)", "< 0.001",
  "fast_contractions", "Group 2",     "6 (4 to 8)", "3 (2 to 5)", "< 0.001"
)


# 9. FIGURE 6: BOXPLOTS --------------------------------------------------------
# Page 57, Figure 6: (a) Modified Oxford Scale, (b) endurance and (c) fast
# contractions. This figure has to be compared with the paper by eye.

figure_6_data <- analysed_outcomes |>
  filter(outcome %in% c("oxford_scale", "endurance", "fast_contractions")) |>
  pivot_longer(
    cols = c(supine, standing),
    names_to = "body_position",
    values_to = "score"
  ) |>
  mutate(
    # factor() sets the order in which the positions and panels are shown
    body_position = factor(
      body_position,
      levels = c("supine", "standing"),
      labels = c("Supine", "Standing")
    ),
    outcome = factor(
      outcome,
      levels = c("oxford_scale", "endurance", "fast_contractions"),
      labels = c(
        "a. Modified Oxford Scale (0 to 5)",
        "b. Endurance (s)",
        "c. Fast contractions (n)"
      )
    )
  )

figure_6_reproduced <- ggplot(
  data = figure_6_data,
  mapping = aes(x = body_position, y = score)
) +
  geom_boxplot(
    coef = Inf, # the whiskers run from the lowest to the highest score
    fill = "lightblue",
    width = 0.4
  ) +
  facet_wrap(facets = vars(outcome), scales = "free_y") +
  expand_limits(y = 0) + # start the vertical axis at 0, as in the paper
  scale_y_continuous(breaks = 0:10) + # only show whole numbers on the axis
  labs(x = NULL, y = "Score") +
  theme_classic()
print(figure_6_reproduced)


# 10. TABLES 6 AND 7: DYNAMOMETRY ----------------------------------------------

## Table 6, page 58: all participants ----
# Also reported in the Results text on page 57.

table_6_unrounded <- analysed_outcomes |>
  filter(outcome %in% c("passive_force", "active_force")) |>
  group_by(outcome) |>
  summarise(
    number_of_women = n(),
    supine_mean = mean(supine),
    supine_sd = sd(supine),
    standing_mean = mean(standing),
    standing_sd = sd(standing),
    mean_difference = mean(difference),
    ci_lower = t.test(
      x = standing, y = supine, paired = TRUE, conf.level = 0.95
    )$conf.int[1],
    ci_upper = t.test(
      x = standing, y = supine, paired = TRUE, conf.level = 0.95
    )$conf.int[2]
  )
print(table_6_unrounded, width = Inf)

# "%.2f" means: show this number with 2 decimals.
table_6_reproduced <- table_6_unrounded |>
  mutate(
    participants = "All participants",
    supine = sprintf("%.2f (%.2f)", supine_mean, supine_sd),
    standing = sprintf("%.2f (%.2f)", standing_mean, standing_sd),
    difference = sprintf(
      "%.2f (%.2f to %.2f)", mean_difference, ci_lower, ci_upper
    )
  ) |>
  select(outcome, participants, supine, standing, difference)
print(table_6_reproduced)

table_6_reported <- tribble(
  ~outcome,        ~participants,      ~supine,       ~standing,     ~difference,
  "passive_force", "All participants", "0.34 (0.11)", "0.52 (0.12)", "0.18 (0.16 to 0.20)",
  "active_force",  "All participants", "0.74 (0.36)", "0.88 (0.29)", "0.14 (0.08 to 0.19)"
)

## Table 7, eAddenda: by randomised group ----

table_7_unrounded <- analysed_outcomes |>
  filter(outcome %in% c("passive_force", "active_force")) |>
  group_by(outcome, randomised_group) |>
  summarise(
    number_of_women = n(),
    supine_mean = mean(supine),
    supine_sd = sd(supine),
    standing_mean = mean(standing),
    standing_sd = sd(standing),
    mean_difference = mean(difference),
    ci_lower = t.test(
      x = standing, y = supine, paired = TRUE, conf.level = 0.95
    )$conf.int[1],
    ci_upper = t.test(
      x = standing, y = supine, paired = TRUE, conf.level = 0.95
    )$conf.int[2],
    .groups = "drop"
  )
print(table_7_unrounded, width = Inf)

table_7_reproduced <- table_7_unrounded |>
  mutate(
    participants = randomised_group,
    supine = sprintf("%.2f (%.2f)", supine_mean, supine_sd),
    standing = sprintf("%.2f (%.2f)", standing_mean, standing_sd),
    difference = sprintf(
      "%.2f (%.2f to %.2f)", mean_difference, ci_lower, ci_upper
    )
  ) |>
  select(outcome, participants, supine, standing, difference)
print(table_7_reproduced)

table_7_reported <- tribble(
  ~outcome,        ~participants, ~supine,       ~standing,     ~difference,
  "passive_force", "Group 1",     "0.34 (0.11)", "0.51 (0.13)", "0.17 (0.13 to 0.21)",
  "passive_force", "Group 2",     "0.34 (0.10)", "0.52 (0.11)", "0.19 (0.16 to 0.22)",
  "active_force",  "Group 1",     "0.73 (0.31)", "0.89 (0.31)", "0.16 (0.09 to 0.23)",
  "active_force",  "Group 2",     "0.75 (0.42)", "0.87 (0.26)", "0.12 (0.02 to 0.21)"
)


# 11. TABLES 8 AND 9: ELECTROMYOGRAPHY -----------------------------------------

## Table 8, page 58: all participants ----
# Also reported in the Results text on page 57.

table_8_unrounded <- analysed_outcomes |>
  filter(outcome %in% c("resting_emg", "mvc_emg")) |>
  group_by(outcome) |>
  summarise(
    number_of_women = n(),
    supine_mean = mean(supine),
    supine_sd = sd(supine),
    standing_mean = mean(standing),
    standing_sd = sd(standing),
    mean_difference = mean(difference),
    ci_lower = t.test(
      x = standing, y = supine, paired = TRUE, conf.level = 0.95
    )$conf.int[1],
    ci_upper = t.test(
      x = standing, y = supine, paired = TRUE, conf.level = 0.95
    )$conf.int[2]
  )
print(table_8_unrounded, width = Inf)

# "%.1f" means: show this number with 1 decimal.
table_8_reproduced <- table_8_unrounded |>
  mutate(
    participants = "All participants",
    supine = sprintf("%.1f (%.1f)", supine_mean, supine_sd),
    standing = sprintf("%.1f (%.1f)", standing_mean, standing_sd),
    difference = sprintf(
      "%.1f (%.1f to %.1f)", mean_difference, ci_lower, ci_upper
    )
  ) |>
  select(outcome, participants, supine, standing, difference)
print(table_8_reproduced)

table_8_reported <- tribble(
  ~outcome,      ~participants,      ~supine,       ~standing,     ~difference,
  "resting_emg", "All participants", "6.2 (2.7)",   "9.8 (4.3)",   "3.6 (2.6 to 4.5)",
  "mvc_emg",     "All participants", "37.5 (19.9)", "28.8 (13.7)", "-8.7 (-12.5 to -4.8)"
)

## Table 9, eAddenda: by randomised group ----

table_9_unrounded <- analysed_outcomes |>
  filter(outcome %in% c("resting_emg", "mvc_emg")) |>
  group_by(outcome, randomised_group) |>
  summarise(
    number_of_women = n(),
    supine_mean = mean(supine),
    supine_sd = sd(supine),
    standing_mean = mean(standing),
    standing_sd = sd(standing),
    mean_difference = mean(difference),
    ci_lower = t.test(
      x = standing, y = supine, paired = TRUE, conf.level = 0.95
    )$conf.int[1],
    ci_upper = t.test(
      x = standing, y = supine, paired = TRUE, conf.level = 0.95
    )$conf.int[2],
    .groups = "drop"
  )
print(table_9_unrounded, width = Inf)

table_9_reproduced <- table_9_unrounded |>
  mutate(
    participants = randomised_group,
    supine = sprintf("%.1f (%.1f)", supine_mean, supine_sd),
    standing = sprintf("%.1f (%.1f)", standing_mean, standing_sd),
    difference = sprintf(
      "%.1f (%.1f to %.1f)", mean_difference, ci_lower, ci_upper
    )
  ) |>
  select(outcome, participants, supine, standing, difference)
print(table_9_reproduced)

table_9_reported <- tribble(
  ~outcome,      ~participants, ~supine,       ~standing,     ~difference,
  "resting_emg", "Group 1",     "5.8 (2.6)",   "10.4 (5.0)",  "4.6 (3.0 to 6.1)",
  "resting_emg", "Group 2",     "6.7 (2.8)",   "9.2 (3.5)",   "2.6 (1.4 to 3.7)",
  "mvc_emg",     "Group 1",     "35.1 (18.0)", "30.3 (15.6)", "-4.8 (-9.6 to -0.1)",
  "mvc_emg",     "Group 2",     "40.0 (21.6)", "27.3 (11.4)", "-12.6 (-18.6 to -6.6)"
)


# 12. CORRELATIONS -------------------------------------------------------------
# Page 57, Results text. The paper reports three correlations, each in standing
# and in supine:
#   - manometry:        resting pressure with MVC pressure
#   - dynamometry:      passive force with active force
#   - electromyography: resting EMG with MVC EMG
#
# The Methods (page 56) state that SPEARMAN correlations were used. We calculate
# both Spearman and Pearson, to see which one matches the printed results.

# Put the two scores that are correlated next to each other. For dynamometry,
# passive force is the resting score and active force the contraction score.
correlation_data <- analysed_outcomes |>
  filter(!outcome %in% c("oxford_scale", "endurance", "fast_contractions")) |>
  mutate(
    measurement_tool = case_when(
      outcome %in% c("resting_pressure", "mvc_pressure") ~ "manometry",
      outcome %in% c("passive_force", "active_force") ~ "dynamometry",
      outcome %in% c("resting_emg", "mvc_emg") ~ "electromyography"
    ),
    muscle_state = case_when(
      outcome %in% c("resting_pressure", "passive_force", "resting_emg") ~ "rest",
      outcome %in% c("mvc_pressure", "active_force", "mvc_emg") ~ "contraction"
    )
  ) |>
  pivot_longer(
    cols = c(supine, standing),
    names_to = "body_position",
    values_to = "score"
  ) |>
  select(
    participant_number, randomised_group, measurement_tool,
    body_position, muscle_state, score
  ) |>
  pivot_wider(names_from = muscle_state, values_from = score)

## All participants, page 57 ----

correlations_unrounded <- correlation_data |>
  group_by(measurement_tool, body_position) |>
  summarise(
    number_of_women = n(),
    spearman_correlation = cor(x = rest, y = contraction, method = "spearman"),
    pearson_correlation = cor(x = rest, y = contraction, method = "pearson"),
    # cor.test() gives a confidence interval for Pearson, but not for Spearman
    pearson_ci_lower = cor.test(
      x = rest, y = contraction, method = "pearson", conf.level = 0.95
    )$conf.int[1],
    pearson_ci_upper = cor.test(
      x = rest, y = contraction, method = "pearson", conf.level = 0.95
    )$conf.int[2],
    .groups = "drop"
  )
print(correlations_unrounded, width = Inf)

correlations_reproduced <- correlations_unrounded |>
  mutate(
    outcome = str_c(measurement_tool, ", ", body_position),
    participants = "All participants",
    spearman_r = sprintf("%.2f", spearman_correlation),
    pearson_r = sprintf("%.2f", pearson_correlation),
    pearson_ci = sprintf("%.2f to %.2f", pearson_ci_lower, pearson_ci_upper)
  ) |>
  select(outcome, participants, spearman_r, pearson_r, pearson_ci)
print(correlations_reproduced)

correlations_printed_values <- tribble(
  ~outcome,                     ~printed_r, ~printed_ci,
  "manometry, standing",        "0.48",     "0.30 to 0.62",
  "manometry, supine",          "0.08",     "-0.13 to 0.28",
  "dynamometry, standing",      "0.69",     "0.56 to 0.78",
  "dynamometry, supine",        "0.54",     "0.37 to 0.67",
  "electromyography, standing", "0.58",     "0.42 to 0.70",
  "electromyography, supine",   "0.32",     "0.12 to 0.49"
)

# The paper prints one r per correlation. We compare that same value with both
# our Spearman and our Pearson correlation.
correlations_reported <- correlations_printed_values |>
  mutate(
    participants = "All participants",
    spearman_r = printed_r,
    pearson_r = printed_r,
    pearson_ci = printed_ci
  ) |>
  select(outcome, participants, spearman_r, pearson_r, pearson_ci)

# The Pearson correlations match all six printed values. The Spearman correlations
# match only one. Two lower limits of the Pearson confidence intervals differ from
# the paper by 0.01 (dynamometry in supine and EMG in supine). We could not find
# one explanation for both.

## Strength of the correlations ----
# Page 56: high (0.80 to 1.00), moderate (0.60 to 0.80) or weak (below 0.59).
# Page 57 calls only dynamometry in standing moderate. With Spearman, two more
# correlations would be moderate.
correlation_strength <- correlations_unrounded |>
  mutate(
    spearman_strength = case_when(
      round(spearman_correlation, digits = 2) >= 0.80 ~ "high",
      round(spearman_correlation, digits = 2) >= 0.60 ~ "moderate",
      .default = "weak"
    ),
    pearson_strength = case_when(
      round(pearson_correlation, digits = 2) >= 0.80 ~ "high",
      round(pearson_correlation, digits = 2) >= 0.60 ~ "moderate",
      .default = "weak"
    )
  ) |>
  select(
    measurement_tool, body_position,
    spearman_correlation, spearman_strength,
    pearson_correlation, pearson_strength
  )
print(correlation_strength, width = Inf)

## By randomised group ("data not shown", page 57) ----
# The paper says that the correlations were not influenced by which position was
# tested first, but does not show the numbers. There is nothing to compare with.
correlations_by_group <- correlation_data |>
  group_by(measurement_tool, body_position, randomised_group) |>
  summarise(
    number_of_women = n(),
    spearman_correlation = cor(x = rest, y = contraction, method = "spearman"),
    pearson_correlation = cor(x = rest, y = contraction, method = "pearson"),
    .groups = "drop"
  )
print(correlations_by_group, n = Inf, width = Inf)


# 13. ABSTRACT -----------------------------------------------------------------
# Page 51. The abstract repeats mean differences from Tables 2, 6 and 8.

abstract_reproduced <- bind_rows(
  table_2_reproduced,
  table_6_reproduced,
  table_8_reproduced
) |>
  select(outcome, participants, difference)

# The abstract gives one result, 0.18 (0.16 to 0.20), for "the PFM active and the
# passive forces" together. We therefore compare it with both forces.
abstract_reported <- tribble(
  ~outcome,           ~participants,      ~difference,
  "mvc_pressure",     "All participants", "-7 (-10 to -4)",
  "resting_pressure", "All participants", "7 (5 to 10)",
  "passive_force",    "All participants", "0.18 (0.16 to 0.20)",
  "active_force",     "All participants", "0.18 (0.16 to 0.20)",
  "resting_emg",      "All participants", "3.6 (2.6 to 4.5)",
  "mvc_emg",          "All participants", "-8.7 (-12.5 to -4.8)"
)


# 14. COMPARE EVERY RESULT WITH THE PAPER --------------------------------------

# Put all reproduced results below each other, with one result per row.
# .id adds a column that shows where in the paper each result can be found.
all_reproduced_results <- bind_rows(
  "Sample size (p. 56)"               = sample_size_reproduced,
  "Figure 1 (p. 52), Results (p. 56)" = participant_numbers_reproduced,
  "Table 1 (p. 56)"                   = table_1_reproduced,
  "Table 2 (p. 56)"                   = table_2_reproduced,
  "Table 3 (eAddenda)"                = table_3_reproduced,
  "Table 4 (p. 57)"                   = table_4_reproduced,
  "Table 5 (eAddenda)"                = table_5_reproduced,
  "Table 6 (p. 58)"                   = table_6_reproduced,
  "Table 7 (eAddenda)"                = table_7_reproduced,
  "Table 8 (p. 58)"                   = table_8_reproduced,
  "Table 9 (eAddenda)"                = table_9_reproduced,
  "Correlations (p. 57)"              = correlations_reproduced,
  "Abstract (p. 51)"                  = abstract_reproduced,
  .id = "location_in_paper"
) |>
  pivot_longer(
    cols = !c(location_in_paper, outcome, participants),
    names_to = "statistic",
    values_to = "reproduced_value",
    values_drop_na = TRUE
  )

# Do the same for the results that are printed in the paper.
all_reported_results <- bind_rows(
  "Sample size (p. 56)"               = sample_size_reported,
  "Figure 1 (p. 52), Results (p. 56)" = participant_numbers_reported,
  "Table 1 (p. 56)"                   = table_1_reported,
  "Table 2 (p. 56)"                   = table_2_reported,
  "Table 3 (eAddenda)"                = table_3_reported,
  "Table 4 (p. 57)"                   = table_4_reported,
  "Table 5 (eAddenda)"                = table_5_reported,
  "Table 6 (p. 58)"                   = table_6_reported,
  "Table 7 (eAddenda)"                = table_7_reported,
  "Table 8 (p. 58)"                   = table_8_reported,
  "Table 9 (eAddenda)"                = table_9_reported,
  "Correlations (p. 57)"              = correlations_reported,
  "Abstract (p. 51)"                  = abstract_reported,
  .id = "location_in_paper"
) |>
  pivot_longer(
    cols = !c(location_in_paper, outcome, participants),
    names_to = "statistic",
    values_to = "reported_value",
    values_drop_na = TRUE
  )

# Put the reproduced and the reported value of each result next to each other.
comparison_with_paper <- inner_join(
  x = all_reproduced_results,
  y = all_reported_results,
  by = c("location_in_paper", "outcome", "participants", "statistic"),
  relationship = "one-to-one", # every result may occur only once
  unmatched = "error"          # stop if a result has no counterpart
) |>
  mutate(matches_paper = reproduced_value == reported_value)

# How many results match the paper, per table? One "result" is one table cell,
# for example "33 (9)" or "7 (5 to 10)". The Spearman correlations are listed
# separately, because the paper prints only one set of correlations.
comparison_summary <- comparison_with_paper |>
  mutate(
    location_in_paper = if_else(
      condition = statistic == "spearman_r",
      true = "Correlations (p. 57), if Spearman",
      false = location_in_paper
    ),
    location_in_paper = if_else(
      condition = statistic %in% c("pearson_r", "pearson_ci"),
      true = "Correlations (p. 57), if Pearson",
      false = location_in_paper
    )
  ) |>
  group_by(location_in_paper) |>
  summarise(
    number_of_results = n(),
    number_matching = sum(matches_paper),
    number_different = sum(!matches_paper)
  )
print(comparison_summary, n = Inf, width = Inf)

# Which results are different from the paper?
results_that_differ <- comparison_with_paper |>
  filter(!matches_paper)
print(results_that_differ, n = Inf, width = Inf)

# Save the full comparison and the figure.
dir.create(path = "reproduction_output", showWarnings = FALSE)

write_csv(
  x = comparison_with_paper,
  file = "reproduction_output/comparison_with_paper.csv"
)

ggsave(
  filename = "reproduction_output/figure_6_reproduced.png",
  plot = figure_6_reproduced,
  width = 9,
  height = 4,
  units = "in",
  dpi = 300
)

# Show the R version and package versions that were used.
sessionInfo()
