# 04_link_iat
#
# Scores the IAT from the raw MIND.set exports and adds the scores to the survey
# data (df from 03_create_variables). Follows the EqualStrength IAT pipeline
# (00_EqualStrength_IATscores.Rmd and 01_emas_add_IAT_scores.Rmd, Dec 2026).
#
#  1. Load the raw IAT files (one per IAT version and wave)
#  2. Link every IAT attempt to its survey project and survey entry (id)
#  3. Several attempts within one survey entry: keep the first complete IAT
#  4. Clean the IAT data (valid attempts, duplicated keypresses, trial latencies;
#     duration outliers flagged only)
#  5. D-scores (Greenwald et al., 2003, as described in Greenwald et al., 2022,
#     Appendix B; built-in error penalty)
#  6. Check each score against its survey entry (pretest, country, language,
#     IAT version = exp_group_iat) and keep the first valid IAT per respondent
#  7. Add the IAT variables to all rows of the survey entry (by id)
#
# No survey rows are removed. Entries without a valid score keep missing IAT
# values; iat_status says why.
#
# Needs in IAT_DIR: raw files results_<testId>*.csv (any subfolder),
#                   IDs_IAT.csv, TestId_table.csv

if (!requireNamespace("pacman", quietly = TRUE)) install.packages("pacman")
pacman::p_load(dplyr, tidyr, readr, purrr, stringr)


# Settings ----

IAT_DIR        <- "iat_data"   # raw IAT files and the two ID lists
PRETEST_BELOW  <- 6375         # project "emas": case numbers below this are pretest data
# Several IAT attempts within one survey entry:
# "first_valid" = keep the earliest complete IAT (first keypress)
# "valid"       = exclude entries with > 1 complete IAT
# "started"     = exclude entries with > 1 started attempt
DUPLICATE_RULE <- "first_valid"
RT_MODE        <- "sum"        # RTs are measured from the previous keypress -> sum per trial
DURATION_IQR   <- 3            # duration outliers (Q1/Q3 -/+ 3 * IQR per version): flag only
FLIP_SIGN      <- TRUE         # TRUE: positive D = preference for the majority group
TIMING_WINDOW_H <- c(-3, 24)   # survey start to first IAT keypress; outside: flag only

iat_vars <- c("iat_valid", "iat_status", "iat_D", "iat_D_practice", "iat_D_test",
              "iat_version", "iat_target_group", "iat_stimulus_gender",
              "iat_gendered_labels", "iat_block_order", "iat_device",
              "iat_duration_seconds", "iat_duration_outlier", "iat_timing_flag")
old_iat_vars <- c("D_Score", "D1", "D2", "test_wave", "counterBalancingGroup",
                  "testDurationInSeconds")


# Helpers ----

# Case numbers as text without scientific notation
to_id <- function(x) {
  if (is.numeric(x)) return(ifelse(is.na(x), NA_character_, sprintf("%.0f", x)))
  x <- trimws(as.character(x))
  sci <- !is.na(x) & grepl("^[0-9.]+e\\+?[0-9]+$", x, ignore.case = TRUE)
  x[sci] <- sprintf("%.0f", as.numeric(x[sci]))
  x
}

# "data_emas-cz_2025-06-11_17-23" -> "emas-cz"
to_project <- function(x) {
  x <- trimws(tolower(x))
  ifelse(grepl("^data_emas", x), sub("^data_(emas[^_]*)_.*$", "\\1", x), NA_character_)
}

# MIND.set writes "true"/"false"; NA counts as FALSE
is_true <- function(x) toupper(trimws(as.character(x))) %in% "TRUE"

# Time stamps as clock time (IAT and survey times are compared as local times).
# A "GMT+2" or "Z" suffix is dropped; mixed formats are parsed element by element.
parse_time <- function(x) {
  if (inherits(x, "POSIXt")) x <- format(x, "%Y-%m-%d %H:%M:%S")
  x <- trimws(sub("T", " ", as.character(x)))
  x <- trimws(sub("\\s*(GMT.*|Z)$", "", x))
  formats <- c("%Y-%m-%d %H:%M:%OS", "%Y-%m-%d %H:%M",
               "%d/%m/%Y %H:%M:%OS", "%d/%m/%Y %H:%M", "%d.%m.%Y %H:%M",
               "%d/%m/%Y")                       # date only: must stay last
  out <- as.POSIXct(rep(NA_real_, length(x)), origin = "1970-01-01", tz = "UTC")
  for (f in formats) {
    miss <- is.na(out) & !is.na(x) & x != ""
    if (!any(miss)) break
    out[miss] <- as.POSIXct(x[miss], format = f, tz = "UTC")
  }
  out
}

# Exclusion flow; survey entries counted by id where linked, else project + case
iat_flow <- tibble(step = character(), reason = character(),
                   attempts = integer(), entries = integer())
add_flow <- function(flow, step, d, reason = NA_character_) {
  key <- if ("id" %in% names(d)) ifelse(is.na(d$id), paste(d$project, d$surveyProbandId), d$id)
         else paste(d$project, d$surveyProbandId)
  bind_rows(flow, tibble(step = step, reason = reason,
                         attempts = n_distinct(d$probandId),
                         entries = n_distinct(key)))
}

# Country codes in the IAT names -> survey project and df$country labels
country_project <- c(BE = "emas-be", SW = "emas-ch", CZ = "emas-cz", GE = "emas-de",
                     ES = "emas-es", HU = "emas-hu", IE = "emas-ie", NL = "emas-nl",
                     UK = "emas-uk", US = "emas-us")
country_label   <- c(BE = "Belgium", CZ = "Czechia", GE = "Germany", DE = "Germany",
                     HU = "Hungary", IE = "Ireland", NL = "Netherlands", ES = "Spain",
                     SW = "Switzerland", CH = "Switzerland", UK = "UK", GB = "UK", US = "US")
# Survey language (df$language) -> language code in the IAT names
language_code   <- c(Czech = "cz", German = "ge", "Swiss-German" = "ge", Hungarian = "hu",
                     French = "fr", English = "en", Dutch = "du", Spanish = "es")


# 1. Load raw IAT data ----
# Wave 1 = general survey project (emas), wave 2 = country projects (from 7 May 2025)
# and emas-us. US versions have one testId (wave 2 column).

ids <- read_delim(file.path(IAT_DIR, "IDs_IAT.csv"), delim = ";",
                  col_types = cols(.default = col_character()), show_col_types = FALSE)
names(ids)[1:3] <- c("Test", "testId_w1", "testId_w2")
ids_long <- bind_rows(transmute(ids, Test, testId = testId_w1),
                      transmute(ids, Test, testId = testId_w2)) %>%
  filter(!is.na(testId), testId != "")

# createdAt = time stamp of each keypress (first keypress = actual IAT start)
iat_cols <- c("probandId", "surveyProbandId", "finished", "aborted", "status",
              "startedTestAt", "createdAt", "counterBalancingGroup", "testDurationInSeconds",
              "blockIndex", "trialIndex", "trialId", "reactionTime", "actionResultName",
              "deviceType")

all_csv <- list.files(IAT_DIR, pattern = "\\.csv$", recursive = TRUE,
                      full.names = TRUE, ignore.case = TRUE)

find_file <- function(id) {
  hit <- all_csv[grepl(id, basename(all_csv), fixed = TRUE)]
  if (length(hit) > 1 && any(grepl("^results_", basename(hit))))
    hit <- hit[grepl("^results_", basename(hit))]
  if (length(hit) > 1) warning("Several files for testId ", id, ", using ", hit[1])
  if (length(hit) == 0) NA_character_ else hit[1]
}

raw_files <- ids_long %>%
  mutate(file  = vapply(testId, find_file, character(1)),
         found = !is.na(file))

cat("Raw IAT files found:", sum(raw_files$found), "of", nrow(raw_files), "\n")
if (!any(raw_files$found)) stop("No raw IAT files found in ", normalizePath(IAT_DIR))
cat("Missing files (expected: BE_du_af_fe wave 2, not fielded):\n")
print(filter(raw_files, !found) %>% select(Test, testId))

# Read one file; separator detected from the first line; empty files skipped
read_iat <- function(file, testId) {
  first <- readLines(file, n = 1, warn = FALSE)
  if (length(first) == 0 || !nzchar(trimws(first))) {
    message("Empty file skipped: ", basename(file))
    return(NULL)
  }
  delim <- if (str_count(first, ";") > str_count(first, ",")) ";" else ","
  d <- read_delim(file, delim = delim, col_types = cols(.default = col_character()),
                  col_select = any_of(iat_cols), show_col_types = FALSE, progress = FALSE)
  for (col in setdiff(iat_cols, names(d))) d[[col]] <- NA_character_
  mutate(d, testId = testId)
}

iat_raw <- raw_files %>%
  filter(found) %>%
  split(.$Test) %>%
  lapply(function(f) bind_rows(map2(f$file, f$testId, read_iat)))
iat_raw <- Filter(function(d) !is.null(d) && nrow(d) > 0, iat_raw)

key_cols <- c("probandId", "surveyProbandId", "blockIndex", "reactionTime", "createdAt")
key_missing <- key_cols[sapply(key_cols, function(col)
  all(sapply(iat_raw, function(d) all(is.na(d[[col]])))))]
if (length(key_missing) > 0)
  stop("Key columns missing in the raw IAT files: ", paste(key_missing, collapse = ", "))


# 2. Link IAT attempts to survey entries ----
# Case numbers restart in every survey project, so the project comes from the testId.
# Wave 1 attempts that ran after the first country project started are assigned to
# the project (emas or the country project) in which their case number exists and a
# part of that survey entry started shortly before the IAT (max. 24 h, 3 h tolerance).

# Survey rows (base and factorial): each row has its own case number; rows of one
# survey entry share the id
survey_rows <- df %>%
  transmute(project, case = to_id(case), id, panel_id, questionnaire_type,
            t_row = parse_time(starttime))

dup_case <- survey_rows %>% count(project, case) %>% filter(n > 1)
cat("\nSurvey case numbers used for more than one row:", nrow(dup_case), "(should be 0)\n")
survey_rows <- anti_join(survey_rows, dup_case, by = c("project", "case"))

SWITCH <- min(survey_rows$t_row[survey_rows$project != "emas"], na.rm = TRUE)
cat("First survey start in a country project:", format(SWITCH), "\n")

test_map <- read_delim(file.path(IAT_DIR, "TestId_table.csv"), delim = ";",
                       col_types = cols(.default = col_character()), show_col_types = FALSE) %>%
  select(testId, test_wave, survey_version) %>%
  left_join(ids_long, by = "testId") %>%
  mutate(project_table = to_project(survey_version),
         project_rule  = if_else(test_wave == "1", "emas",
                                 unname(country_project[sub("_.*", "", Test)])),
         project       = coalesce(project_table, project_rule))

mismatch <- filter(test_map, !is.na(project_table), !is.na(project_rule),
                   project_table != project_rule)
if (nrow(mismatch) > 0) {
  print(mismatch)
  stop("TestId_table.csv does not match the wave/country rule for the testIds above.")
}
test_map <- select(test_map, testId, test_wave, project)
stopifnot(!any(duplicated(test_map$testId)))

# One row per attempt (probandId)
attempts <- imap_dfr(iat_raw, function(d, test_name) {
  d %>%
    transmute(probandId, testId, surveyProbandId = to_id(surveyProbandId),
              valid = is_true(finished) & !is_true(aborted) & status %in% "LIVE",
              startedTestAt, deviceType) %>%
    group_by(probandId) %>%
    summarise(Test = test_name,
              n_testId = n_distinct(testId),
              n_case   = n_distinct(surveyProbandId),
              across(c(testId, surveyProbandId, valid, startedTestAt, deviceType), dplyr::first),
              .groups = "drop")
}) %>%
  left_join(test_map, by = "testId")
stopifnot(!any(duplicated(attempts$probandId)))

ambiguous <- attempts$n_testId > 1 | attempts$n_case > 1
cat("Attempts removed because of > 1 testId or > 1 case number:", sum(ambiguous), "\n")
attempts <- attempts[!ambiguous, ] %>% filter(!is.na(project))

# First keypress per attempt (startedTestAt is shifted by hours for a few attempts)
key_times <- map_dfr(iat_raw, function(d) {
  d %>%
    mutate(t_key = parse_time(createdAt)) %>%
    group_by(probandId) %>%
    summarise(t_first_key = if (all(is.na(t_key))) as.POSIXct(NA, tz = "UTC")
                            else min(t_key, na.rm = TRUE),
              .groups = "drop")
})
attempts <- left_join(attempts, key_times, by = "probandId")
cat("Attempts without keypress time:", sum(is.na(attempts$t_first_key)), "\n")

# Hours between the IAT and the latest part of the survey entry started before it
entry_fit <- function(a) {
  a %>%
    inner_join(select(survey_rows, project, case, id), by = c("project", "case")) %>%
    inner_join(select(survey_rows, project, id, t_row), by = c("project", "id"),
               relationship = "many-to-many") %>%
    filter(!is.na(t_row), t_row <= t_iat + 3 * 3600) %>%
    group_by(probandId) %>%
    summarise(h = suppressWarnings(min(as.numeric(difftime(t_iat, t_row, units = "hours")),
                                       na.rm = TRUE)), .groups = "drop") %>%
    mutate(h = if_else(is.finite(h), h, NA_real_))
}

overlap <- attempts %>%
  filter(project == "emas", !is.na(surveyProbandId), !is.na(t_first_key), t_first_key >= SWITCH) %>%
  transmute(probandId, Test, case = surveyProbandId, t_iat = t_first_key,
            country_proj = unname(country_project[sub("_.*", "", Test)]))

project_decision <- overlap %>%
  left_join(rename(entry_fit(transmute(overlap, probandId, project = "emas", case, t_iat)),
                   h_emas = h), by = "probandId") %>%
  left_join(rename(entry_fit(transmute(overlap, probandId, project = country_proj, case, t_iat)),
                   h_ctry = h), by = "probandId") %>%
  mutate(ok_emas = !is.na(h_emas) & h_emas <= 24,
         ok_ctry = !is.na(h_ctry) & h_ctry <= 24,
         new_project = case_when(ok_ctry & !ok_emas                 ~ country_proj,
                                 ok_ctry & ok_emas & h_ctry < h_emas ~ country_proj,
                                 TRUE                                ~ "emas"),
         decision = case_when(ok_ctry & ok_emas ~ "both fit (closer one used)",
                              ok_ctry           ~ "country project",
                              ok_emas           ~ "emas",
                              TRUE              ~ "neither fits (stays emas)"))
cat("\nWave 1 attempts after the switch - project decision:\n")
print(count(project_decision, decision))

attempts <- attempts %>%
  left_join(select(project_decision, probandId, new_project), by = "probandId") %>%
  mutate(reassigned = !is.na(new_project) & new_project != project,
         project    = coalesce(new_project, project)) %>%
  select(-new_project)
cat("Attempts reassigned from emas to a country project:", sum(attempts$reassigned), "\n")

# Survey entry (id) of each attempt, via the row of its case number
attempts <- attempts %>%
  left_join(select(survey_rows, project, case, id, case_type = questionnaire_type),
            by = c("project", "surveyProbandId" = "case"))
cat("Case number of the attempt belongs to (questionnaire type):\n")
print(table(case_type = attempts$case_type, useNA = "ifany"))

iat_flow <- add_flow(iat_flow, "Raw IAT attempts", attempts, "Start")
attempts <- filter(attempts, !is.na(surveyProbandId))
iat_flow <- add_flow(iat_flow, "With survey case number", attempts, "No survey case number")
attempts <- filter(attempts, !(project == "emas" &
                                 suppressWarnings(as.numeric(surveyProbandId)) < PRETEST_BELOW))
iat_flow <- add_flow(iat_flow, paste0("No pretest cases (emas, case < ", PRETEST_BELOW, ")"),
                     attempts, "Consortium pretest cases")
attempts <- filter(attempts, !is.na(id))
iat_flow <- add_flow(iat_flow, "Case number found in the survey data", attempts,
                     "Survey case not in the survey data")


# 3. Several attempts within one survey entry ----
# MIND.set assigns a new probandId every time the IAT is started.

per_entry <- attempts %>%
  group_by(id) %>%
  summarise(n_started = n_distinct(probandId),
            n_valid   = n_distinct(probandId[valid]), .groups = "drop")
cat("\nSurvey entries with > 1 started attempt:", sum(per_entry$n_started > 1),
    "| with > 1 complete attempt:", sum(per_entry$n_valid > 1), "\n")

if (DUPLICATE_RULE == "first_valid") {
  keep_first <- attempts %>%
    filter(valid) %>%
    arrange(id, t_first_key, startedTestAt) %>%
    distinct(id, .keep_all = TRUE)
  later_runs <- filter(attempts, valid, !probandId %in% keep_first$probandId)
  cat("Later complete IAT runs dropped (first complete run kept):", nrow(later_runs), "\n")
  attempts <- filter(attempts, !probandId %in% later_runs$probandId)
} else {
  excluded_dup <- per_entry %>%
    filter(if (DUPLICATE_RULE == "started") n_started > 1 else n_valid > 1)
  attempts <- filter(attempts, !id %in% excluded_dup$id)
}
iat_flow <- add_flow(iat_flow, paste0("One IAT per survey entry (rule: ", DUPLICATE_RULE, ")"),
                     attempts, "More than one complete IAT within one survey entry")


# 4. IAT cleaning ----

attempts <- filter(attempts, valid)
iat_flow <- add_flow(iat_flow, "Finished, live, not aborted", attempts,
                     "IAT not finished, aborted, or not a live run")

trials <- imap_dfr(iat_raw, function(d, test_name) {
  d %>%
    filter(probandId %in% attempts$probandId) %>%
    transmute(probandId, Test = test_name, counterBalancingGroup,
              blockIndex = as.numeric(blockIndex), trialIndex = as.numeric(trialIndex),
              trialId, reactionTime = as.numeric(reactionTime), actionResultName,
              testDurationInSeconds = as.numeric(testDurationInSeconds))
})
rm(iat_raw); invisible(gc())

# Duplicated keypress records: identical reaction time within a trial (rule kept
# for consistency with the published results)
n_before <- nrow(trials)
trials <- trials %>%
  group_by(probandId, trialId) %>%
  filter(!duplicated(reactionTime)) %>%
  ungroup()
cat("\nDuplicated keypress records removed:", n_before - nrow(trials), "\n")

# One latency per trial: time until the correct response (built-in error penalty)
trial_lat <- trials %>%
  group_by(probandId, Test, counterBalancingGroup, blockIndex, trialIndex) %>%
  summarise(latency = if (RT_MODE == "sum") sum(reactionTime, na.rm = TRUE)
                      else max(reactionTime, na.rm = TRUE),
            testDurationInSeconds = dplyr::first(testDurationInSeconds),
            .groups = "drop")
rm(trials); invisible(gc())

iat_meta <- trial_lat %>% distinct(probandId, counterBalancingGroup, testDurationInSeconds)
stopifnot(!any(duplicated(iat_meta$probandId)))
print(table(counterBalancingGroup = iat_meta$counterBalancingGroup, useNA = "ifany"))
stopifnot(all(iat_meta$counterBalancingGroup %in% c("GroupA", "GroupB")))

# Duration outliers per IAT version: flagged only (not preregistered)
duration_flag <- iat_meta %>%
  left_join(distinct(trial_lat, probandId, Test), by = "probandId") %>%
  group_by(Test) %>%
  mutate(q1 = quantile(testDurationInSeconds, .25, na.rm = TRUE),
         q3 = quantile(testDurationInSeconds, .75, na.rm = TRUE),
         duration_outlier = case_when(
           is.na(testDurationInSeconds)                          ~ NA_integer_,
           testDurationInSeconds < q1 - DURATION_IQR * (q3 - q1) ~ 1L,   # too short
           testDurationInSeconds > q3 + DURATION_IQR * (q3 - q1) ~ 2L,   # too long
           TRUE                                                  ~ 0L)) %>%
  ungroup() %>%
  select(probandId, duration_outlier)
print(table(duration_outlier = duration_flag$duration_outlier, useNA = "ifany"))


# 5. D-scores ----
# Trials > 10,000 ms removed; participants with > 10% of trials < 300 ms or a missing
# combined block excluded; inclusive SD per participant and block pair (3/6, 4/7).
# GroupA: A = blocks 3/4, B = 6/7. GroupB: the reverse.

greenwald_D <- function(d, blocks) {
  d <- d %>%
    filter(blockIndex %in% blocks, !is.na(latency), latency >= 0, latency <= 10000) %>%
    mutate(pos  = c("A1", "A2", "B1", "B2")[match(blockIndex, blocks)],
           pair = if_else(pos %in% c("A1", "B1"), "1", "2"))

  fast <- d %>%
    group_by(probandId) %>%
    summarise(p_fast = mean(latency < 300), n_blocks = n_distinct(pos), .groups = "drop")

  means <- d %>%
    group_by(probandId, pos) %>% summarise(M = mean(latency), .groups = "drop") %>%
    pivot_wider(names_from = pos, values_from = M, names_prefix = "M_")

  sds <- d %>%
    group_by(probandId, pair) %>% summarise(SD = sd(latency), .groups = "drop") %>%
    pivot_wider(names_from = pair, values_from = SD, names_prefix = "SD")

  out <- fast %>% left_join(means, by = "probandId") %>% left_join(sds, by = "probandId")
  for (col in c("M_A1", "M_A2", "M_B1", "M_B2", "SD1", "SD2"))
    if (!col %in% names(out)) out[[col]] <- NA_real_

  out %>%
    mutate(D1 = (M_B1 - M_A1) / SD1,
           D2 = (M_B2 - M_A2) / SD2,
           D_Score = (D1 + D2) / 2,
           SUBEXCL = case_when(n_blocks < 4        ~ 2L,   # missing block
                               p_fast > 0.10       ~ 1L,   # > 10% fast trials
                               !is.finite(D_Score) ~ 3L,   # SD missing or 0
                               TRUE                ~ 0L))
}

dscores <- bind_rows(
  greenwald_D(filter(trial_lat, counterBalancingGroup == "GroupA"), c(3, 4, 6, 7)),
  greenwald_D(filter(trial_lat, counterBalancingGroup == "GroupB"), c(6, 7, 3, 4)))

cat("\nD-score exclusions (1 = > 10% fast, 2 = missing block, 3 = not computable):\n")
print(table(SUBEXCL = dscores$SUBEXCL))

dscores <- dscores %>%
  filter(SUBEXCL == 0) %>%
  mutate(across(c(D1, D2, D_Score), ~ if (FLIP_SIGN) .x * -1 else .x))
print(summary(dscores$D_Score))
r_split <- cor(dscores$D1, dscores$D2)
cat("Split-half r:", round(r_split, 2), "| Spearman-Brown:", round(2 * r_split / (1 + r_split), 2), "\n")

attempts <- filter(attempts, probandId %in% dscores$probandId)
iat_flow <- add_flow(iat_flow, "Valid D-score", attempts,
                     "No valid D-score (> 10% fast trials, missing block, or no scorable trials)")

iat_scores <- attempts %>%
  select(probandId, project, iat_case = surveyProbandId, id, Test, t_first_key, deviceType) %>%
  inner_join(select(dscores, probandId, D1, D2, D_Score), by = "probandId") %>%
  left_join(iat_meta, by = "probandId") %>%
  left_join(duration_flag, by = "probandId")

rm(trial_lat, dscores, iat_meta, duration_flag, key_times); invisible(gc())


# 6. Checks against the survey entry ----
# Status: 1 valid; 3 IAT version != exp_group_iat; 4 country mismatch;
# 5 later IAT of a respondent with an earlier valid IAT; 6 pretest case;
# 7 language mismatch. Entries without a scored IAT get 2.

base_key <- df %>%
  filter(questionnaire_type == "base") %>%
  transmute(id, panel_id, case = to_id(case), country, language,
            exp_group_iat = suppressWarnings(as.numeric(exp_group_iat)),
            t_survey = parse_time(starttime))
stopifnot(!any(duplicated(base_key$id)))

# Version name: <country>_<language>_<target group>_<stimulus gender>[_gendered]
version_tok <- strsplit(sub("_gendered$", "", iat_scores$Test), "_", fixed = TRUE)
tok <- function(k) vapply(version_tok, function(x) if (length(x) >= k) x[k] else NA_character_, "")

lk <- iat_scores %>%
  mutate(gendered    = as.integer(grepl("_gendered$", Test)),
         country_tok = tok(1), lang_tok = tolower(tok(2)),
         target = unname(c(mu = 1L, af = 2L, ro = 3L)[tolower(tok(3))]),
         stim   = unname(c(mx = 1L, ml = 2L, fe = 3L)[tolower(tok(4))]),
         group_expected = (target - 1L) * 3L + stim,          # = exp_group_iat code
         country_iat    = unname(country_label[toupper(country_tok)])) %>%
  inner_join(base_key, by = "id") %>%
  mutate(lang_expected = unname(language_code[language]),
         hours       = as.numeric(difftime(t_first_key, t_survey, units = "hours")),
         pretest     = project == "emas" & suppressWarnings(as.numeric(case)) < PRETEST_BELOW,
         country_ok  = is.na(country_iat) | coalesce(country_iat == country, FALSE),
         language_ok = is.na(lang_expected) | coalesce(lang_tok == lang_expected, FALSE),
         group_ok    = coalesce(group_expected == exp_group_iat, FALSE),
         timing_flag = as.integer(!is.na(hours) & (hours < TIMING_WINDOW_H[1] |
                                                     hours > TIMING_WINDOW_H[2])),
         status = case_when(pretest      ~ 6L,
                            !country_ok  ~ 4L,
                            !language_ok ~ 7L,
                            !group_ok    ~ 3L,
                            TRUE         ~ 1L))

cat("\nSurvey language x IAT language code:\n")
print(table(survey = lk$language, iat = lk$lang_tok, useNA = "ifany"))

# First valid IAT per respondent (panel_id; entries without panel_id count alone)
lk <- lk %>%
  mutate(resp_key = if_else(is.na(panel_id), paste0("id_", id), paste0("p_", panel_id)),
         ord_time = coalesce(t_first_key, t_survey)) %>%
  group_by(resp_key) %>%
  mutate(rank_valid = if_else(status == 1L,
                              rank(if_else(status == 1L, as.numeric(ord_time), Inf),
                                   ties.method = "first"), NA_integer_)) %>%
  ungroup() %>%
  mutate(status = if_else(status == 1L & rank_valid > 1L, 5L, status))

iat_link_flow <- tibble(
  step = c("IAT scores linked to a survey entry", "Not a pretest case",
           "IAT country = survey country", "IAT language = survey language",
           "IAT version = survey group (exp_group_iat)", "First valid IAT of the respondent"),
  scores = c(nrow(lk), sum(lk$status != 6), sum(!lk$status %in% c(6, 4)),
             sum(!lk$status %in% c(6, 4, 7)), sum(lk$status %in% c(1, 5)), sum(lk$status == 1)))
iat_link_flow$removed <- c(NA, -diff(iat_link_flow$scores))

cat("\n--- IAT exclusion flow (scoring) ---\n")
print(iat_flow, n = Inf, width = Inf)
cat("\n--- IAT linkage checks ---\n")
print(iat_link_flow)
cat("IAT started outside", TIMING_WINDOW_H[1], "to", TIMING_WINDOW_H[2],
    "h after survey start (flagged only):", sum(lk$timing_flag[lk$status == 1L]), "\n")


# 7. Add IAT variables to all rows of the survey entry ----

valid <- filter(lk, status == 1L)
stopifnot(!any(duplicated(valid$id)), !any(duplicated(valid$resp_key)))

excl <- lk %>% filter(status != 1L) %>% arrange(id, status) %>%
  distinct(id, .keep_all = TRUE) %>% select(id, status_excl = status)

iat_entry <- base_key %>%
  select(id) %>%
  left_join(valid %>% transmute(id,
              iat_D = D_Score, iat_D_practice = D1, iat_D_test = D2,
              iat_version = Test, iat_target_group = target,
              iat_stimulus_gender = stim, iat_gendered_labels = gendered,
              iat_block_order = counterBalancingGroup, iat_device = deviceType,
              iat_duration_seconds = testDurationInSeconds,
              iat_duration_outlier = duration_outlier, iat_timing_flag = timing_flag),
            by = "id") %>%
  left_join(excl, by = "id") %>%
  mutate(iat_valid  = as.integer(!is.na(iat_D)),
         iat_status = case_when(iat_valid == 1L     ~ 1L,
                                !is.na(status_excl) ~ status_excl,
                                TRUE                ~ 2L)) %>%
  select(id, all_of(iat_vars))

n_rows <- nrow(df)
df <- df %>%
  select(-any_of(c(iat_vars, old_iat_vars))) %>%
  left_join(iat_entry, by = "id")
stopifnot(nrow(df) == n_rows)

iat_status_labels <- c(
  "1" = "valid IAT score",
  "2" = "no valid IAT score (IAT not reached, not finished or excluded in the IAT cleaning)",
  "3" = "excluded: IAT version does not match the group assigned in the survey",
  "4" = "excluded: IAT country does not match the survey country",
  "5" = "excluded: later IAT of a respondent with an earlier valid IAT",
  "6" = "excluded: pretest case",
  "7" = "excluded: IAT language does not match the survey language")
print(count(iat_entry, iat_status, label = iat_status_labels[as.character(iat_status)]))

write_csv(iat_flow,      file.path(IAT_DIR, "iat_exclusion_flow.csv"))
write_csv(iat_link_flow, file.path(IAT_DIR, "iat_link_flow.csv"))

rm(ids, ids_long, raw_files, all_csv, survey_rows, dup_case, test_map, mismatch,
   attempts, ambiguous, overlap, project_decision, per_entry, iat_scores, base_key,
   version_tok, lk, valid, excl, iat_entry, n_before, n_rows, r_split, key_cols,
   key_missing, SWITCH)
suppressWarnings(rm(keep_first, later_runs, excluded_dup))
