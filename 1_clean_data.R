# Set-up #####

# Load packages
library(tidyverse)
library(languageEntropy)

# Not in
`%notin%` <- Negate(`%in%`)

# Load datasets
dat <- read.csv("prep_data_output/task_data.csv")
quick_dat <- read.csv("prep_data_output/quicksin_data.csv")
lhq_dat <- read.csv("prep_data_output/lhq_data.csv")

# Clean LexTALE data #####

# Filter for LexTALE task rows and subset columns 
lex_dat <- dat %>% 
  dplyr::filter(display == "main" & 
                  Screen.Name == "item") %>%
  select(id, group, item, targetresponse, type, 
         ANSWER, Response, Correct, Reaction.Time) %>%
  replace_na(list(Correct = 0)) %>%
  mutate(acc = if_else(ANSWER == Response, 1, 0),
         acc_check = Correct == acc)

# Check that accuracy was coded correctly
nrow(lex_dat %>% dplyr::filter(acc_check == FALSE)) == 0

# Check number of trials per participant (all should have 63)
View(lex_dat %>% group_by(id) %>% dplyr::summarise(count = n()) %>% arrange(count))

# Filter and score
lex_dat_clean <- lex_dat %>%
  dplyr::filter(type != "filler") %>%
  group_by(id, group, type) %>%
  summarise(n = sum(acc), .groups = "keep") %>%
  ungroup() %>%
  pivot_wider(id_cols = c(id, group), names_from = type, values_from = n) %>%
  mutate(lextale_score = (word/0.4 + non/0.2)/2) %>%
  rename(lextale_real = word,
         lextale_pseudo = non)

# Pull poorly performing participants
lex_dat_drop <- lex_dat_clean %>% 
  dplyr::filter(lextale_score < 60) %>% 
  pull(id)

# Select columns
lex_dat_clean <- lex_dat_clean %>% select(id, group, lextale_score)

# Clean up
rm(lex_dat)

# Clean CONOCO task data #####

# Filter for CONOCO task rows, subset columns, and check coding
conoco_dat <- dat %>% 
  dplyr::filter(display == "Trial" &
                  Screen.Name == "response") %>%
  select(id, group, Trial.Number,
         Spreadsheet.Name, LeftResponseText, RightResponseText, 
         Semantics, VowelDurPer, Step, Zone.Name, 
         Response, Reaction.Time, fname) %>%
  mutate(side = case_when(
    Response == LeftResponseText ~ "LeftKey",
    Response == RightResponseText ~ "RightKey",
    Zone.Name == "TimeOut" ~ "TimeOut",
    TRUE ~ NA_character_
  ),
  side_check = side == Zone.Name,
  step_adj = Step - 2,
  Trial.Number = as.integer(Trial.Number) - 4)

# Check that response always corresponded to left/right options
nrow(conoco_dat %>% dplyr::filter(is.na(side))) == 0

# Check that response laterality was coded correctly
nrow(conoco_dat %>% dplyr::filter(side_check == FALSE)) == 0

# Check that practice items are the only ones with NA values for semantics
setdiff(conoco_dat %>% dplyr::filter(is.na(Semantics)) %>% pull(LeftResponseText), 
        c("kid", "snag", "snack", "kit"))

# Double check that practice items are the only ones with NA values for semantics
setdiff(c("kid", "snag", "snack", "kit"),
        conoco_dat %>% dplyr::filter(is.na(Semantics)) %>% pull(LeftResponseText))

# Filter out practice rows and code bias + response
conoco_dat <- conoco_dat %>%
  dplyr::filter(!is.na(Semantics)) %>%
  mutate(semantic_bias = case_when(
           Spreadsheet.Name == "leftvoiced" & Semantics == LeftResponseText ~ "voiced",
           Spreadsheet.Name == "rightvoiced" & Semantics == RightResponseText ~ "voiced",
           Spreadsheet.Name == "leftvoiced" & Semantics == RightResponseText ~ "voiceless",
           Spreadsheet.Name == "rightvoiced" & Semantics == LeftResponseText ~ "voiceless",
           TRUE ~ NA_character_
         ),
         response_voicing = case_when(
           Spreadsheet.Name == "leftvoiced" & Response == LeftResponseText ~ "voiced",
           Spreadsheet.Name == "rightvoiced" & Response == RightResponseText ~ "voiced",
           Spreadsheet.Name == "leftvoiced" & Response == RightResponseText ~ "voiceless",
           Spreadsheet.Name == "rightvoiced" & Response == LeftResponseText ~ "voiceless",
           Zone.Name == "TimeOut" ~ "no response",
           TRUE ~ NA_character_
         ),
         response_voicing_code = case_when(
           response_voicing == "voiced" ~ 1, 
           response_voicing == "voiceless" ~ 0,
           TRUE ~ NA_integer_),
         pair = str_extract(fname, "(?<=_)[^_]+(?=_)"))

# Check that there were no issues with coding bias
nrow(conoco_dat %>% dplyr::filter(is.na(semantic_bias))) == 0

# Check that there were no issues with coding response
nrow(conoco_dat %>% dplyr::filter(is.na(response_voicing))) == 0

# Check number of trials per participant (all should have 174)
View(conoco_dat %>% group_by(id) %>% dplyr::summarise(count = n()) %>% arrange(count))

# Drop rows without responses and organize columns
conoco_dat_clean <- conoco_dat %>%
  dplyr::filter(!is.na(response_voicing_code)) %>%
  select(id, group, pair, step_adj, semantic_bias, response_voicing, response_voicing_code,
         Trial.Number) %>%
  rename(trial = Trial.Number)

# Check number of responses per participant
View(conoco_dat_clean %>% group_by(id) %>% dplyr::summarise(count = n()) %>% arrange(count))

# Clean up
rm(conoco_dat)

# Clean bee-pea VAS task data #####

# Filter for bee-pea VAS task rows and subset columns
bp_dat <- dat %>% 
  dplyr::filter(display == "vas_bee_task" & 
                  Screen.Name == "response") %>%
  select(id, group, continuum, step, Response,
         Trial.Number, Spreadsheet.Row, Reaction.Time, audio) %>%
  mutate(trial = as.integer(Trial.Number))

# Look at response options
unique(bp_dat$Response)

# Make "timeout" be NA
bp_dat <- bp_dat %>%
  mutate(label = if_else(Response == "timeout", NA_character_, Response)) %>%
  drop_na()

# Check number of trials per participant (70 max)
View(bp_dat %>% group_by(id) %>% dplyr::summarise(count = n()) %>% arrange(count))

# Keep necessary columns only
bp_dat_clean <- bp_dat %>%
  select(id, group, continuum, step, label, trial)

# Clean up
rm(bp_dat)

# Clean face-vase VAS task data #####

# Filter for face-vase VAS task rows and subset columns
fv_dat <- dat %>% 
  dplyr::filter(display == "vas_face_task" & 
                  Screen.Name == "response") %>%
  select(id, group, continuum, step, Response,
         Trial.Number, Spreadsheet.Row, Reaction.Time, audio) %>%
  mutate(trial = as.integer(Trial.Number))

# Look at response options
unique(fv_dat$Response)

# Make "timeout" be NA
fv_dat <- fv_dat %>%
  mutate(label = if_else(Response == "timeout", NA_character_, Response)) %>%
  drop_na()

# Check number of trials per participant (70 max)
View(fv_dat %>% group_by(id) %>% dplyr::summarise(count = n()) %>% arrange(count))

# Keep necessary columns only
fv_dat_clean <- fv_dat %>%
  select(id, group, continuum, step, label, trial)

# Clean up
rm(fv_dat)

# Clean QuickSIN data #####

# Score, make unique identifier, and do some initial filtering
quick_dat <- quick_dat %>%
  rowwise() %>%
  mutate(item_key = paste(id, list, SNR, sep = "_"),
         score = sum(c_across(contains("Response.")))) %>%
  ungroup() %>%
  group_by(item_key) %>%
  mutate(count = row_number()) %>%
  ungroup() %>%
  mutate(response_key = paste(item_key, score, Response, sep = "_")) %>%
  dplyr::filter(!duplicated(response_key))

# Pull non-duplicated responses
quick_dat_single <- quick_dat %>%
  dplyr::filter(!duplicated(item_key) & !duplicated(item_key, fromLast = TRUE)) %>%
  mutate(flag = "unique")

# Pull remaining duplicates and reshape
quick_dupes <- quick_dat %>%
  dplyr::filter(duplicated(item_key) | duplicated(item_key, fromLast = TRUE))

# Check that these are non-overlapping sets
nrow(quick_dat_single) + nrow(quick_dupes) == nrow(quick_dat)

# Reshape duplicated data
quick_dupes_reshape <- quick_dupes %>%
  select(item_key, score, transcript, Response, file, count) %>%
  pivot_wider(id_cols = c(item_key, file, transcript),
              names_from = count,
              values_from = c(Response, score)) %>%
  group_by(item_key) %>%
  mutate(count_file = n()) %>%
  ungroup()

# Pull responses with multiple conflicting scores
# 4 and 6 are correct vs. 2 and 3 respectively
quick_dupes_rating <- quick_dupes_reshape %>%
  dplyr::filter(count_file > 1 & 
                  (file == "quicksin_to_score_combined(quicksin_to_score_4).csv" |
                     file == "quicksin_to_score_combined(quicksin_to_score_6).csv")) %>%
  mutate(Response = coalesce(Response_1, Response_2, Response_3),
         score = coalesce(score_1, score_2, score_3),
         flag = "rating duplicate") %>%
  select(item_key, Response, score, flag)

# Pull responses with multiple lines
# Combine scores from responses with enters, pull first score for full responses
quick_dupes_response <- quick_dupes_reshape %>% 
  dplyr::filter(count_file == 1) %>%
  rowwise() %>%
  mutate(score_sum = sum(score_1, score_2, score_3, na.rm = TRUE)) %>%
  ungroup() %>%
  mutate(score = case_when(
    score_sum <= 5 ~ score_sum,
    score_sum > 5 ~ score_1
  ),
  Response = coalesce(Response_1, Response_2, Response_3),
  flag = "response duplicate") %>%
  select(item_key, Response, score, flag)

# Combine selected duplicated responses and add information back 
quick_dupes_clean <- bind_rows(quick_dupes_rating, quick_dupes_response) %>%
  left_join(quick_dupes, by = join_by(item_key, Response, score))

# Combine all data back together
quick_dat_combo <- bind_rows(quick_dat_single, quick_dupes_clean)

# Make dataframe with all the trials and add the responses back
# If responses are missing that means they didn't type anything
quick_dat_clean <- dat %>% 
  dplyr::filter(display == "quicksin_task" & Zone.Type == "timelimit_screen") %>%
  select(id, group, list, SNR) %>%
  left_join(quick_dat_combo) %>%
  replace_na(list(flag = "no response", score = 0))

# Double check that all the participants have all the trials
quick_dat_clean %>%
  group_by(id, list) %>%
  dplyr::summarise(n = n(), .groups = "keep") %>%
  ungroup() %>%
  dplyr::filter(n < 6) %>%
  nrow() == 0

# Double check that there are the right number of responses
# Number of rows in LHQ dataset = number of participants
nrow(lhq_dat)*6*4 == nrow(quick_dat_clean)

# Keep necessary columns only
quick_dat_clean_scored <- quick_dat_clean %>%
  select(id, group, list, SNR, score) %>%
  group_by(id, group, list) %>%
  summarise(sum_score = sum(score), .groups = "keep") %>%
  ungroup() %>%
  group_by(id, group) %>%
  summarise(quicksin_score = mean(sum_score), .groups = "keep") %>%
  ungroup()

# Clean up
rm(quick_dat, quick_dat_clean, quick_dat_combo, quick_dat_single,
   quick_dupes, quick_dupes_clean, quick_dupes_rating, quick_dupes_reshape,
   quick_dupes_response)

# Clean entropy data #####

# Pull entropy reponses
entropy <- lhq_dat %>% 
  select(id, group, track, starts_with("entropy"))

# Get responses from monolingual branch
entropy_mono <- entropy %>%
  dplyr::filter(track == "monolingual") %>%
  select(id, group, track, contains("mono")) %>%
  select(-c(contains("Dialect.4"), contains("Dialect.5")))

# Make managable column names
entropy_cols <- c("id", "group", "track",
                  "pct_speaking_1", "pct_speaking_2", "pct_speaking_3",
                  "pct_reading_1", "pct_reading_2", "pct_reading_3",
                  "lik_home_1", "lik_home_2", "lik_home_3",
                  "lik_work_1", "lik_work_2", "lik_work_3",
                  "lik_social_1", "lik_social_2", "lik_social_3")

# Assign column names
colnames(entropy_mono) <- entropy_cols

# Recode variables
entropy_mono <- entropy_mono %>%
  mutate(across(starts_with("pct"), ~as.numeric(as.character(.))),
         across(starts_with("lik"), ~as.character(.)),
         across(starts_with("lik"), 
                ~case_when(
                  . == "7 = all the time" ~ "7",
                  . == "1 = not at all" ~ "1",
                  TRUE ~ .)),
         across(starts_with("lik"), ~as.numeric(as.character(.))),
         across(matches("pct.*1"), 
                ~if_else(is.na(.), 100, .)),
         across(matches("lik.*1"), 
                ~if_else(is.na(.), 7, .)),
         across(c(starts_with("pct")), ~./100))

# Make responses on Likert scale into proportions
entropy_mono <- likert2prop(entropy_mono, id, lik_home_1, lik_home_2, lik_home_3)
entropy_mono <- likert2prop(entropy_mono, id, lik_work_1, lik_work_2, lik_work_3)
entropy_mono <- likert2prop(entropy_mono, id, lik_social_1, lik_social_2, lik_social_3)

# Compute entropy
entropy_mono <- languageEntropy(entropy_mono, id, 
                                lik_home_1_prop, lik_home_2_prop, lik_home_3_prop, contextName = "home")
entropy_mono <- languageEntropy(entropy_mono, id, 
                                lik_work_1_prop, lik_work_2_prop, lik_work_3_prop, contextName = "work")
entropy_mono <- languageEntropy(entropy_mono, id, 
                                lik_social_1_prop, lik_social_2_prop, lik_social_3_prop, contextName = "social")
entropy_mono <- languageEntropy(entropy_mono, id, 
                                pct_reading_1, pct_reading_2, pct_reading_3, contextName = "reading")
entropy_mono <- languageEntropy(entropy_mono, id, 
                                pct_speaking_1, pct_speaking_2, pct_speaking_3, contextName = "speaking")

# Get responses from bilingual branch
entropy_multi <- entropy %>%
  dplyr::filter(track == "multilingual") %>%
  select(id, group, track, contains("bi"), -ends_with("Text"))

# Assign column names
colnames(entropy_multi) <- entropy_cols

# Recode variables
entropy_multi <- entropy_multi %>%
  mutate(across(starts_with("pct"), ~as.numeric(as.character(.))),
         across(starts_with("lik"), ~as.character(.)),
         across(starts_with("lik"), 
                ~case_when(
                  . == "7 = all the time" ~ "7",
                  . == "1 = not at all" ~ "1",
                  TRUE ~ .)),
         across(starts_with("lik"), ~as.numeric(as.character(.))),
         across(matches("pct.*1"), 
                ~if_else(is.na(.), 100, .)),
         across(matches("lik.*1"), 
                ~if_else(is.na(.), 7, .)),
         across(c(starts_with("pct")), ~./100))

# Make responses on Likert scale into proportions
entropy_multi <- likert2prop(entropy_multi, id, lik_home_1, lik_home_2, lik_home_3)
entropy_multi <- likert2prop(entropy_multi, id, lik_work_1, lik_work_2, lik_work_3)
entropy_multi <- likert2prop(entropy_multi, id, lik_social_1, lik_social_2, lik_social_3)

# Compute entropy
# Function throws a couple warnings, they're ok
entropy_multi <- languageEntropy(entropy_multi, id, 
                                lik_home_1_prop, lik_home_2_prop, lik_home_3_prop, contextName = "home")
entropy_multi <- languageEntropy(entropy_multi, id, 
                                lik_work_1_prop, lik_work_2_prop, lik_work_3_prop, contextName = "work")
entropy_multi <- languageEntropy(entropy_multi, id, 
                                lik_social_1_prop, lik_social_2_prop, lik_social_3_prop, contextName = "social")
entropy_multi <- languageEntropy(entropy_multi, id, 
                                pct_reading_1, pct_reading_2, pct_reading_3, contextName = "reading")
entropy_multi <- languageEntropy(entropy_multi, id, 
                                pct_speaking_1, pct_speaking_2, pct_speaking_3, contextName = "speaking")

# Combine and select columns
entropy_clean <- bind_rows(entropy_mono, entropy_multi) %>% 
  rename_with(~gsub("(.*).entropy", "entropy_\\1", .x))

# Clean up
rm(entropy, entropy_mono, entropy_multi, entropy_cols)

# Clean demographic data #####

# Check whether the free text options were used
unique(lhq_dat$`demo_gender - Other - Text`)
unique(lhq_dat$`demo_eth - Other - Text`)
# No, so no need to code

# Pull age and gender
demo_basic <- lhq_dat %>% 
  select(id, group, var_count, demo_age, `demo_gender...Selected.Choice`) %>%
  rename(demo_gender = `demo_gender...Selected.Choice`) %>%
  mutate(demo_age = as.numeric(as.character(demo_age)))

# Get caregiver information #####

# Pull caregiver education level
caregiver_dat <- lhq_dat %>%
  select(id, contains("caregiver")) %>%
  pivot_longer(cols = c(everything(), -id),
               names_to = "names",
               values_to = "values") %>%
  separate_wider_delim(cols = names, 
           names = c("item", "number"),
           delim = "...",
           too_few = "align_start",
           too_many = "drop") %>%
  mutate(demo_caregiver_no = sub("Caregiver\\.([[:digit:]]).*", "\\1", number)) %>%
  pivot_wider(id_cols = id, 
              names_from = c(item, demo_caregiver_no), 
              values_from = values) %>%
  mutate(demo_maternal_edu_lab = case_when(
    demo_caregiver_id_1 == "Mother" ~ demo_caregiver_education_1,
    demo_caregiver_id_2 == "Mother" ~ demo_caregiver_education_2,
    TRUE ~ "check"))

# Pull participants whose primary caregivers didn't include their mother
caregiver_dat_check <- caregiver_dat %>% dplyr::filter(demo_maternal_edu_lab == "check")
# One person put Relative for both; education same for both

# Use first caregiver
caregiver_dat <- caregiver_dat %>%
  mutate(demo_maternal_edu_lab = if_else(demo_maternal_edu_lab == "check",
                                         demo_caregiver_education_1,
                                         demo_maternal_edu_lab))

# Code maternal education
caregiver_dat_clean <- caregiver_dat %>%
  mutate(demo_maternal_edu = case_when(
    demo_maternal_edu_lab == "Elementary school" ~ 5,
    demo_maternal_edu_lab == "Middle school" ~ 8,
    demo_maternal_edu_lab == "High school" ~ 12,
    demo_maternal_edu_lab == "Undergraduate degree (Associate)" ~ 14,
    demo_maternal_edu_lab == "Undergraduate degree (Bachelor)" ~ 16,
    demo_maternal_edu_lab == "Graduate degree (Master)" ~ 18,
    demo_maternal_edu_lab == "Graduate degree (Doctorate)" ~ 22,
    TRUE ~ -1
  )) %>%
  select(id, demo_maternal_edu, demo_maternal_edu_lab)

# Check that there are no participants with other/prefer not to say responses
caregiver_dat_clean %>% dplyr::filter(demo_maternal_edu == -1) %>% nrow() == 0

# Clean up
rm(caregiver_dat_check, caregiver_dat)

# Get residency information #####

# Get overall residency and education information
dat_origin <- lhq_dat %>%
  mutate(demo_country_origin = coalesce(demo_country_origin_select, demo_country),
         demo_country_education = if_else(demo_country_education == "Yes",
                                          demo_country,
                                          "check")) %>%
  select(id, demo_country_origin, demo_country_education)
# not selecting demo_edu for this group; all should have high school (psych subject pool)

# Get participants from US
sub_id_us <- dat_origin %>% 
  dplyr::filter(demo_country_origin == "United States of America") %>%
  pull(id)

# Pull participants who were educated in a different country;
# return to this after looking at residential history
dat_origin_check <- dat_origin %>% dplyr::filter(demo_country_education == "check")

# Pull other residency
dat_int_wide_temp <- lhq_dat %>%
  select(id, demo_country, starts_with("int")) %>%
  rename(int_lab_0 = demo_country) %>%
  dplyr::filter(!is.na(int_amount)) %>%
  mutate(across(contains("Months"), as.numeric),
         across(contains("Years"), as.numeric))

# Check that participants filled out length properly
dat_int_wide_temp_check <- dat_int_wide_temp %>%
  dplyr::filter(if_any(contains("Months"), ~ .x >= 12))
# One participant translated number of years to months, which doubles the actual length

# Fix one participant's responses and also divide months by 12 to get years
dat_int_wide_temp <- dat_int_wide_temp %>%
  mutate(across(contains("Months"), ~ if_else(.x >= 12, NA_real_, .x/12)))

# Get country labels
dat_int_long_lab <- dat_int_wide_temp %>%
  select(id, starts_with("int_lab")) %>%
  pivot_longer(cols = starts_with("int_lab"),
               names_to = "item",
               values_to = "int_country") %>%
  group_by(id) %>%
  mutate(int_no = row_number()) %>%
  ungroup() %>%
  drop_na()

# Get amount of time in residence
dat_int_long_len <- dat_int_wide_temp %>%
  select(id, contains("Amount.of.time")) %>%
  pivot_longer(cols = contains("Amount.of.time"),
               names_to = "item",
               values_to = "response") %>%
  replace_na(list(response = 0)) %>%
  separate_wider_delim(cols = item, 
                       names = c("label", "type", "reference", "unit"),
                       delim = "...",
                       too_few = "align_start") %>%
  group_by(id, reference) %>%
  summarise(int_length = sum(response), .groups = "drop") %>%
  ungroup() %>%
  group_by(id) %>%
  mutate(int_no = row_number()) %>%
  ungroup() %>%
  select(-reference) %>%
  dplyr::filter(int_length > 0)

# Get purpose of residency
dat_int_long_purpose <- dat_int_wide_temp %>%
  select(id, contains("Purpose")) %>%
  pivot_longer(cols = contains("Purpose"),
               names_to = "item",
               values_to = "int_purpose") %>%
  drop_na() %>%
  group_by(id) %>%
  mutate(int_no = row_number()) %>%
  ungroup() %>%
  select(-item)

# Combine and keep responses with multiple real locations only
dat_int_long <- left_join(dat_int_long_lab, dat_int_long_len, 
                          by = join_by(id, int_no)) %>%
  left_join(dat_int_long_purpose, by = join_by(id, int_no)) %>%
  group_by(id) %>%
  dplyr::filter(!duplicated(int_country)) %>%
  dplyr::filter(n() > 1) %>%
  ungroup() %>%
  select(-item)

# Get one row per person
dat_int_wide <- dat_int_long %>%
  pivot_wider(id_cols = id,
              names_from = int_no,
              values_from = c(int_country, int_length, int_purpose))

# Return to participant education; can assume education took place in country of origin
# based on length of residence
dat_origin <- dat_origin %>%
  mutate(demo_country_education = if_else(demo_country_education == "check",
                                          demo_country_origin,
                                          demo_country_education))

# Get US residency
dat_us <- lhq_dat %>%
  dplyr::filter(id %in% sub_id_us) %>%
  mutate(us_state_origin = coalesce(us_state_origin_select, us_state),
         us_state_other = if_else(us_state_other_select == "Connecticut", 
                                  NA_character_, us_state_other_select)) %>%
  select(id, us_state_origin, us_state_other) %>%
  replace_na(list(us_state_origin = "Unknown"))

# Clean up
rm(dat_int_long_lab, dat_int_long_len, dat_int_long_purpose, 
   dat_int_wide_temp, dat_int_long, dat_int_wide_temp_check, dat_origin_check)

# Clean up LHQ - monolingual track #####

# Pull dialect information for participants in monolingual track
dat_dialect <- lhq_dat %>%
  dplyr::filter(track == "monolingual") %>%
  select(id, starts_with("dialect"), starts_with("var"))

# Pivot longer so that there's one row per variety per participant
dat_dialect_long <- dat_dialect %>%
  select(id, matches("var_[[:digit:]]")) %>%
  pivot_longer(cols = matches("var_[[:digit:]]"),
               names_to = "var_no",
               values_to = "variety") %>%
  mutate(var_no = str_remove(var_no, "var_")) %>%
  drop_na()

# Pull all of the responses to the LHQ and reshape
dat_mono_temp <- lhq_dat %>%
  dplyr::filter(track == "monolingual") %>%
  select(id, starts_with("id_"), starts_with("age"), 
         starts_with("proficiency"), starts_with("manner"), 
         starts_with("accent_strength")) %>%
  select(id, contains("mono"), starts_with("manner_school")) %>% # select in two steps to subset more easily
  mutate(across(c(everything(), -id), ~as.character(.))) %>%
  pivot_longer(cols = c(everything(), -id),
               names_to = "item",
               values_to = "response") %>%
  separate_wider_delim(cols = item, 
                       names = c("label", "var_no", "domain"),
                       delim = "...",
                       too_few = "align_start") %>%
  mutate(var_no = sub("Dialect\\.([[:digit:]]).*", "\\1", var_no),
         label = str_remove(label, "_mono"),
         label = if_else(label == "id", "identity", label)) %>%
  pivot_wider(id_cols = c(id, var_no, domain),
              names_from = label,
              values_from = response)

# Pull age of acquisition
dat_mono_AA <- dat_mono_temp %>%
  select(id, var_no, domain, age_acquisition) %>%
  drop_na() %>%
  mutate(domain = tolower(domain)) %>%
  pivot_wider(id_cols = c(id, var_no),
              names_from = domain,
              values_from = age_acquisition,
              names_glue = "age_acquisition_{domain}")

# Make coding table for age of use in each environment
tab_AE <- tibble(domain = c("At.home", "At.school", "At.work",
                            "Socially..in.person.", "Socially..online."),
                 domain_lab = c("home", "school", "work", "social", "online"))

# Pull age of use in each environment
dat_mono_AE <- dat_mono_temp %>%
  select(id, var_no, domain, age_environment) %>%
  drop_na() %>%
  left_join(tab_AE, by = join_by(domain)) %>%
  pivot_wider(id_cols = c(id, var_no),
              names_from = domain_lab,
              values_from = age_environment,
              names_glue = "age_environment_{domain_lab}")

# Make coding table for proficiency
tab_prof <- tibble(proficiency = c("Very poor", "Poor", "Limited", "Average",
                                   "Good", "Very good", "Excellent"),
                   proficiency_lik = 1:7)

# Pull proficiency
dat_mono_prof <- dat_mono_temp %>%
  select(id, var_no, starts_with("proficiency")) %>%
  drop_na() %>%
  pivot_longer(cols = starts_with("proficiency"),
               names_to = "domain",
               values_to = "proficiency") %>%
  mutate(domain = str_remove(domain, "proficiency_")) %>%
  left_join(tab_prof, by = join_by(proficiency)) %>%
  pivot_wider(id_cols = c(id, var_no),
              names_from = domain,
              values_from = proficiency_lik,
              names_glue = "proficiency_{domain}")

# Pull other variables
dat_mono_long <- dat_mono_temp %>%
  mutate(identity = sub("(^[[:digit:]]).*", "\\1", identity)) %>%
  select(id, var_no, identity, age_total, 
         manner_acquisition, manner_school_bi, accent_strength) %>%
  rename(manner_school = manner_school_bi) %>%
  dplyr::filter(!is.na(identity))

# Combine
dat_dialect_long <- left_join(dat_dialect_long, dat_mono_long, by = join_by(id, var_no)) %>%
  left_join(dat_mono_AA, by = join_by(id, var_no)) %>%
  left_join(dat_mono_AE, by = join_by(id, var_no)) %>%
  left_join(dat_mono_prof, by = join_by(id, var_no))

# Clean up
rm(dat_mono_temp, dat_mono_long, dat_mono_AA, dat_mono_AE, 
   dat_mono_prof, dat_dialect)

# Clean up LHQ - bilingual track #####

# Pull language information for participants in bilingual track
# Pivot longer so that there's one row per variety per participant
dat_lang_long <- lhq_dat %>%
  dplyr::filter(track == "multilingual") %>%
  select(id, matches("var_[[:digit:]]")) %>%
  pivot_longer(cols = matches("var_[[:digit:]]"),
               names_to = "var_no",
               values_to = "variety") %>%
  mutate(var_no = str_remove(var_no, "var_")) %>%
  drop_na()

# Pull all of the responses to the LHQ
dat_bi_temp <- lhq_dat %>%
  dplyr::filter(track == "multilingual") %>%
  select(id, starts_with("id_"), starts_with("age"), 
         starts_with("proficiency"), starts_with("manner"),
         starts_with("accent_strength")) %>%
  select(id, contains("bi"), contains("multi"), -contains("Dialect")) %>%
  mutate(across(c(everything(), -id), ~as.character(.))) %>%
  pivot_longer(cols = c(everything(), -id),
               names_to = "item",
               values_to = "response") %>%
  separate_wider_delim(cols = item, 
                       names = c("label", "var_no", "domain"),
                       delim = "...",
                       too_few = "align_start") %>%
  mutate(var_no = sub("\\..*", "", var_no),
         var_no = case_when(
           var_no == "First" ~ "1",
           var_no == "Second" ~ "2",
           var_no == "Third" ~ "3"
         ),
         label = str_remove(label, "_bi"),
         label = str_remove(label, "_multi"),
         label = if_else(label == "id", "identity", label)) %>%
  pivot_wider(id_cols = c(id, var_no, domain),
              names_from = label,
              values_from = response)

# Pull age of acquisition
dat_bi_AA <- dat_bi_temp %>%
  select(id, var_no, domain, age_acquisition) %>%
  drop_na() %>%
  mutate(domain = tolower(domain)) %>%
  pivot_wider(id_cols = c(id, var_no),
              names_from = domain,
              values_from = age_acquisition,
              names_glue = "age_acquisition_{domain}")

# Pull age of use in each environment
dat_bi_AE <- dat_bi_temp %>%
  select(id, var_no, domain, age_environment) %>%
  drop_na() %>%
  left_join(tab_AE, by = join_by(domain)) %>%
  pivot_wider(id_cols = c(id, var_no),
              names_from = domain_lab,
              values_from = age_environment,
              names_glue = "age_environment_{domain_lab}")

# Pull proficiency
dat_bi_prof <- dat_bi_temp %>%
  select(id, var_no, starts_with("proficiency")) %>%
  drop_na() %>%
  pivot_longer(cols = starts_with("proficiency"),
               names_to = "domain",
               values_to = "proficiency") %>%
  mutate(domain = str_remove(domain, "proficiency_")) %>%
  left_join(tab_prof, by = join_by(proficiency)) %>%
  pivot_wider(id_cols = c(id, var_no),
              names_from = domain,
              values_from = proficiency_lik,
              names_glue = "proficiency_{domain}")

# Pull other variables
dat_bi_long <- dat_bi_temp %>%
  mutate(identity = sub("(^[[:digit:]]).*", "\\1", identity)) %>%
  select(id, var_no, identity, age_total, 
         manner_acquisition, manner_school, accent_strength) %>%
  dplyr::filter(!is.na(identity))

# Combine
dat_lang_long <- left_join(dat_lang_long, dat_bi_long, by = join_by(id, var_no)) %>%
  left_join(dat_bi_AA, by = join_by(id, var_no)) %>%
  left_join(dat_bi_AE, by = join_by(id, var_no)) %>%
  left_join(dat_bi_prof, by = join_by(id, var_no))

# Clean up
rm(dat_bi_temp, dat_bi_long, dat_bi_AA, dat_bi_AE, dat_bi_prof)

# Make coding table for accent strength
tab_accent <- tibble(accent_strength = c("None", "Very weak", "Weak", "Moderate",
                                         "Strong", "Very strong", "Extreme"),
                     accent_strength_lik = 1:7)

# Combine
dat_lhq_long <- bind_rows(dat_dialect_long, dat_lang_long) %>%
  left_join(tab_accent, by = join_by(accent_strength)) %>%
  select(-accent_strength) %>%
  rename(accent_strength = accent_strength_lik) %>%
  mutate(age_total = if_else(age_total == 100, NA_character_, age_total))

# Clean up
rm(dat_dialect_long, dat_lang_long, tab_accent, tab_AE, tab_prof)

#############
## Output! ##
#############

# Remove poorly performing participants
conoco_dat_clean <- conoco_dat_clean %>% dplyr::filter(id %notin% lex_dat_drop)
bp_dat_clean <- bp_dat_clean %>% dplyr::filter(id %notin% lex_dat_drop)
fv_dat_clean <- fv_dat_clean %>% dplyr::filter(id %notin% lex_dat_drop)
dat_lhq_long <- dat_lhq_long %>% dplyr::filter(id %notin% lex_dat_drop)

# Datasets that need further analysis
write.csv(conoco_dat_clean, "clean_data_output/conoco.csv", row.names = FALSE)
write.csv(bp_dat_clean, "clean_data_output/vas_bp.csv", row.names = FALSE)
write.csv(fv_dat_clean, "clean_data_output/vas_fv.csv", row.names = FALSE)
write.csv(dat_lhq_long, "clean_data_output/lhq.csv", row.names = FALSE)

# Combine scored data with one row per participant
scored_dat <- left_join(lex_dat_clean, quick_dat_clean_scored, 
                        by = join_by(id, group)) %>%
  left_join(entropy_clean, by = join_by(id, group)) %>% 
  dplyr::filter(id %notin% lex_dat_drop)

# Output
write.csv(scored_dat, "clean_data_output/scored_data.csv", row.names = FALSE)

# Combine participant data
par_dat <- left_join(demo_basic, demo_eth, by = join_by(id, group)) %>%
  left_join(caregiver_dat_clean, by = join_by(id)) %>%
  left_join(dat_origin, by = join_by(id)) %>%
  left_join(dat_us, by = join_by(id)) %>%
  left_join(dat_int_wide, by = join_by(id)) %>% 
  dplyr::filter(id %notin% lex_dat_drop)

# Output
write.csv(par_dat, "clean_data_output/participant_data.csv", row.names = FALSE)


