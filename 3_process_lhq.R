############
## Set-up ##
############

# Change working directory if necessary
# setwd("/Users/hollyzaharchuk/Mirror/Project_VarBQ/data")

# Load packages
library(tidyverse)

# Not in
`%notin%` <- Negate(`%in%`)

###############
## Load data ##
###############

# Output from 1_clean_data.R script
lhq_dat <- read.csv("clean_data_output/lhq.csv") 
par_dat <- read.csv("clean_data_output/participant_data.csv") %>% 
  select(id, group, demo_age)

# Add age information
lhq_dat <- left_join(lhq_dat, par_dat, by = join_by(id)) %>%
  rename(years_total = age_total)

# Clean up
rm(par_dat)

# Age of acquisition and years of use #####

# Organize in terms of English
time_dat_temp <- lhq_dat %>%
  select(id, years_total, demo_age, var_no, group, variety, 
         contains("acquisition"), contains("environment"), -contains("manner")) %>%
  pivot_longer(cols = c(contains("acquisition"), contains("environment")),
               names_to = "domain",
               values_to = "age") %>%
  mutate(age_clean = case_when(
    age > demo_age ~ NA_integer_,
    TRUE ~ age
  ),
  order = case_when(
    group == "monolingual" ~ var_no, # keep order for monolinguals
    group == "multilingual" & 
      stringr::str_detect(variety, regex("english", ignore_case = TRUE)) ~ 1, # make English var_no 1
    group == "multilingual" & 
      stringr::str_detect(variety, regex("spanish", ignore_case = TRUE)) ~ 2, # make Spanish var_no 2
    group == "multilingual" & 
      stringr::str_detect(variety, regex("english", ignore_case = TRUE),
                          negate = TRUE) &
      stringr::str_detect(variety, regex("spanish", ignore_case = TRUE),
                          negate = TRUE) ~ 3,
    TRUE ~ -1))

# Check that the ordering worked for multilinguals
# English should be 1, Spanish 2, other 3
# Also make sure the N adds up to 30 for orders 1 and 2
time_dat_check <- time_dat_temp %>% 
  dplyr::filter(group == "multilingual") %>%
  select(id, order, variety) %>% 
  distinct() %>%
  group_by(order, variety) %>% 
  summarise(count = n(), .groups = "drop")

# Pull age of acquisition for each variety and domain/environment
age_dat <- time_dat_temp %>%
  dplyr::filter(order < 3) %>% # only deal with two varieties max
  pivot_wider(id_cols = c(id, group, domain),
              names_from = order,
              values_from = age_clean,
              names_glue = "{.value}_{order}") %>%
  rowwise() %>%
  mutate(age_english = case_when(
    !is.na(age_clean_1) & is.na(age_clean_2) &
      group == "monolingual" ~ age_clean_1, # use available age for monolingual
    !is.na(age_clean_1) & !is.na(age_clean_2) &
      group == "monolingual" ~ min(age_clean_1, age_clean_2), # get youngest age for monolingual
    !is.na(age_clean_1) & group == "multilingual" ~ age_clean_1, # use age for English for bilingual
    TRUE ~ NA_integer_
  ),
  age_spanish = if_else(group == "multilingual", age_clean_2, NA_integer_)) %>%
  ungroup()

# Check missingness
age_dat %>%
  group_by(group, domain) %>%
  summarise(english_na = sum(is.na(age_english)), 
            spanish_na = sum(is.na(age_spanish)), 
            .groups = "drop")

# See who's missing data
age_dat_check <- age_dat %>% 
  dplyr::filter(group == "multilingual" & is.na(age_english))
# 2/11 rows missing because home not applicable for English (age present for Spanish)
# 5/11 rows missing because work not applicable at all (in school only)
# 4/11 rows missing because one participant (17) didn't fill those out right (e.g., 95 as a response)

# Clean up
age_dat_clean <- age_dat %>%
  rename(english = age_english,
         spanish = age_spanish) %>%
  pivot_wider(id_cols = c(id, group),
              names_from = domain,
              values_from = c(english, spanish),
              names_glue = "{domain}_{.value}")

# Pull overall years of use for each variety
years_dat <- time_dat_temp %>%
  dplyr::filter(order < 3) %>% # only deal with two varieties max
  pivot_wider(id_cols = c(id, demo_age, group, domain),
              names_from = order,
              values_from = years_total,
              names_glue = "{.value}_{order}") %>%
  select(id, group, demo_age, years_total_1, years_total_2) %>%
  distinct() %>%
  rowwise() %>%
  mutate(years_english = case_when(
    group == "monolingual" ~ demo_age, # just use their age if they're monolingual
    !is.na(years_total_1) & !is.na(years_total_2) &
      group == "multilingual" ~ years_total_1, # use English value for bilinguals
    TRUE ~ NA_integer_
  )) %>%
  ungroup()

# Check if there are any participants without an English experience number
years_dat %>%
  dplyr::filter(is.na(years_english)) %>%
  pull(id)

# Keep necessary columns only
years_dat_clean <- years_dat %>% select(id, group, years_english)

# Clean up
rm(years_dat, age_dat, time_dat_temp, age_dat_check)

# Proficiency #####

# Organize in terms of English
prof_dat_temp <- lhq_dat %>%
  select(id, var_no, group, variety, starts_with("proficiency")) %>%
  pivot_longer(cols = starts_with("proficiency"),
               names_to = "domain",
               values_to = "proficiency") %>%
  mutate(order = case_when(
    group == "monolingual" ~ var_no, # keep order for monolinguals
    group == "multilingual" & 
      stringr::str_detect(variety, regex("english", ignore_case = TRUE)) ~ 1, # make English var_no 1
    group == "multilingual" & 
      stringr::str_detect(variety, regex("spanish", ignore_case = TRUE)) ~ 2, # make Spanish var_no 2
    group == "multilingual" & 
      stringr::str_detect(variety, regex("english", ignore_case = TRUE),
                          negate = TRUE) &
      stringr::str_detect(variety, regex("spanish", ignore_case = TRUE),
                          negate = TRUE) ~ 3,
    TRUE ~ -1))

# Check that the ordering worked for multilinguals
# English should be 1, Spanish 2, other 3
# Also make sure the N adds up to 30 for orders 1 and 2
prof_dat_check <- prof_dat_temp %>% 
  dplyr::filter(group == "multilingual") %>%
  select(id, order, variety) %>% 
  distinct() %>%
  group_by(order, variety) %>% 
  summarise(count = n(), .groups = "drop")

# Pull proficiency for each domain
prof_dat <- prof_dat_temp %>%
  dplyr::filter(order < 3) %>% # only deal with two varieties max
  pivot_wider(id_cols = c(id, group, domain),
              names_from = order,
              values_from = proficiency,
              names_glue = "{.value}_{order}") %>%
  rowwise() %>%
  mutate(proficiency_english = case_when(
    !is.na(proficiency_1) & is.na(proficiency_2) &
      group == "monolingual" ~ proficiency_1,
    !is.na(proficiency_1) & !is.na(proficiency_2) &
      group == "monolingual" ~ max(proficiency_1, proficiency_2),
    !is.na(proficiency_1) & !is.na(proficiency_2) &
      group == "multilingual" ~ proficiency_1,
    TRUE ~ NA_integer_
  ),
  proficiency_spanish = if_else(group == "multilingual", proficiency_2, NA_integer_)) %>%
  ungroup()

# Check missingness
prof_dat %>%
  group_by(group, domain) %>%
  summarise(english_na = sum(is.na(proficiency_english)), 
            spanish_na = sum(is.na(proficiency_spanish)), 
            .groups = "drop")
# all bilinguals reported values for both English and Spanish as expected

# Reshape
prof_dat_clean <- prof_dat %>%
  rename(english = proficiency_english,
         spanish = proficiency_spanish) %>%
  pivot_wider(id_cols = c(id, group),
              names_from = domain,
              values_from = c(english, spanish),
              names_glue = "{domain}_{.value}")

# Clean up
rm(prof_dat_temp, prof_dat)

# Output #####

# Combine
par_dat <- left_join(years_dat_clean, age_dat_clean, 
                     by = join_by(id, group)) %>%
  left_join(prof_dat_clean, by = join_by(id, group))

# Output
write.csv(par_dat, "process_data_output/lhq_data.csv", row.names = FALSE)
