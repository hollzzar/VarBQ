############
## Set-up ##
############

# Load packages
library(tidyverse)
library(afex)
library(lme4)
library(lmerTest)
library(emmeans)

# Not in
`%notin%` <- Negate(`%in%`)

###############
## Load data ##
###############

# Outputs from 1_clean_data.R script
conoco_dat <- read.csv("clean_data_output/conoco.csv") 
bp_dat <- read.csv("clean_data_output/vas_bp.csv")
fv_dat <- read.csv("clean_data_output/vas_fv.csv")

##################
## Conoco model ##
##################

# Make factors
conoco_dat <- conoco_dat %>%
  mutate(across(c(id, pair, semantic_bias), as.factor),
         step_scale = scale(step_adj)[,1])

# Run model
conoco_model <- mixed(response_voicing_code ~ semantic_bias * step_scale +
                          (semantic_bias * step_scale | id) +
                          (semantic_bias * step_scale | pair), 
                      data = conoco_dat, 
                      family = binomial(link = "logit"), 
                      method = "LRT",
                      control = glmerControl(optimizer = "bobyqa", 
                                             calc.derivs = FALSE, 
                                             optCtrl = list(maxfun = 150000)))

# Look at output
conoco_model

# # Check automatic contrast coding
# contrasts(conoco_model$data$semantic_bias)

# Look at means by factor
emtrends(conoco_model, "semantic_bias", "step_scale") # effect of vowel (divide in half)
emmeans(conoco_model, ~ semantic_bias) %>% 
  summary(type = "response") # effect of semantic context

# Save marginal means
conoco_means <- emmeans(conoco_model, ~ semantic_bias*step_scale, 
        at = list(step_scale = sort(unique(conoco_dat$step_scale)))) %>% 
  summary(type = "response")

# Plot marginal means
ggplot(conoco_means,
       aes(x = step_scale, y = prob, color = semantic_bias)) + 
  geom_point(size = 3) + 
  geom_line(linewidth = 1) + 
  geom_errorbar(aes(ymin = asymp.LCL, ymax = asymp.UCL), 
                linewidth = 1, width = 0.06) + 
  scale_color_brewer(palette = "Set1") +
  labs(x = "Vowel length step (centered)", 
       y = "Proportion voiced responses", 
       color = "Semantic bias") + 
  theme_minimal() +
  theme(legend.position = "bottom")

# Extract model coefficients
conoco_output <- conoco_model$full_model
conoco_coefs <- coef(conoco_output)$id # fixed + random slope for semantic/acoustic
conoco_coefs$id <- rownames(conoco_coefs)
conoco_coefs <- conoco_coefs %>% 
  select(id, semantic_bias1, step_scale, `(Intercept)`) %>% 
  rename(semantic_bias = semantic_bias1,
         intercept = `(Intercept)`)

#############
## Bee-pea ##
#############

# Prep data
bp_dat <- bp_dat %>% 
  mutate(across(c(id, group, continuum), as.factor),
         label = as.numeric(as.character(label)))

# Get overall means
bp_sum <- Rmisc::summarySE(data = bp_dat,
                           groupvars = c("group", "step"),
                           measurevar = "label",
                           na.rm = TRUE)

# Get individual participant means
bp_ind <- Rmisc::summarySE(data = bp_dat,
                           groupvars = c("id", "group", "step"),
                           measurevar = "label",
                           na.rm = TRUE)

# Calculate range of responses
bp_ind_range <- bp_ind %>%
  group_by(id, group) %>%
  summarise(range = max(label) - min(label), .groups = "drop") %>%
  mutate(id = as.numeric(as.character(id)))

# Pull participants who didn't use the full range
bp_limited <- bp_ind_range %>% dplyr::filter(range < 2) %>% pull(id)

# Remove participants who didn't use the full range
bp_dat_good <- bp_dat %>%
  dplyr::filter(id %notin% bp_limited)

###############
## Face-vase ##
###############

# Prep data
fv_dat <- fv_dat %>% 
  mutate(across(c(id, group, continuum), as.factor),
         label = as.numeric(as.character(label)))

# Get overall means
fv_sum <- Rmisc::summarySE(data = fv_dat,
                           groupvars = c("group", "step"),
                           measurevar = "label",
                           na.rm = TRUE)

# Get individual participant means
fv_ind <- Rmisc::summarySE(data = fv_dat,
                           groupvars = c("id", "group", "step"),
                           measurevar = "label",
                           na.rm = TRUE)

# Calculate range of responses
fv_ind_range <- fv_ind %>%
  group_by(id, group) %>%
  summarise(range = max(label) - min(label), .groups = "drop") %>%
  mutate(id = as.numeric(as.character(id)))

# Pull participants who didn't use the full range
fv_limited <- fv_ind_range %>% dplyr::filter(range < 2) %>% pull(id)

# Remove participants who didn't use the full range
fv_dat_good <- fv_dat %>%
  dplyr::filter(id %notin% fv_limited)

#############
## Output! ##
#############

# Combine VAS data
vas_dat_good <- bind_rows(bp_dat_good, fv_dat_good)

# Output
write.csv(vas_dat_good, "process_data_output/vas_all_good.csv", row.names = FALSE)
write.csv(conoco_coefs, "process_data_output/conoco_measures.csv", row.names = FALSE)


