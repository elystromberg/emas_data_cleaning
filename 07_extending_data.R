# 07_extending_data
# Copies respondent-level values from the base row to all rows of a survey entry (id)
# and selects the sample: respondents who reached the factorial survey experiment.

variables <- c(
  "redirect", "status", "multiple_attempts", "additional_attempt", "attempt_num",
  "total_attempt", "open_text_flag",
  
  "birthyear", "gender", "gender_other",
  "nuts1_code", "nuts2_code", "nuts3_code",
  "postcode_classification", "uk_entropy", "uk_dominant_share",
  "ITL1", "ITL2", "ITL3", "us_county", "postcode_prefer_not_to_say",
  "education", "education_other",
  "country_born", "country_bornf", "country_bornm",
  "country_born_other", "country_bornf_other", "country_bornm_other",
  "living_in_country", "economic_strength",
  "activity", "urban_rural", "civil_status", "children", "religion",
  "religiosity", "sexuality", "sexuality_other", "feminine_first", "masculine_first",
  "feminine_third", "masculine_third",
  
  "left_right", "same_sex_marriage",
  "contact_friends", "contact_all", "contact_rating",
  
  "factorial_attribute_order", "factorial_domain_order",
  
  "list_group", "list_item_order_childcare_focal", "list_item_order_housing_focal",
  "list_item_order_employment_focal", "list_item_order_childcare_control",
  "list_item_order_housing_control", "list_item_order_employment_control",
  "list_childcare_focal", "list_housing_focal", "list_employment_focal",
  "list_childcare_control", "list_housing_control", "list_employment_control",
  "list_childcare_direct", "list_housing_direct", "list_employment_direct",
  
  "exp_group_iat", "threat_symbolic", "threat_realistic", "threat_safety",
  "feeling_thermometer"
)

df <- df %>%
  group_by(id) %>%
  arrange(case, .by_group = TRUE) %>%
  tidyr::fill(all_of(variables), .direction = "downup") %>%
  ungroup()

# Recode redirect: 1 complete, 2 speeder, 3 dropped out.
# No consent, screen-outs, failed age check and full quotas become NA and are dropped below.
df <- df %>%
  mutate(redirect = case_when(redirect == 1 ~ 1,
                              redirect == 5 ~ 2,
                              redirect == 7 ~ 3,
                              TRUE ~ NA_real_))

# Sample: completes, speeders, and drop-outs who reached the factorial
# experiment (page 8). Entries without a base row or panel ID are dropped.
df <- df %>%
  group_by(id) %>%
  mutate(base_lastpage = lastpage[questionnaire_type == 1][1]) %>%
  ungroup() %>%
  filter(redirect %in% c(1, 2) | (redirect %in% 3 & base_lastpage >= 8),
         !is.na(panel_id)) %>%
  select(-base_lastpage)

message("Survey entries in the sample: ", n_distinct(df$id),
        " | panel members: ", n_distinct(df$panel_id))