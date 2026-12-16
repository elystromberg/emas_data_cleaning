# Drop and order


# Dropping consent question and language choice
df <- df %>% 
  dplyr::select(!c(IC11, IC14, IC15, LANGUAGE))

# Dropping quota group records
df <- df %>% 
  dplyr::select(!c(QU01_01, QU01_02, QU01_03, QU01_04, QU02_01, QU02_02, QU02_03,
                    QU05_CNT, QU05_INT, QU05_CNT, QU06_01, QU07_01, QU05_GRP))


# Dropping Meta variables
df <- df %>% 
  dplyr::select(!c(Q_VIEWER, MODE, REF, QUESTNNR, STATUS, MAXPAGE, LASTDATA, complete, FINISHED))

# Dropping browser and unit variables
df <- df %>% 
  dplyr::select(!c(IC06_PRV, IC06_BID, IC06_BNM, IC06_BVS, IC06_QnW, IC06_RV1, IC06_RV2))

# Cleaning up last variables
df <- df %>% 
  dplyr::select(!c(factorial_block_number, multiple_complete, 
                   completion_difference, case_id, project_case, project_id,
                   FA15_01, FA18_01, STARTED, vignette_n1, vignette_n2,
                   vignette_n3, vignette_n4, vignette_n5, vignette_n6,
                   factorial_capable_attention, factorial_competent_attention,
                   factorial_warm_attention, factorial_well_intentioned_attention,
                   comments, survey_topic, base_count, factorial_count,
                   attention_count, jewish_count, attention_check_age_group, iso2,
                   nonsense_comments, nonsense_topic))

df <- df %>%
  select(-c(
    postcode,
    postcode_match,
    postcode_outcode_used,
    postcode_sector_used,
    ITL_assignment_level,
    uk_n_ITL1,
    uk_n_ITL2,
    uk_n_ITL3,
    uk_ambiguous_ITL1,
    uk_ambiguous_ITL2,
    uk_ambiguous_ITL3,
    uk_modal_tie,
    uk_n_modal,
    uk_nuts1_code,
    uk_nuts2_code,
    uk_nuts3_code,
    uk_nuts_assignment_level,
    uk_nuts_entropy,
    uk_nuts_dominant_share,
    uk_nuts_n_NUTS1,
    uk_nuts_n_NUTS2,
    uk_nuts_n_NUTS3,
    uk_nuts_modal_tie,
    uk_nuts_n_modal,
    uk_nuts_ambiguous_NUTS1,
    uk_nuts_ambiguous_NUTS2,
    uk_nuts_ambiguous_NUTS3,
    uk_nuts_postcode_classification,
    uk_nuts_postcode_outcode_used,
    uk_nuts_postcode_sector_used,
    use_sector
  ))


order_vars <- c(
  "id", "case", "panel_id", "redirect", "status", "country", "language", "questionnaire_type",
  "starttime", "endtime", "lastpage", "totaltime_seconds", "totaltime_minutes",
  "missing", "missing_rel", "time_rsi", "time_sum", "device", "screen_width",
  "screen_height","project", "multiple_attempts", "additional_attempt", "attempt_num", "total_attempt", "open_text_flag",
  
  "birthyear", "gender", "gender_other", 
  "nuts1_code", "nuts2_code", "nuts3_code", 
  "postcode_classification", "uk_entropy", "uk_dominant_share",
  "ITL1", "ITL2", "ITL3",
  "us_county",
  "postcode_prefer_not_to_say",
  "education", "education_other",
  "country_born", "country_bornf", "country_bornm",
  "country_born_other", "country_bornf_other", "country_bornm_other",
  "living_in_country", "economic_strength", 
  "activity", "urban_rural", "civil_status", "children", "religion",
  "religiosity", "sexuality", "sexuality_other", "feminine_first", "masculine_first",
  "feminine_third", "masculine_third", 

  "left_right", "same_sex_marriage",
  "contact_friends", "contact_all", "contact_rating",
  
  "factorial_vignette_id", "factorial_block", "factorial_attribute_order",
  "factorial_order", "factorial_domain_order", "factorial_run", "factorial_domain",
  "factorial_gender", "factorial_sexuality", "factorial_ethnicity",
  "factorial_religion", "factorial_unemployment", "factorial_housing",
  "factorial_children", "attention_check","factorial_error", "factorial_identical_response",
  "factorial_identical_response_sum", "factorial_all_middle", 
  "factorial_all_middle_sum" ,
  
  "factorial_preference", "factorial_warm", "factorial_well_intentioned",
  "factorial_capable", "factorial_competent",
  
  "list_group", "list_item_order_childcare_focal",
  "list_item_order_housing_focal",
  "list_item_order_employment_focal",
  "list_item_order_childcare_control",
  "list_item_order_housing_control",
  "list_item_order_employment_control",
  
  "list_childcare_focal", "list_housing_focal", "list_employment_focal",
  "list_childcare_control", "list_housing_control", "list_employment_control",
  "list_childcare_direct", "list_housing_direct", "list_employment_direct",
  
  "exp_group_iat", "threat_symbolic", "threat_realistic", "threat_safety",
  "feeling_thermometer", "iat_valid", "iat_status", "iat_D", "iat_D_practice", "iat_D_test",
  "iat_version", "iat_target_group", "iat_stimulus_gender", "iat_gendered_labels",
  "iat_block_order", "iat_device", "iat_duration_seconds", "iat_duration_outlier", "iat_timing_flag"
)

df <- df %>%
  dplyr::select(any_of(order_vars), everything())



