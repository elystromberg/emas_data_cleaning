# Rename variables

rename_variables <- function(df){
  
  df %>%
    rename(
      
      # Demographics
      birthyear = SD04_01,
      gender = SD05,
      gender_other = SD05_04,
      education = SD07,
      education_other = SD07_05,
      country_born = SD08,
      country_born_other = SD08_02,
      country_bornf = SD09,
      country_bornf_other = SD09_02,
      country_bornm = SD10,
      country_bornm_other = SD10_02,
      living_in_country = SD11_01,
      economic_strength = SD30,
      activity = SD13,
      urban_rural = SD14,
      civil_status = SD15,
      children = SD16,
      religion = SD17,
      sexuality = SD19,
      sexuality_other = SD19_04,
      
      # Gender norms
      feminine_first = SD25_01,
      masculine_first = SD25_02,
      feminine_third = SD26_01,
      masculine_third = SD26_02,
      
      # Attention check age
      attention_check_age_group = SD29,
      
      # Factorial identifiers
      factorial_vignette_id = FA30_01,
      factorial_block = FA19_01,
      factorial_run = FA19_02,
      factorial_domain = FA19_03,
      factorial_gender = FA19_04,
      factorial_sexuality = FA19_05,
      factorial_ethnicity = FA19_06,
      factorial_religion = FA19_07,
      factorial_unemployment = FA19_08,
      factorial_housing = FA19_09,
      factorial_children = FA19_10,
      factorial_order = FA19_11,
      
      # Factorial stereotype ratings
      factorial_warm = FA10_01,
      factorial_well_intentioned = FA10_02,
      factorial_capable = FA10_03,
      factorial_competent = FA10_04,
      
      # Factorial attention ratings
      factorial_warm_attention = FA16_01,
      factorial_well_intentioned_attention = FA16_02,
      factorial_capable_attention = FA16_03,
      factorial_competent_attention = FA16_04,
      
      # Contact
      contact_friends = AT13,
      contact_all = AT14,
      contact_rating = AT15_01,
      
      # Vignette order
      vignette_n1 = FA08_01,
      vignette_n2 = FA08_02,
      vignette_n3 = FA08_03,
      vignette_n4 = FA08_04,
      vignette_n5 = FA08_05,
      vignette_n6 = FA08_06,
      
      # Threat perception
      threat_symbolic = IT01_01,
      threat_realistic = IT01_02,
      threat_safety = IT01_03,
      
      # Meta variables
      comments = IC07_01,
      survey_topic = IC08_01,
      device = IC06_FmF,
      redirect = QU03_01,
      screen_width = IC06_ScW,
      screen_height = IC06_ScH,
      lastpage = LASTPAGE,
      missing = MISSING,
      missing_rel = MISSREL,
      time_rsi = TIME_RSI,
      time_sum = TIME_SUM,
      case = CASE,
      
      
      # List experiment direct responses
      list_childcare_direct = LI07,
      list_housing_direct = LI08,
      list_employment_direct = LI09,
      
      # List experiment focal responses
      list_childcare_focal = LI10_01,
      list_housing_focal = LI11_01,
      list_employment_focal = LI12_01,
      
      # List experiment control responses
      list_childcare_control = LI13_01,
      list_housing_control = LI14_01,
      list_employment_control = LI15_01
    )
  
}

df <- df %>%
  janitor::remove_empty("cols") %>%
  filter(MODE == "interview") %>%
  rename_variables()