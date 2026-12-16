# 03_create_variables


# 1. ID creation ----
create_ids <- function(df){
  
  df %>%
    mutate(case_id = ifelse(grepl("^sub", QUESTNNR), REF, case)) %>%
    filter(MODE == "interview") %>%
    mutate(project_id = paste0(case_id, project)) %>%
    group_by(project, case_id) %>%
    mutate(id = cur_group_id()) %>%
    ungroup() %>%
    select(id, everything(), case_id) %>%
    mutate(panel_id = dense_rank(IC06_RV1)) %>%
    group_by(id) %>%
    fill(panel_id, .direction = "downup") %>%
    ungroup()
  
}


# 2. Completion and questionnaire type ----
create_questionnaire_meta <- function(df){
  
  df %>%
    mutate(
      complete = if_else(lastpage == 32, 1, 0),
      
      questionnaire_type = case_when(
        str_starts(QUESTNNR, "base") ~ "base",
        str_starts(QUESTNNR, "subJ") ~ "factorial_jewish",
        str_starts(QUESTNNR, "subA") ~ "factorial_attention",
        str_starts(QUESTNNR, "sub") ~ "factorial",
        TRUE ~ NA_character_
      )
    )
}


# 3. Mobile/desktop variable merging ----
combine_device_vars <- function(df){
  
  df %>%
    mutate(
      factorial_preference = coalesce(as.numeric(FA09_01), as.numeric(FA17_01)),
      religiosity = coalesce(as.numeric(SD18_01), as.numeric(SD21_01)),
      feeling_thermometer = coalesce(as.numeric(IT02_01), as.numeric(IT05_01)),
      left_right = coalesce(as.numeric(AT02_01), as.numeric(AT08_01)),
      same_sex_marriage = coalesce(as.numeric(AT03_01), as.numeric(AT09_01))
    ) %>%
    select(-c(FA09_01, FA17_01, SD18_01, SD21_01,
              IT02_01, IT05_01, AT02_01, AT08_01,
              AT03_01, AT09_01))
  
}








# clean erroneous number of factorials ----
# remove factorial rows who are empty of responses due to refresh errors

# Define the factorial response variables
factorial_vars <- c(
  "FA15_01", "FA18_01",
  "factorial_warm", "factorial_well_intentioned",
  "factorial_capable", "factorial_competent",
  "factorial_warm_attention",             "factorial_well_intentioned_attention",
  "factorial_capable_attention" ,         "factorial_competent_attention"
)


drop_empty_rows <- function(df){
  df <- df %>%
  
  # 1. Drop factorial rows where all response vars are NA
  filter(
    !(questionnaire_type %in% c("factorial", "factorial_attention", "factorial_jewish") &
        if_all(all_of(factorial_vars), is.na))
  ) %>%
  
  # 2. Count questionnaire types per respondent
  group_by(id) %>%
  mutate(
    base_count = sum(questionnaire_type == "base"),
    factorial_count = sum(questionnaire_type == "factorial"),
    attention_count = sum(questionnaire_type == "factorial_attention"),
    jewish_count = sum(questionnaire_type == "factorial_jewish"),
    
    # 3. Flag structural problems
    factorial_error = case_when(
      project == "emas-ie" ~ base_count != 1 | factorial_count != 6 | attention_count != 1,
      TRUE ~ base_count != 1 | factorial_count != 6 | attention_count != 1 | jewish_count != 1
    )
  ) %>%
  ungroup()

  return(df)
}
# Optionally, remove the temporary count columns
#select(-base_count, -factorial_count, -attention_count, -jewish_count)








# 4. Factorial Attention check----


# TESTING ATTENTION ----
#df <- three %>% 
#  create_ids() %>%                # 1
#  create_questionnaire_meta() %>% # 2
#  combine_device_vars() 
#df2 <- df
#df <- df2 
#df <- df %>% # 3
#  create_attention_check()     # 4
#table(df$attention_check, useNA = "ifany")



create_attention_check <- function(df) {
  
  # Step 0: prepare numeric columns
  df <- df %>%
    mutate(across(
      c(FA15_01, FA18_01,
        factorial_warm_attention,
        factorial_well_intentioned_attention,
        factorial_capable_attention,
        factorial_competent_attention),
      ~ as.numeric(.)
    )) %>%
    mutate(
      attention_instr = coalesce(FA15_01, FA18_01)
    )
  
  # Step 1: attention variable list
  attention_vars <- c(
    "attention_instr",
    "factorial_warm_attention",
    "factorial_well_intentioned_attention",
    "factorial_capable_attention",
    "factorial_competent_attention"
  )
  
  # Step 2: compute counts
  df <- df %>%
    mutate(
      n_na       = rowSums(across(all_of(attention_vars), is.na)),
      n_correct  = rowSums(across(all_of(attention_vars), ~ . == -9), na.rm = TRUE),
      has_flag   = rowSums(across(all_of(attention_vars), ~ . %in% c(1, -9)), na.rm = TRUE) > 0,
      has_invalid = rowSums(across(all_of(attention_vars),
                                   ~ !is.na(.) & !(. %in% c(1, -9)))) > 0
    )
  
  # Step 3: assign attention_check
  df <- df %>%
    mutate(
      attention_check = case_when(
        questionnaire_type != "factorial_attention" ~ NA_real_,
        n_na == 5 ~ NA_real_,
        n_correct == 5 ~ 1,
        has_flag & !has_invalid ~ 2,  # only assign 2 if no 2–5 present
        TRUE ~ 0
      )
    ) %>%
    select(-n_na, -n_correct, -has_flag, -has_invalid, -attention_instr)
  
  return(df)
}

#df <- df2 %>% create_attention_check()

# Quick check
#table(df$attention_check, useNA = "ifany")

propagate_attention_check <- function(df) {
  
  
  df <- df %>%
    group_by(id) %>%
    arrange(case) %>%   # make sure rows are in the correct order
    mutate(
      attention_check = ifelse(questionnaire_type == "factorial_attention", attention_check, NA_real_)
    ) %>%
    fill(attention_check, .direction = "downup") %>%
    ungroup()
  
  return(df)
}

#df <- df %>%
#  propagate_attention_check() 








# Copy attention variables to regular response variables----
copy_attention_variables <- function(df){
  
  df <- df %>%
    mutate(across(
      c(factorial_warm, factorial_well_intentioned,
        factorial_capable, factorial_competent,
        factorial_warm_attention, factorial_well_intentioned_attention,
        factorial_capable_attention, factorial_competent_attention),
      ~ as.numeric(.)
    )) %>%
    mutate(
      factorial_warm = if_else(
        questionnaire_type == "factorial_attention",
        coalesce(factorial_warm_attention, factorial_warm),
        factorial_warm
      ),
      factorial_well_intentioned = if_else(
        questionnaire_type == "factorial_attention",
        coalesce(factorial_well_intentioned_attention, factorial_well_intentioned),
        factorial_well_intentioned
      ),
      factorial_capable = if_else(
        questionnaire_type == "factorial_attention",
        coalesce(factorial_capable_attention, factorial_capable),
        factorial_capable
      ),
      factorial_competent = if_else(
        questionnaire_type == "factorial_attention",
        coalesce(factorial_competent_attention, factorial_competent),
        factorial_competent
      ),
      factorial_preference = if_else(
        questionnaire_type == "factorial_attention",
        coalesce(as.numeric(FA15_01), as.numeric(FA18_01), factorial_preference),
        factorial_preference
      )
    )
  
  return(df)
}

# 5. Factorial quality diagnostics
create_factorial_quality <- function(df){
  
  r <- as.matrix(df[c("factorial_warm", "factorial_well_intentioned",
                      "factorial_capable", "factorial_competent")])
  r[!(r %in% 1:5)] <- NA                      # -9 and other codes = missing
  answered <- rowSums(is.na(r)) == 0
  
  df %>%
    mutate(
      factorial_all_middle = if_else(answered, as.numeric(rowSums(r == 3) == 4), NA_real_),
      factorial_identical_response = if_else(
        answered,
        as.numeric(pmax(r[, 1], r[, 2], r[, 3], r[, 4]) == pmin(r[, 1], r[, 2], r[, 3], r[, 4])),
        NA_real_)
    ) %>%
    group_by(id) %>%
    mutate(
      factorial_all_middle_sum         = sum(factorial_all_middle, na.rm = TRUE),
      factorial_identical_response_sum = sum(factorial_identical_response, na.rm = TRUE)
    ) %>%
    ungroup()
}






# Incorporating J and A in factorial order

adjust_factorial_order <- function(df) {
  df %>%
    mutate(
      factorial_order = case_when(
        questionnaire_type == "factorial_jewish" ~ as.factor(7),
        str_starts(QUESTNNR, "subA") ~ as.factor(8),
        TRUE ~ factorial_order
      )
    ) %>%
    select(-c(FA27:FA29))
}

#df <- df %>% 
#  adjust_factorial_order()






# Code factorial attributes from vignette id

process_factorial_attributes <- function(df) {
  
  # Define relevant questionnaire types
  relevant_qtypes <- c("factorial", "factorial_jewish", "factorial_attention")
  
  df <- df %>%
    mutate(
      # Factorial block and run
      factorial_block = if_else(
        questionnaire_type %in% relevant_qtypes,
        as.numeric(str_extract(factorial_vignette_id, "(?<=b)\\d+(?=v)")),
        NA_real_
      ),
      factorial_run = if_else(
        questionnaire_type %in% relevant_qtypes,
        as.numeric(str_extract(factorial_vignette_id, "(?<=v)\\d+(?=a)")),
        NA_real_
      ),
      # Domain, gender
      factorial_domain = if_else(
        questionnaire_type %in% relevant_qtypes,
        as.numeric(str_match(as.character(factorial_vignette_id), "a\\D*(\\d)")[,2]),
        NA_real_
      ),
      factorial_gender = if_else(
        questionnaire_type %in% relevant_qtypes,
        as.numeric(str_match(as.character(factorial_vignette_id), "a\\D*\\d\\D*(\\d)")[,2]),
        NA_real_
      ),
      # Remaining factorial attributes
      factorial_sexuality = if_else(
        questionnaire_type %in% relevant_qtypes,
        as.numeric(str_match(as.character(factorial_vignette_id), "a\\D*(\\d)\\D*(\\d)\\D*(\\d)")[,4]),
        NA_real_
      ),
      factorial_ethnicity = if_else(
        questionnaire_type %in% relevant_qtypes,
        as.numeric(str_match(as.character(factorial_vignette_id), "a\\D*(\\d)\\D*(\\d)\\D*(\\d)\\D*(\\d)")[,5]),
        NA_real_
      ),
      factorial_religion = if_else(
        questionnaire_type %in% relevant_qtypes,
        as.numeric(str_match(as.character(factorial_vignette_id), "a\\D*(\\d)\\D*(\\d)\\D*(\\d)\\D*(\\d)\\D*(\\d)")[,6]),
        NA_real_
      ),
      factorial_unemployment = if_else(
        questionnaire_type %in% relevant_qtypes,
        as.numeric(str_match(as.character(factorial_vignette_id), "a\\D*(\\d)\\D*(\\d)\\D*(\\d)\\D*(\\d)\\D*(\\d)\\D*(\\d)")[,7]),
        NA_real_
      ),
      factorial_housing = if_else(
        questionnaire_type %in% relevant_qtypes,
        as.numeric(str_match(as.character(factorial_vignette_id), "a\\D*(\\d)\\D*(\\d)\\D*(\\d)\\D*(\\d)\\D*(\\d)\\D*(\\d)\\D*(\\d)")[,8]),
        NA_real_
      ),
      factorial_children = if_else(
        questionnaire_type %in% relevant_qtypes,
        as.numeric(str_match(as.character(factorial_vignette_id), "a\\D*(\\d)\\D*(\\d)\\D*(\\d)\\D*(\\d)\\D*(\\d)\\D*(\\d)\\D*(\\d)\\D*(\\d)")[,9]),
        NA_real_
      )
    ) %>%
    # Recode double heterosexual in sexuality
    mutate(
      factorial_sexuality = case_when(
        factorial_sexuality %in% c(1, 2) ~ 1,
        factorial_sexuality == 3 ~ 2
      )
    ) 
  
  return(df)
}


#df <- process_factorial_attributes(df)




# Factorial variable creation ----


combine_factorial_variables <- function(df) {
  
  # Factorial block number
  df <- df %>%
    mutate(
      factorial_block_number = coalesce(
        as.numeric(FA06), as.numeric(FA39), as.numeric(FA40),
        as.numeric(FA41), as.numeric(FA42), as.numeric(FA43),
        as.numeric(FA44), as.numeric(FA45), as.numeric(FA46)
      )
    ) %>%
    select(-c(FA06, FA39:FA46))  # Remove random generator variables
  
  # Factorial attribute order
  df <- df %>%
    unite("factorial_attribute_order", FA12_01:FA12_07, sep = "", remove = TRUE, na.rm = FALSE) %>%
    mutate(
      factorial_attribute_order = na_if(factorial_attribute_order, "NANANANANANANA")
    ) %>%
    select(-c(FA11x01:FA11x07))
  
  # Factorial domain order
  df <- df %>%
    unite("factorial_domain_order", FA20x01:FA20x03, sep = "", remove = TRUE, na.rm = FALSE) %>%
    mutate(
      factorial_domain_order = na_if(factorial_domain_order, "NANANA")
    )
  
  return(df)
}

#df <- combine_factorial_variables(df)





# 6. Vignette parsing ----

create_vignette_variables <- function(df){
  
  df %>%
    group_by(id) %>%
    mutate(across(
      starts_with("vignette_n"),
      ~ ifelse(grepl("^sub", QUESTNNR),
               first(.[QUESTNNR == "base"]),
               .)
    )) %>%
    ungroup() 
    
  
}


# 7. Time variables ----

create_times <- function(df){
  
  df %>%
    mutate(
      starttime = as.POSIXct(STARTED),
      endtime = as.POSIXct(LASTDATA),
      totaltime_seconds = as.numeric(difftime(endtime, starttime, units = "secs")),
      totaltime_minutes = totaltime_seconds / 60
    )
  
}

# 8. Country and language ----

create_country_language <- function(df){
  
  df %>%
    mutate(
      country = case_when(
        LANGUAGE == "eng" & project == "emas-us" ~ "US",
        LANGUAGE == "eng" ~ "UK",
        LANGUAGE == "qac" ~ "Ireland",
        LANGUAGE == "qaa" ~ "Netherlands",
        LANGUAGE %in% c("fre", "dut") ~ "Belgium",
        LANGUAGE %in% c("gsw", "qab") ~ "Switzerland",
        LANGUAGE == "cze" ~ "Czechia",
        LANGUAGE == "hun" ~ "Hungary",
        LANGUAGE == "spa" ~ "Spain",
        LANGUAGE == "ger" ~ "Germany",
        TRUE ~ NA_character_
      ),
      
      language = case_when(
        LANGUAGE %in% c("eng", "qac") ~ "English",
        LANGUAGE %in% c("dut", "qaa") ~ "Dutch",
        LANGUAGE == "fre" ~ "French",
        LANGUAGE == "gsw" ~ "Swiss-German",
        LANGUAGE == "qab" ~ "French",
        LANGUAGE == "cze" ~ "Czech",
        LANGUAGE == "hun" ~ "Hungarian",
        LANGUAGE == "spa" ~ "Spanish",
        LANGUAGE == "ger" ~ "German",
        TRUE ~ NA_character_
      )
    )
  
}

# Run functions ----

df <- df %>%
  create_ids() %>%                # 1
  create_questionnaire_meta() %>% # 2
  combine_device_vars() %>%       # 3
  drop_empty_rows() %>% 
  create_attention_check() %>%
  propagate_attention_check %>% # 4
  copy_attention_variables() %>% 
  create_factorial_quality() %>%  # 5
  adjust_factorial_order() %>%    # 6
  process_factorial_attributes() %>% # 7
  combine_factorial_variables() %>%  # 8
  create_vignette_variables() %>%    # 9
  create_times() %>%                 # 10
  create_country_language()          # 11


# Recode existing variables ----



# Experimental groups ----


combine_exp_group_iat <- function(df) {
  # Columns to combine
  cols <- c("IT03", paste0("IT", 10:17))
  
  # Ensure character
  df[cols] <- lapply(df[cols], as.character)
  
  # Vectorized coalesce
  df$exp_group_iat <- do.call(dplyr::coalesce, df[cols])
  
  # Remove original columns
  df <- df %>% select(-all_of(cols))
  
  df
}


df <- df %>% 
  combine_exp_group_iat()

df <- df %>%
  mutate(exp_group_iat = case_when(
    # US recoding
    country == "US" & exp_group_iat %in% c(7, "07") ~ 2,
    country == "US" & exp_group_iat %in% c(8, "08") ~ 3,
    country == "US" & exp_group_iat %in% c(9, "09") ~ 5,
    country == "US" & exp_group_iat %in% c(10) ~ 6,
    
    # Czechia and Hungary recoding
    country %in% c("Czechia", "Hungary") & exp_group_iat == 4 ~ 7,
    country %in% c("Czechia", "Hungary") & exp_group_iat == 5 ~ 8,
    country %in% c("Czechia", "Hungary") & exp_group_iat == 6 ~ 9,
    
    # All other values remain unchanged
    TRUE ~ as.numeric(exp_group_iat)
  ))


 # Create list group variable
library(dplyr)

combine_list_group <- function(df) {
  # Columns to coalesce
  list_cols <- c("LI16", paste0("LI2", 1:8))  # LI16, LI21 to LI28
  
  # Ensure character type first
  df <- df %>%
    mutate(across(all_of(list_cols), as.character)) %>%
    mutate(list_group = coalesce(!!!rlang::syms(list_cols))) %>%  # coalesce safely
    select(-all_of(c("LI16", "LI16_CP", paste0("LI2", 1:8), paste0("LI2", 1:8, "_CP"))))  # drop original safely
  
  return(df)
}

# Usage
df <- combine_list_group(df)




library(dplyr)
library(tidyr)
library(stringr)

combine_list_items <- function(df) {
  
  # Define the mapping of new names to original columns
  list_items <- list(
    list_item_order_childcare_focal = paste0("LI01x", sprintf("%02d", 1:4)),
    list_item_order_housing_focal  = paste0("LI02x", sprintf("%02d", 1:4)),
    list_item_order_employment_focal = paste0("LI03x", sprintf("%02d", 1:4)),
    list_item_order_childcare_control = paste0("LI04x", sprintf("%02d", 1:3)),
    list_item_order_housing_control = paste0("LI05x", sprintf("%02d", 1:3)),
    list_item_order_employment_control = paste0("LI06x", sprintf("%02d", 1:3))
  )
  
  for(newname in names(list_items)) {
    df <- df %>%
      unite(!!newname, all_of(list_items[[newname]]), sep = "", remove = TRUE, na.rm = FALSE) %>%
      mutate(
        # Use .data pronoun to safely reference column
        !!newname := ifelse(.data[[newname]] %in% c("NANANANA", "NANANA"), NA, .data[[newname]])
      ) %>%
      # Remove CP columns if present
      select(-matches(paste0("^", str_sub(newname, 4, 5), "_CP$")), everything())
  }
  
  return(df)
}
df <- df %>% 
  combine_list_items()


#backup saving

backup <- df



df <- backup







# Adjust redirect variable and create status
process_redirect_status <- function(df) {
  df %>%
    mutate(
      redirect = case_when(
        lastpage == 32 & is.na(redirect) ~ 1,
        questionnaire_type == "base" & is.na(redirect) ~ 7,
        TRUE ~ as.numeric(redirect)
      ),
      
      redirect = factor(
        redirect,
        levels = 1:7,
        labels = c(
          "Complete",
          "No consent",
          "Screen out",
          "Attention check fail",
          "Speeder",
          "Quota full",
          "Dropped out"
        )
      ),
      
      status = if_else(
        redirect == "Dropped out",
        paste0("Dropped out at page ", lastpage),
        as.character(redirect)
      )
    ) %>%
    select(-c(FA21x01:FA23x02), -ends_with("_CP"))
}

df <- df %>% 
  process_redirect_status()





# Adjust redirect for US

df <- df %>% 
  mutate(redirect = case_when(
    country=='US' & STATUS == 'screenout' ~ 'Screen out',
    country=='US' & STATUS == 'quota full' ~ 'Quota full',
    .default =  redirect
  ))





# Flag nonsensical open text responses ----

clean_text <- function(x) {
  
  if (is.na(x)) return(NA_character_)
  
  x %>%
    str_to_lower() %>%
    str_squish()
  
}

flag_nonsense <- function(text) {
  
  if (is.na(text))
    return(NA)
  
  txt <- clean_text(text)
  
  if (txt == "")
    return(TRUE)
  
  # Basic statistics
  n_words <- str_count(txt, "\\S+")
  n_chars <- nchar(txt)
  
  # Character composition
  letters <- str_count(txt, "\\p{L}")
  vowels  <- str_count(txt, "[aeiouáàäâãåéèëêíìïîóòöôõúùüûýÿæøœAEIOUÁÀÄÂÃÅÉÈËÊÍÌÏÎÓÒÖÔÕÚÙÜÛÝŸÆØŒ]")
  vowel_ratio <- ifelse(letters > 0, vowels / letters, 0)
  
  # Heuristics
  very_short <- n_words == 1 & n_chars <= 3
  
  repeated_chars <-
    str_detect(txt, "(.)\\1{4,}")
  
  long_consonant_run <-
    str_detect(txt,
               "[bcdfghjklmnpqrstvwxyz]{8,}",
               negate = FALSE)
  
  mostly_symbols <-
    letters / max(n_chars, 1) < 0.3
  
  all_caps <-
    str_detect(text, "^[A-Z\\s]+$") &
    n_chars > 6
  
  random_keyboard <-
    str_detect(txt,
               "(qwerty|asdf|zxcv|hjkl|poiuy|lkjhg)"
    )
  
  # 1. EMOJI / PLACEHOLDER ARTIFACTS
  placeholder_noise <- str_detect(txt, "\\{EM_[A-Z_]+\\}")
  
  # 2. ENCODING GARBAGE (mojibake / broken UTF)
  encoding_noise <- str_detect(txt, "ï|�|Â|Ã")
  
  # 3. VERY SHORT RANDOM STRINGS 
  short_gibberish <-
    str_detect(txt, "^[a-z]{1,2}$") |
    str_detect(txt, "^[a-z]{3,6}$") & !str_detect(txt, "^(no|ok|ja|nee|si)$")
  
  
  valid_short <- c(
    "no", "none", "ok", "okay",
    "nee", "nein", "non", "nemám",
    "nincs", "geen", "ninguno", "ras",
    "nem", "bon", "nic", "yes"
  )
  
  if (txt %in% valid_short)
    return(FALSE)
  
  # Score
  score <-
    very_short +
    repeated_chars +
    long_consonant_run +
    mostly_symbols +
    all_caps +
    random_keyboard +
    (vowel_ratio < 0.15) +
    placeholder_noise +
    encoding_noise +
    short_gibberish
  
  score >= 2
  
}

df <- df %>%
  mutate(
    nonsense_comments = map_lgl(comments, flag_nonsense),
    nonsense_topic    = map_lgl(survey_topic, flag_nonsense)
  )

df <- df %>%
  mutate(
    open_text_flag = case_when(
      nonsense_comments %in% TRUE | nonsense_topic %in% TRUE ~ TRUE,
      is.na(nonsense_comments) & is.na(nonsense_topic) ~ NA,
      TRUE ~ FALSE
    )
  )




# Recoding 10 point scales ----


clean_minus_codes <- function(x) {
  x <- x - 1                   # Subtract 1 from all values
  x[x == -2]  <- -1            # Replace -2 with -1
  x[x == -10] <- -9             # Replace -10 with -9
  return(x)
}

# Apply to multiple columns
df <- df %>%
  mutate(
    religiosity = clean_minus_codes(religiosity),
    feeling_thermometer = clean_minus_codes(feeling_thermometer),
    factorial_preference = clean_minus_codes(factorial_preference),
    left_right = clean_minus_codes(left_right),
    same_sex_marriage = clean_minus_codes(same_sex_marriage),
    list_childcare_focal = clean_minus_codes(as.numeric(list_childcare_focal)),
    list_housing_focal = clean_minus_codes(as.numeric(list_housing_focal)),
    list_employment_focal = clean_minus_codes(as.numeric(list_employment_focal)),
    list_childcare_control = clean_minus_codes(as.numeric(list_childcare_control)),
    list_housing_control = clean_minus_codes(as.numeric(list_housing_control)),
    list_employment_control = clean_minus_codes(as.numeric(list_employment_control))
  )

# Recode activity and civil_status from SoSci order to questionnaire order ----
# SoSci SD13: 1 employed, 10 self-employed, 2 education, 3 unemployed looking,
#   4 unemployed not looking, 5 sick/disabled, 6 retired, 7 community/military,
#   8 housework, 9 other
# SoSci SD15: 1 single, 5 relationship, 2 married, 3 divorced, 4 widowed

df <- df %>%
  mutate(
    activity = case_match(
      as.numeric(activity),
      1  ~ 1,   # in paid work (employed)
      10 ~ 2,   # in paid work (self-employed)
      2  ~ 3,   # in education
      3  ~ 4,   # unemployed, actively looking
      4  ~ 5,   # unemployed, not actively looking
      5  ~ 6,   # permanently sick or disabled
      6  ~ 7,   # retired
      7  ~ 8,   # community or military service
      8  ~ 9,   # housework, looking after others
      9  ~ 10,  # other
      .default = as.numeric(activity)  # keeps -1, -2, -9
    ),
    civil_status = case_match(
      as.numeric(civil_status),
      1 ~ 1,  # single
      5 ~ 2,  # in a relationship, not married
      2 ~ 3,  # married
      3 ~ 4,  # divorced
      4 ~ 5,  # widowed
      .default = as.numeric(civil_status)  # keeps -1, -9
    )
  )


#backup saving

backup <- df



df <- backup


# Recode device ----
df <- df %>% 

  mutate(device = case_when(
    device == 1 ~ 1,
    device == 3 ~ 3,
    device == 5 ~ 2,
    TRUE ~ NA_real_
  ))


df <- df %>% 
  mutate(lastpage = as.numeric(lastpage))

# Create respondent quality measures ----
process_quality_measures <- function(df) {
  
  df <- df %>%
    group_by(panel_id) %>%
    arrange(starttime, .by_group = TRUE) %>%
    
    # Assign attempt number and total attempts for base questionnaires only
    mutate(
      attempt_num = if_else(questionnaire_type == "base",
                            cumsum(questionnaire_type == "base"),
                            NA_integer_),
      total_attempt = if_else(questionnaire_type == "base",
                              max(cumsum(questionnaire_type == "base"), na.rm = TRUE),
                              NA_integer_)
    ) %>%
    

    # Flag if a previous base attempt reached page 8 or further
    mutate(
      additional_attempt = if_else(
        questionnaire_type == "base" &
          cummax(
            lag(if_else(
              questionnaire_type == "base" & lastpage >= 8, 1L, 0L
            ), default = 0L)
          ) == 1L,
        1L,
        if_else(questionnaire_type == "base", 0L, NA_integer_)
      )
    )%>%
    
    # Multiple completions (base only)
    mutate(
      multiple_complete = if_else(
        questionnaire_type == "base",
        sum(redirect == "Complete", na.rm = TRUE) > 1,
        NA
      )
    ) %>%
    
    # Completion difference from previous attempt (base only)
    mutate(
      completion_difference = if_else(
        questionnaire_type == "base",
        lastpage - lag(lastpage),
        NA_real_
      )
    ) %>%
    
    # New: multiple attempts past p8 (base only)
    mutate(
      multiple_attempts = if_else(
        questionnaire_type == "base",
        as.integer(sum(lastpage >= 8, na.rm = TRUE) >= 2),
        NA_integer_
      )
    ) %>%
    
    ungroup()
  
  return(df)
}

df <- df %>% 
  process_quality_measures()

#Adjust jewish factorials
df <- df %>%
  mutate(factorial_religion = ifelse(
    questionnaire_type == "factorial_jewish" & factorial_religion == 1,
    4,
    factorial_religion
  ))


# Postcodes coding ----

# Recode postcode and postcode non-disclosure
df <- df %>%
  mutate(
    postcode_prefer_not_to_say = case_when(
      is.na(SD06) ~ NA_integer_,
      SD06 == -1  ~ 1L,
      SD06 == -9  ~ NA_integer_,
      TRUE        ~ 0L
    ),
    postcode = case_when(
      SD06 == 1 ~ as.character(SD06_01),
      SD06 == 2 ~ as.character(SD06_02),
      TRUE ~ NA_character_
    )
  ) %>%
  select(-SD06, -SD06_01, -SD06_02)





# ADD NUTS VERSION 2
# Eur NUTS Assignment----

add_nuts <- function(df) {
  
  #
  # Helper: Mode
  #
  
  mode_chr <- function(x) {
    x <- x[!is.na(x) & x != ""]
    
    if (length(x) == 0) return(NA_character_)
    
    ux <- unique(x)
    ux[which.max(tabulate(match(x, ux)))]
  }
  #
  # 1) Recode country + clean postcode
  #
  
  df <- df %>%
    mutate(
      iso2 = recode(
        as.character(country),
        "Czechia" = "CZ",
        "Germany" = "DE",
        "Hungary" = "HU",
        "Belgium" = "BE",
        "Ireland" = "IE",
        "Netherlands" = "NL",
        "Spain" = "ES",
        "Switzerland" = "CH",
        "UK" = "GB",
        "US" = "US",
        .default = NA_character_
      ),
      postcode_clean = na_if(
        gsub("[^A-Z0-9]", "", toupper(as.character(postcode))),
        ""
      ),
      ,
      postcode_match = case_when(
        iso2 == "IE" ~ substr(postcode_clean, 1, 3),
        TRUE ~ postcode_clean
      )
    )
  
  #
  # 2) Identify countries in input data
  #
  
  countries_in_data <- df %>%
    distinct(iso2) %>%
    filter(!is.na(iso2)) %>%
    pull(iso2)
  
  #
  # 3) Load and prepare Eurostat TERCET crosswalk
  #
  
  xwalk_db <- read_csv2(
    "eu_postcodes/PCODE_2025_NUTS-2024_v2.0.csv",
    show_col_types = FALSE,
    col_types = cols(
      NUTS3 = col_character(),
      CODE = col_character()
    )
  ) %>%
    clean_names() %>%
    transmute(
      nuts3_code = gsub("'", "", nuts3),
      postcode = gsub(
        "[^A-Z0-9]", "",
        toupper(gsub("'", "", code))
      ),
      iso2 = substr(nuts3_code, 1, 2)
    ) %>%
    filter(
      !is.na(postcode),
      postcode != "",
      !is.na(nuts3_code),
      nuts3_code != ""
    ) %>%
    distinct(iso2, postcode, .keep_all = TRUE) %>%
    filter(iso2 %in% countries_in_data)
  
  #
  # 4) Netherlands PC4 fallback
  #
  
  nl_pc4_lookup <- xwalk_db %>%
    filter(iso2 == "NL") %>%
    mutate(pc4 = substr(postcode, 1, 4)) %>%
    group_by(pc4) %>%
    summarise(
      nuts3_code_pc4 = mode_chr(nuts3_code),
      .groups = "drop"
    )
  
  #
  # 5) Join crosswalks
  #
  
  df_out <- df %>%
    
    # EU exact postcode match
    left_join(
      xwalk_db %>% rename(nuts3_eu = nuts3_code),
      by = c("iso2", "postcode_match" = "postcode")
    ) %>%
    
    # Netherlands PC4 fallback
    left_join(
      nl_pc4_lookup,
      by = c("postcode_match" = "pc4")
    ) %>%
    
    
    #
    # 6) Assign NUTS3 (exclude GB + US)
    #
    
    mutate(
      nuts3_code = case_when(
        iso2 %in% c("GB", "US") ~ NA_character_,
        iso2 == "NL" ~ coalesce(nuts3_eu, nuts3_code_pc4),
        TRUE ~ nuts3_eu
      )
    ) %>%
    
    #
    # 7) Derive higher NUTS levels
    #
    
    mutate(
      nuts2_code = if_else(
        !is.na(nuts3_code),
        substr(nuts3_code, 1, 4),
        NA_character_
      ),
      nuts1_code = if_else(
        !is.na(nuts3_code),
        substr(nuts3_code, 1, 3),
        NA_character_
      )
    ) %>%
    
    select(-nuts3_eu, -nuts3_code_pc4)
  
  return(df_out)
}


df <- add_nuts(df)


# US Country Assignment ----

add_us_county <- function(df, crosswalk_path) {
  
  library(dplyr)
  library(stringr)
  library(readxl)
  library(janitor)
  
    # 
  # 1) LOAD CROSSWALK
    # 
  crosswalk <- read_excel(crosswalk_path) %>%
    clean_names() %>%
    transmute(
      zip = str_pad(as.character(zip), 5, pad = "0"),
      county = county,
      tot_ratio = tot_ratio
    )
  
  # Reduce to dominant county per ZIP
  crosswalk_main <- crosswalk %>%
    group_by(zip) %>%
    slice_max(tot_ratio, n = 1, with_ties = FALSE) %>%
    ungroup()
  
    # 
  # 2) ADD ROW ID TO PRESERVE ALIGNMENT
    # 
  df <- df %>%
    mutate(row_id = row_number())
  
    # 
  # 3) FILTER US ROWS + CLEAN ZIPS
    # 
  df_us <- df %>%
    filter(iso2 == "US") %>%
    mutate(
      postcode_clean = toupper(gsub("[^0-9]", "", postcode)),
      zip5 = case_when(
        str_detect(postcode_clean, "^[0-9]{5}$") ~ postcode_clean,
        str_detect(postcode_clean, "^[0-9]{9}$") ~ substr(postcode_clean, 1, 5),
        TRUE ~ NA_character_
      )
    )
  
    # 
  # 4) JOIN TO CROSSWALK
    # 
  df_us <- df_us %>%
    left_join(crosswalk_main, by = c("zip5" = "zip")) %>%
    mutate(us_county = county) %>%
    select(row_id, us_county)
  
    # 
  # 5) MERGE BACK INTO FULL DATAFRAME
    # 
  df_out <- df %>%
    left_join(df_us, by = "row_id") %>%
    select(-row_id)
  
  return(df_out)
}


df <- add_us_county(
  df,
  "us_zipcodes/HUD-USPS ZIP Crosswalk/ZIP-County/ZIP_COUNTY_122024.xlsx"
)



# UK ITL V2 ----


# UK ITL Assignment ----

add_uk_itl <- function(df,
                       onspd_path,
                       lookup_path) {
  
  library(dplyr)
  library(stringr)
  library(readr)
  library(readxl)
  
  #
  # 1) LOAD DATA
  #
  
  ONSPD_UK <- read_csv(onspd_path, show_col_types = FALSE)
  lookup <- read_excel(lookup_path)
  
  #
  # 2) PREPARE ONSPD: OUTCODES AND POSTCODE SECTORS
  #
  
  ONSPD_UK <- ONSPD_UK %>%
    mutate(
      pcds_clean = str_to_upper(str_squish(pcds)),
      
      outcode = str_extract(
        pcds_clean,
        "^[A-Z]{1,2}[0-9][A-Z0-9]?"
      ),
      
      sector = if_else(
        str_detect(
          pcds_clean,
          "^[A-Z]{1,2}[0-9][A-Z0-9]?\\s+[0-9][A-Z]{2}$"
        ),
        str_replace(
          pcds_clean,
          "^([A-Z]{1,2}[0-9][A-Z0-9]?)\\s+([0-9])[A-Z]{2}$",
          "\\1\\2"
        ),
        NA_character_
      ),
      
      LAD23CD = oslaua
    )
  
  #
  # 3) PREPARE LAD -> ITL LOOKUP
  #
  
  itl_lookup <- lookup %>%
    distinct(LAU121CD, ITL121CD, ITL221CD, ITL321CD)
  
  ONSPD_geo <- ONSPD_UK %>%
    left_join(
      itl_lookup,
      by = c("itl" = "LAU121CD"),
      relationship = "many-to-one"
    )
  
  #
  # 4) FUNCTION TO BUILD MODAL GEOGRAPHICAL LOOKUPS
  #
  
  build_geo_lookup <- function(data, geo_column) {
    
    geo_dist <- data %>%
      filter(
        !is.na(.data[[geo_column]]),
        !is.na(ITL121CD)
      ) %>%
      group_by(
        across(all_of(c(
          geo_column,
          "ITL121CD",
          "ITL221CD",
          "ITL321CD"
        )))
      ) %>%
      summarise(n = n(), .groups = "drop") %>%
      rename(code = all_of(geo_column))
    
    # Modal ITL assignment
    # Identify modal ITL assignments and ties
    
    geo_mode <- geo_dist %>%
      group_by(code) %>%
      mutate(
        max_n = max(n),
        n_modal = sum(n == max_n),
        modal_tie = n_modal > 1
      ) %>%
      filter(n == max_n) %>%
      arrange(ITL121CD, ITL221CD, ITL321CD) %>%
      slice_head(n = 1) %>%
      ungroup() %>%
      transmute(
        code,
        ITL1 = ITL121CD,
        ITL2 = ITL221CD,
        ITL3 = ITL321CD,
        modal_tie,
        n_modal
      )
    
    # Uncertainty metrics
    geo_uncertainty <- geo_dist %>%
      group_by(code) %>%
      mutate(
        total = sum(n),
        p = n / total
      ) %>%
      summarise(
        entropy = -sum(p * log(p), na.rm = TRUE),
        dominant_share = max(p, na.rm = TRUE),
        
        
        # Number of distinct ITL areas
        n_ITL1 = n_distinct(ITL121CD),
        n_ITL2 = n_distinct(ITL221CD),
        n_ITL3 = n_distinct(ITL321CD),
        
        # Whether postcode geography crosses boundaries
        crosses_ITL1 = n_ITL1 > 1,
        crosses_ITL2 = n_ITL2 > 1,
        crosses_ITL3 = n_ITL3 > 1,
        
        .groups = "drop"
      )
    
    geo_mode %>%
      left_join(geo_uncertainty, by = "code")
  }
  
  #
  # 5) BUILD OUTCODE AND SECTOR LOOKUPS
  #
  
  outcode_lookup <- build_geo_lookup(
    ONSPD_geo,
    "outcode"
  ) %>%
    rename(outcode = code)
  
  sector_lookup <- build_geo_lookup(
    ONSPD_geo,
    "sector"
  ) %>%
    rename(sector = code)
  
  valid_outcodes <- unique(outcode_lookup$outcode)
  valid_sectors <- unique(sector_lookup$sector)
  
  #
  # 6) ADD ROW ID
  #
  
  df <- df %>%
    select(-any_of(c(
      "postcode_classification",
      "postcode_outcode_used",
      "postcode_sector_used",
      "ITL_assignment_level",
      "ITL1", "ITL2", "ITL3",
      "uk_entropy", "uk_dominant_share"
    ))) %>%
    mutate(.uk_itl_row_id = row_number())
  
  #
  # 7) FILTER UK BASE QUESTIONNAIRE
  #    PRESERVE ORIGINAL POSTCODE FORMATTING
  #
  
  df_uk <- df %>%
    filter(
      country == "UK",
      questionnaire_type == "base"
    ) %>%
    mutate(
      postcode_original = postcode,
      
      postcode_trimmed = str_trim(postcode_original),
      
      postcode_clean = str_to_upper(postcode_trimmed),
      
      postcode_clean = if_else(
        is.na(postcode_clean) |
          postcode_clean %in% c("", "-1", "-9"),
        NA_character_,
        postcode_clean
      ),
      
      postcode_compact = str_remove_all(
        postcode_clean,
        "\\s+"
      ),
      
      has_internal_space = str_detect(
        postcode_original,
        "\\S\\s+\\S"
      ),
      
      has_trailing_space = str_detect(
        postcode_original,
        "\\s+$"
      ),
      
      explicit_sector = !is.na(postcode_clean) &
        has_internal_space &
        str_detect(
          postcode_clean,
          "^[A-Z]{1,2}[0-9][A-Z0-9]?\\s+[0-9]$"
        ),
      
      is_valid_outcode = postcode_compact %in% valid_outcodes,
      
      is_valid_sector = postcode_compact %in% valid_sectors,
      
      candidate_outcode = str_sub(
        postcode_compact, 1, -2
      )
    )
  
  #
  # 8) CLASSIFY POSTCODE RESPONSES
  #
  
  df_uk <- df_uk %>%
    mutate(
      postcode_classification = case_when(
        
        is.na(postcode_clean) ~ "No postcode entry",
        
        explicit_sector & is_valid_sector ~
          "Explicit sector",
        
        explicit_sector ~
          "Unrecognised explicit sector",
        
        has_trailing_space & is_valid_outcode ~
          "Outward code only",
        
        is_valid_outcode & is_valid_sector ~
          "Ambiguous: both",
        
        is_valid_outcode ~
          "Outward code only",
        
        is_valid_sector &
          candidate_outcode %in% valid_outcodes ~
          "Inferred sector only",
        
        TRUE ~ "Unclassified"
      )
    )
  
  #
  # 9) DETERMINE GEOGRAPHICAL LOOKUP TO USE
  #
  
  df_uk <- df_uk %>%
    mutate(
      
      # Outward code used for assignment or fallback
      postcode_outcode_used = case_when(
        
        postcode_classification %in% c(
          "Ambiguous: both",
          "Outward code only"
        ) ~ postcode_compact,
        
        postcode_classification %in% c(
          "Explicit sector",
          "Inferred sector only",
          "Unrecognised explicit sector"
        ) ~ candidate_outcode,
        
        TRUE ~ NA_character_
      ),
      
      # Sector used for sector-based assignment
      postcode_sector_used = case_when(
        
        postcode_classification %in% c(
          "Explicit sector",
          "Inferred sector only"
        ) ~ postcode_compact,
        
        TRUE ~ NA_character_
      )
    )
  
  #
  # 10) JOIN OUTCODE ITL ASSIGNMENTS
  #
  
  df_uk <- df_uk %>%
    left_join(
      outcode_lookup %>%
        select(
          outcode,
          ITL1, ITL2, ITL3,
          entropy,
          dominant_share,
          n_ITL1, n_ITL2, n_ITL3,
          crosses_ITL1, crosses_ITL2, crosses_ITL3,
          modal_tie,
          n_modal
        ) %>%
        rename(
          outcode_ITL1 = ITL1,
          outcode_ITL2 = ITL2,
          outcode_ITL3 = ITL3,
          outcode_entropy = entropy,
          outcode_dominant_share = dominant_share,
          outcode_n_ITL1 = n_ITL1, 
          outcode_n_ITL2 = n_ITL2, 
          outcode_n_ITL3 = n_ITL3,
          outcode_crosses_ITL1 = crosses_ITL1, 
          outcode_crosses_ITL2 = crosses_ITL2, 
          outcode_crosses_ITL3 = crosses_ITL3,
          outcode_modal_tie = modal_tie,
          outcode_n_modal = n_modal
        ),
      by = c("postcode_outcode_used" = "outcode")
    )
  
  #
  # 11) JOIN SECTOR ITL ASSIGNMENTS
  #
  
  df_uk <- df_uk %>%
    left_join(
      sector_lookup %>%
        select(
          sector,
          ITL1, ITL2, ITL3,
          entropy,
          dominant_share,
          n_ITL1, n_ITL2, n_ITL3,
          crosses_ITL1, crosses_ITL2, crosses_ITL3,
          modal_tie,
          n_modal
        ) %>%
        rename(
          sector_ITL1 = ITL1,
          sector_ITL2 = ITL2,
          sector_ITL3 = ITL3,
          sector_entropy = entropy,
          sector_dominant_share = dominant_share,
          sector_n_ITL1= n_ITL1, 
          sector_n_ITL2= n_ITL2, 
          sector_n_ITL3= n_ITL3,
          sector_crosses_ITL1 = crosses_ITL1, 
          sector_crosses_ITL2 = crosses_ITL2, 
          sector_crosses_ITL3 = crosses_ITL3,
          sector_modal_tie = modal_tie,
          sector_n_modal = n_modal
        ),
      by = c("postcode_sector_used" = "sector")
    )
  
  #
  # 12) ASSIGN FINAL ITL CODES
  #
  
  df_uk <- df_uk %>%
    mutate(
      
      # Use sector if its ITL assignment is available.
      # Otherwise, fall back to the outward code.
      
      use_sector = !is.na(sector_ITL1) &
        postcode_classification %in% c(
          "Explicit sector",
          "Inferred sector only"
        ),
      
      ITL1 = if_else(
        use_sector, sector_ITL1, outcode_ITL1
      ),
      
      ITL2 = if_else(
        use_sector, sector_ITL2, outcode_ITL2
      ),
      
      ITL3 = if_else(
        use_sector, sector_ITL3, outcode_ITL3
      ),
      
      # Record the source of the final assignment
      
      ITL_assignment_level = case_when(
        
        postcode_classification == "Ambiguous: both" ~
          "Outward code (assumed)",
        
        use_sector &
          postcode_classification == "Explicit sector" ~
          "Explicit sector",
        
        use_sector &
          postcode_classification == "Inferred sector only" ~
          "Inferred sector",
        
        !is.na(ITL1) &
          postcode_classification %in% c(
            "Explicit sector",
            "Inferred sector only",
            "Unrecognised explicit sector"
          ) ~
          "Outward code (fallback)",
        
        !is.na(ITL1) ~ "Outward code",
        
        TRUE ~ "No ITL assignment"
      ),
      
      # Corresponding uncertainty metric
      
      uk_entropy = if_else(
        use_sector,
        sector_entropy,
        outcode_entropy
      ),
      
      uk_dominant_share = if_else(
        use_sector,
        sector_dominant_share,
        outcode_dominant_share
      ),
      
      # Number of ITL areas associated with
      # the postcode geography actually used
      
      uk_n_ITL1 = if_else(
        use_sector,
        sector_n_ITL1,
        outcode_n_ITL1
      ),
      
      uk_n_ITL2 = if_else(
        use_sector,
        sector_n_ITL2,
        outcode_n_ITL2
      ),
      
      uk_n_ITL3 = if_else(
        use_sector,
        sector_n_ITL3,
        outcode_n_ITL3
      ),
      
      # Respondent-level geographical ambiguity
      
      uk_ambiguous_ITL1 = uk_n_ITL1 > 1,
      uk_ambiguous_ITL2 = uk_n_ITL2 > 1,
      uk_ambiguous_ITL3 = uk_n_ITL3 > 1,
      
      uk_modal_tie = if_else(
        use_sector,
        sector_modal_tie,
        outcode_modal_tie
      ),
      
      uk_n_modal = if_else(
        use_sector,
        sector_n_modal,
        outcode_n_modal
      )
      
    ) %>%
    select(
      .uk_itl_row_id,
      postcode_classification,
      postcode_outcode_used,
      postcode_sector_used,
      ITL1, ITL2, ITL3,
      ITL_assignment_level,
      uk_entropy,
      uk_dominant_share,
      uk_n_ITL1,
      uk_n_ITL2,
      uk_n_ITL3,
      uk_ambiguous_ITL1,
      uk_ambiguous_ITL2,
      uk_ambiguous_ITL3,
      uk_modal_tie,
      uk_n_modal
      
    )
  
  #
  # 13) MERGE BACK INTO FULL DATASET
  #
  
  df_out <- df %>%
    left_join(
      df_uk,
      by = ".uk_itl_row_id"
    ) %>%
    select(-.uk_itl_row_id)
  
  return(df_out)
}

df <- add_uk_itl(
  df,
  onspd_path = "uk_postcodes/Data/ONSPD_FEB_2024_UK.csv",
  lookup_path = "uk_postcodes/Documents/LAD23_LAU121_ITL321_ITL221_ITL121_UK_LU.xlsx"
)





# UK NUTS 2021 ASSIGNMENT ----

add_uk_nuts <- function(df,
                        crosswalk_path,
                        crosswalk_postcode_col = "postcode",
                        crosswalk_nuts3_col = "nuts3_code",
                        postcode_col = "postcode",
                        country_col = "country",
                        debug = TRUE) {
  
  library(dplyr)
  library(stringr)
  library(readr)
  library(readxl)
  library(tibble)
  
#
  # DEBUGGING HELPERS
#
  
  log_msg <- function(...) {
    if (debug) message(...)
  }
  
  log_stage <- function(stage) {
    log_msg("\n========================================")
    log_msg("STAGE: ", stage)
    log_msg("========================================")
  }
  
  log_count <- function(label, x) {
    log_msg(label, ": ", x)
  }
  
  # Track the current stage so errors are easier to locate.
  current_stage <- "Function initialisation"
  
  log_stage(current_stage)
  
#
  # 1. CLEAN EXISTING OUTPUT VARIABLES
#
  
  current_stage <- "Cleaning previous output variables"
  log_stage(current_stage)
  
  # Remove outputs from a previous run to prevent
  # left_join() from creating .x and .y suffixes.
  
  output_columns <- c(
    "uk_nuts1_code",
    "uk_nuts2_code",
    "uk_nuts3_code",
    "uk_nuts_assignment_level",
    "uk_nuts_entropy",
    "uk_nuts_dominant_share",
    "uk_nuts_n_NUTS1",
    "uk_nuts_n_NUTS2",
    "uk_nuts_n_NUTS3",
    "uk_nuts_modal_tie",
    "uk_nuts_n_modal",
    "uk_nuts_ambiguous_NUTS1",
    "uk_nuts_ambiguous_NUTS2",
    "uk_nuts_ambiguous_NUTS3",
    "uk_nuts_postcode_classification",
    "uk_nuts_postcode_outcode_used",
    "uk_nuts_postcode_sector_used",
    "use_sector"
  )
  
  df <- df %>%
    select(-any_of(output_columns))
  
  if (!postcode_col %in% names(df)) {
    stop("Postcode column not found in survey data: ", postcode_col)
  }
  
  if (!country_col %in% names(df)) {
    stop("Country column not found in survey data: ", country_col)
  }
  
  log_count("Survey rows", nrow(df))
  log_count("Survey postcode column", postcode_col)
  log_count("Survey country column", country_col)
  
#
  # 2. LOAD CROSSWALK
#
  
  current_stage <- "Loading crosswalk"
  log_stage(current_stage)
  
  if (is.data.frame(crosswalk_path)) {
    
    uk_xwalk_raw <- crosswalk_path
    
  } else {
    
    ext <- tolower(tools::file_ext(crosswalk_path))
    
    if (ext %in% c("xlsx", "xls")) {
      
      uk_xwalk_raw <- read_excel(crosswalk_path)
      
    } else {
      
      uk_xwalk_raw <- read_delim(
        crosswalk_path,
        delim = ";",
        quote = "",
        col_types = cols(.default = col_character()),
        show_col_types = FALSE,
        trim_ws = TRUE
      )
    }
  }
  
  # Strip surrounding single quotes from column names.
  names(uk_xwalk_raw) <- names(uk_xwalk_raw) %>%
    str_remove("^'") %>%
    str_remove("'$")
  
  log_count("Crosswalk rows loaded", nrow(uk_xwalk_raw))
  
  log_msg("Crosswalk columns:")
  if (debug) print(names(uk_xwalk_raw))
  
  if (!crosswalk_postcode_col %in% names(uk_xwalk_raw)) {
    stop(
      "Crosswalk postcode column not found: ",
      crosswalk_postcode_col,
      ". Available columns: ",
      paste(names(uk_xwalk_raw), collapse = ", ")
    )
  }
  
  if (!crosswalk_nuts3_col %in% names(uk_xwalk_raw)) {
    stop(
      "Crosswalk NUTS3 column not found: ",
      crosswalk_nuts3_col,
      ". Available columns: ",
      paste(names(uk_xwalk_raw), collapse = ", ")
    )
  }
  
#
  # 3. PREPARE FULL POSTCODE CROSSWALK
#
  
  current_stage <- "Preparing full postcode crosswalk"
  log_stage(current_stage)
  
  uk_xwalk <- uk_xwalk_raw %>%
    transmute(
      postcode_full = str_to_upper(
        str_squish(
          str_remove(
            str_remove(
              as.character(.data[[crosswalk_postcode_col]]),
              "^'"
            ),
            "'$"
          )
        )
      ),
      
      nuts3_code = str_to_upper(
        str_trim(
          str_remove(
            str_remove(
              as.character(.data[[crosswalk_nuts3_col]]),
              "^'"
            ),
            "'$"
          )
        )
      )
    ) %>%
    mutate(
      postcode_full = str_remove_all(
        postcode_full,
        "\\s+"
      ),
      
      postcode_full = na_if(postcode_full, ""),
      nuts3_code = na_if(nuts3_code, ""),
      
      # Extract outcode and sector together.
      # This avoids accidentally absorbing the
      # inward sector digit into the outcode.
      
      outcode = str_match(
        postcode_full,
        "^([A-Z]{1,2}[0-9][A-Z0-9]?)([0-9])[A-Z]{2}$"
      )[, 2],
      
      sector = str_match(
        postcode_full,
        "^([A-Z]{1,2}[0-9][A-Z0-9]?)([0-9])[A-Z]{2}$"
      )[, 1] %>%
        str_remove("[A-Z]{2}$"),
      
      nuts2_code = if_else(
        !is.na(nuts3_code),
        substr(nuts3_code, 1, 4),
        NA_character_
      ),
      
      nuts1_code = if_else(
        !is.na(nuts3_code),
        substr(nuts3_code, 1, 3),
        NA_character_
      )
    ) %>%
    filter(
      !is.na(postcode_full),
      !is.na(outcode),
      !is.na(sector),
      !is.na(nuts3_code)
    ) %>%
    distinct(
      postcode_full,
      nuts3_code,
      .keep_all = TRUE
    )
  
  log_count("Valid crosswalk postcode records", nrow(uk_xwalk))
  log_count("Distinct full postcodes", n_distinct(uk_xwalk$postcode_full))
  log_count("Distinct outcodes", n_distinct(uk_xwalk$outcode))
  log_count("Distinct sectors", n_distinct(uk_xwalk$sector))
  log_count("Distinct NUTS3 regions", n_distinct(uk_xwalk$nuts3_code))
  
  if (nrow(uk_xwalk) == 0) {
    stop(
      "No valid crosswalk records remain after postcode cleaning. ",
      "Check the postcode and NUTS3 columns and their formatting."
    )
  }
  
  if (debug) {
    log_msg("Example crosswalk records:")
    print(head(uk_xwalk, 5))
  }
  
#
  # 4. BUILD MODAL GEOGRAPHICAL LOOKUPS
#
  
  current_stage <- "Building modal NUTS lookups"
  log_stage(current_stage)
  
  build_nuts_lookup <- function(data, geo_column) {
    
    geo_dist <- data %>%
      filter(!is.na(.data[[geo_column]])) %>%
      group_by(
        across(all_of(c(
          geo_column,
          "nuts3_code",
          "nuts2_code",
          "nuts1_code"
        )))
      ) %>%
      summarise(
        n = n_distinct(postcode_full),
        .groups = "drop"
      ) %>%
      rename(code = all_of(geo_column))
    
    geo_mode <- geo_dist %>%
      group_by(code) %>%
      mutate(
        max_n = max(n),
        n_modal = sum(n == max_n),
        modal_tie = n_modal > 1
      ) %>%
      filter(n == max_n) %>%
      arrange(nuts3_code) %>%
      slice_head(n = 1) %>%
      ungroup() %>%
      transmute(
        code,
        nuts3_code,
        nuts2_code,
        nuts1_code,
        modal_tie,
        n_modal
      )
    
    geo_uncertainty <- geo_dist %>%
      group_by(code) %>%
      mutate(
        total = sum(n),
        p = n / total
      ) %>%
      summarise(
        entropy = -sum(p * log(p), na.rm = TRUE),
        dominant_share = max(p, na.rm = TRUE),
        
        n_NUTS1 = n_distinct(nuts1_code),
        n_NUTS2 = n_distinct(nuts2_code),
        n_NUTS3 = n_distinct(nuts3_code),
        
        crosses_NUTS1 = n_NUTS1 > 1,
        crosses_NUTS2 = n_NUTS2 > 1,
        crosses_NUTS3 = n_NUTS3 > 1,
        
        .groups = "drop"
      )
    
    geo_mode %>%
      left_join(
        geo_uncertainty,
        by = "code"
      )
  }
  
  outcode_lookup <- build_nuts_lookup(
    uk_xwalk,
    "outcode"
  ) %>%
    rename(outcode = code)
  
  sector_lookup <- build_nuts_lookup(
    uk_xwalk,
    "sector"
  ) %>%
    rename(sector = code)
  
  valid_outcodes <- unique(outcode_lookup$outcode)
  valid_sectors <- unique(sector_lookup$sector)
  
  log_count("Outcode lookup rows", nrow(outcode_lookup))
  log_count("Sector lookup rows", nrow(sector_lookup))
  
  log_count(
    "Outcodes with tied modal assignments",
    sum(outcode_lookup$modal_tie)
  )
  
  log_count(
    "Sectors with tied modal assignments",
    sum(sector_lookup$modal_tie)
  )
  
#
  # 5. PREPARE SURVEY DATA
#
  
  current_stage <- "Preparing survey data"
  log_stage(current_stage)
  
  for (v in c("nuts1_code", "nuts2_code", "nuts3_code")) {
    if (!v %in% names(df)) {
      df[[v]] <- NA_character_
    }
  }
  
  df <- df %>%
    mutate(
      .uk_nuts_row_id = row_number(),
      
      .uk_nuts_is_uk = str_to_upper(
        str_trim(as.character(.data[[country_col]]))
      ) %in% c(
        "UK",
        "GB",
        "GBR",
        "UNITED KINGDOM"
      ),
      
      postcode_original = as.character(.data[[postcode_col]]),
      
      postcode_clean = str_to_upper(
        str_trim(postcode_original)
      ),
      
      postcode_clean = if_else(
        is.na(postcode_clean) |
          postcode_clean %in% c("", "-1", "-9"),
        NA_character_,
        postcode_clean
      ),
      
      postcode_compact = str_remove_all(
        postcode_clean,
        "\\s+"
      ),
      
      has_internal_space = str_detect(
        postcode_original,
        "\\S\\s+\\S"
      ),
      
      has_trailing_space = str_detect(
        postcode_original,
        "\\s+$"
      ),
      
      explicit_sector = !is.na(postcode_clean) &
        has_internal_space &
        str_detect(
          postcode_clean,
          "^[A-Z]{1,2}[0-9][A-Z0-9]?\\s+[0-9]$"
        ),
      
      is_valid_outcode =
        postcode_compact %in% valid_outcodes,
      
      is_valid_sector =
        postcode_compact %in% valid_sectors,
      
      candidate_outcode = str_sub(
        postcode_compact,
        1,
        -2
      )
    )
  
  log_count("UK survey records", sum(df$.uk_nuts_is_uk))
  log_count("Non-UK survey records", sum(!df$.uk_nuts_is_uk))
  
#
  # 6. CLASSIFY UK POSTCODE RESPONSES
#
  
  current_stage <- "Classifying UK postcode responses"
  log_stage(current_stage)
  
  df_uk <- df %>%
    filter(.uk_nuts_is_uk) %>%
    mutate(
      
      postcode_classification = case_when(
        
        is.na(postcode_clean) ~
          "No postcode entry",
        
        explicit_sector & is_valid_sector ~
          "Explicit sector",
        
        explicit_sector ~
          "Unrecognised explicit sector",
        
        has_trailing_space & is_valid_outcode ~
          "Outward code only",
        
        is_valid_outcode & is_valid_sector ~
          "Ambiguous: both",
        
        is_valid_outcode ~
          "Outward code only",
        
        is_valid_sector &
          candidate_outcode %in% valid_outcodes ~
          "Inferred sector only",
        
        TRUE ~ "Unclassified"
      ),
      
      postcode_outcode_used = case_when(
        
        postcode_classification %in% c(
          "Ambiguous: both",
          "Outward code only"
        ) ~ postcode_compact,
        
        postcode_classification %in% c(
          "Explicit sector",
          "Inferred sector only",
          "Unrecognised explicit sector"
        ) ~ candidate_outcode,
        
        TRUE ~ NA_character_
      ),
      
      postcode_sector_used = case_when(
        
        postcode_classification %in% c(
          "Explicit sector",
          "Inferred sector only"
        ) ~ postcode_compact,
        
        TRUE ~ NA_character_
      )
    )
  
  log_count("UK records selected", nrow(df_uk))
  
  if (debug) {
    log_msg("Postcode classification counts:")
    print(
      df_uk %>%
        count(postcode_classification, sort = TRUE)
    )
  }
  
#
  # 7. JOIN OUTCODE LOOKUP
#
  
  current_stage <- "Joining outcode lookup"
  log_stage(current_stage)
  
  df_uk <- df_uk %>%
    left_join(
      outcode_lookup %>%
        select(
          outcode,
          nuts1_code,
          nuts2_code,
          nuts3_code,
          entropy,
          dominant_share,
          n_NUTS1,
          n_NUTS2,
          n_NUTS3,
          modal_tie,
          n_modal
        ) %>%
        rename_with(
          ~ paste0("outcode_", .x),
          -outcode
        ),
      by = c("postcode_outcode_used" = "outcode")
    )
  
  log_count(
    "UK records matched to outcode lookup",
    sum(!is.na(df_uk$outcode_nuts3_code))
  )
  
#
  # 8. JOIN SECTOR LOOKUP
#
  
  current_stage <- "Joining sector lookup"
  log_stage(current_stage)
  
  df_uk <- df_uk %>%
    left_join(
      sector_lookup %>%
        select(
          sector,
          nuts1_code,
          nuts2_code,
          nuts3_code,
          entropy,
          dominant_share,
          n_NUTS1,
          n_NUTS2,
          n_NUTS3,
          modal_tie,
          n_modal
        ) %>%
        rename_with(
          ~ paste0("sector_", .x),
          -sector
        ),
      by = c("postcode_sector_used" = "sector")
    )
  
  log_count(
    "UK records matched to sector lookup",
    sum(!is.na(df_uk$sector_nuts3_code))
  )
  
#
  # 9. FINAL NUTS ASSIGNMENT
#
  
  current_stage <- "Creating final NUTS assignments"
  log_stage(current_stage)
  
  df_uk <- df_uk %>%
    mutate(
      
      use_sector = !is.na(sector_nuts3_code) &
        postcode_classification %in% c(
          "Explicit sector",
          "Inferred sector only"
        ),
      
      uk_nuts1_code = if_else(
        use_sector,
        sector_nuts1_code,
        outcode_nuts1_code
      ),
      
      uk_nuts2_code = if_else(
        use_sector,
        sector_nuts2_code,
        outcode_nuts2_code
      ),
      
      uk_nuts3_code = if_else(
        use_sector,
        sector_nuts3_code,
        outcode_nuts3_code
      ),
      
      uk_nuts_assignment_level = case_when(
        
        postcode_classification == "Ambiguous: both" ~
          "Outward code (assumed)",
        
        use_sector &
          postcode_classification == "Explicit sector" ~
          "Explicit sector",
        
        use_sector &
          postcode_classification == "Inferred sector only" ~
          "Inferred sector",
        
        !is.na(uk_nuts3_code) &
          postcode_classification %in% c(
            "Explicit sector",
            "Inferred sector only",
            "Unrecognised explicit sector"
          ) ~
          "Outward code (fallback)",
        
        !is.na(uk_nuts3_code) ~
          "Outward code",
        
        TRUE ~ "No NUTS assignment"
      ),
      
      uk_nuts_entropy = if_else(
        use_sector,
        sector_entropy,
        outcode_entropy
      ),
      
      uk_nuts_dominant_share = if_else(
        use_sector,
        sector_dominant_share,
        outcode_dominant_share
      ),
      
      uk_nuts_n_NUTS1 = if_else(
        use_sector,
        sector_n_NUTS1,
        outcode_n_NUTS1
      ),
      
      uk_nuts_n_NUTS2 = if_else(
        use_sector,
        sector_n_NUTS2,
        outcode_n_NUTS2
      ),
      
      uk_nuts_n_NUTS3 = if_else(
        use_sector,
        sector_n_NUTS3,
        outcode_n_NUTS3
      ),
      
      uk_nuts_modal_tie = if_else(
        use_sector,
        sector_modal_tie,
        outcode_modal_tie
      ),
      
      uk_nuts_n_modal = if_else(
        use_sector,
        sector_n_modal,
        outcode_n_modal
      ),
      
      uk_nuts_ambiguous_NUTS1 =
        uk_nuts_n_NUTS1 > 1,
      
      uk_nuts_ambiguous_NUTS2 =
        uk_nuts_n_NUTS2 > 1,
      
      uk_nuts_ambiguous_NUTS3 =
        uk_nuts_n_NUTS3 > 1
    )
  
  log_count(
    "UK records with NUTS3 assignment",
    sum(!is.na(df_uk$uk_nuts3_code))
  )
  
  log_count(
    "UK records using sector",
    sum(df_uk$use_sector, na.rm = TRUE)
  )
  
  log_count(
    "UK records using outcode",
    sum(!df_uk$use_sector & !is.na(df_uk$uk_nuts3_code))
  )
  
  log_count(
    "UK records with no NUTS3 assignment",
    sum(is.na(df_uk$uk_nuts3_code))
  )
  
  log_count(
    "UK records with tied modal assignment",
    sum(df_uk$uk_nuts_modal_tie, na.rm = TRUE)
  )
  
#
  # 10. SELECT OUTPUT VARIABLES
#
  
  current_stage <- "Selecting output variables"
  log_stage(current_stage)
  
  df_uk <- df_uk %>%
    select(
      .uk_nuts_row_id,
      
      # NUTS assignments
      uk_nuts1_code,
      uk_nuts2_code,
      uk_nuts3_code,
      
      # Assignment metadata
      starts_with("uk_nuts_"),
      
      # Postcode metadata
      postcode_classification,
      postcode_outcode_used,
      postcode_sector_used,
      use_sector
    ) %>%
    rename(
      uk_nuts_postcode_classification =
        postcode_classification,
      
      uk_nuts_postcode_outcode_used =
        postcode_outcode_used,
      
      uk_nuts_postcode_sector_used =
        postcode_sector_used
    )
  
  log_count("Columns in UK output", ncol(df_uk))
  
  required_output_columns <- c(
    ".uk_nuts_row_id",
    "uk_nuts1_code",
    "uk_nuts2_code",
    "uk_nuts3_code"
  )
  
  missing_columns <- setdiff(
    required_output_columns,
    names(df_uk)
  )
  
  if (length(missing_columns) > 0) {
    stop(
      "Expected output columns are missing: ",
      paste(missing_columns, collapse = ", ")
    )
  }
  
  log_msg("All required NUTS assignment columns are present.")
  
  if (debug) {
    print(
      df_uk %>%
        select(
          uk_nuts1_code,
          uk_nuts2_code,
          uk_nuts3_code
        ) %>%
        summarise(
          NUTS1 = sum(!is.na(uk_nuts1_code)),
          NUTS2 = sum(!is.na(uk_nuts2_code)),
          NUTS3 = sum(!is.na(uk_nuts3_code))
        )
    )
  }
  
#
  # 11. MERGE BACK INTO ORIGINAL DATA
#
  
  current_stage <- "Merging UK assignments into survey data"
  log_stage(current_stage)
  
  log_count("Rows in survey data", nrow(df))
  log_count("Rows in UK output", nrow(df_uk))
  
  df_out <- df %>%
    left_join(
      df_uk,
      by = ".uk_nuts_row_id"
    )
  
  log_count("Rows after final join", nrow(df_out))
  
  if (nrow(df_out) != nrow(df)) {
    stop(
      "Row count changed during final join. ",
      "Check whether .uk_nuts_row_id is unique in df_uk."
    )
  }
  
  # Populate generic NUTS variables for UK records.
  # Non-UK assignments from add_nuts() are retained.
  
  df_out <- df_out %>%
    mutate(
      nuts1_code = if_else(
        coalesce(.uk_nuts_is_uk, FALSE) &
          !is.na(uk_nuts1_code),
        uk_nuts1_code,
        nuts1_code
      ),
      
      nuts2_code = if_else(
        coalesce(.uk_nuts_is_uk, FALSE) &
          !is.na(uk_nuts2_code),
        uk_nuts2_code,
        nuts2_code
      ),
      
      nuts3_code = if_else(
        coalesce(.uk_nuts_is_uk, FALSE) &
          !is.na(uk_nuts3_code),
        uk_nuts3_code,
        nuts3_code
      )
    ) %>%
    select(
      -.uk_nuts_row_id,
      -.uk_nuts_is_uk,
      -any_of(c(
        "postcode_original",
        "postcode_clean",
        "postcode_compact",
        "has_internal_space",
        "has_trailing_space",
        "explicit_sector",
        "is_valid_outcode",
        "is_valid_sector",
        "candidate_outcode"
      ))
    )
  
#
  # 12. FINAL SUMMARY
#
  
  current_stage <- "Final summary"
  log_stage(current_stage)
  
  log_count("Final rows", nrow(df_out))
  
  log_count(
    "UK respondents with NUTS1",
    sum(
      df_out$country == "UK" &
        !is.na(df_out$uk_nuts1_code),
      na.rm = TRUE
    )
  )
  
  log_count(
    "UK respondents with NUTS2",
    sum(
      df_out$country == "UK" &
        !is.na(df_out$uk_nuts2_code),
      na.rm = TRUE
    )
  )
  
  log_count(
    "UK respondents with NUTS3",
    sum(
      df_out$country == "UK" &
        !is.na(df_out$uk_nuts3_code),
      na.rm = TRUE
    )
  )
  
  log_msg("\nUK NUTS assignment completed successfully.")
  
  return(df_out)
}





df <- add_uk_nuts(
  df,
  crosswalk_path = "eu_postcodes/pc2020_UK_NUTS-2021_v.3.0.csv",
  crosswalk_postcode_col = "CODE",
  crosswalk_nuts3_col = "NUTS3",
  debug = FALSE
)






#before_names <- names(three)
#after_names  <- names(df)

#setdiff(after_names, before_names)

#changed_vars <- names(three)[
#  sapply(names(three), function(v) {
#    !identical(three[[v]], df[[v]])
#  })
#]

#changed_vars


df %>%
  summarise(across(
    c(base_count, factorial_count, attention_count, jewish_count, factorial_error, country,
      multiple_complete, additional_attempt, attempt_num, questionnaire_type,
      panel_id, attention_count),
    ~sum(!is.na(.))
  ))


df %>%
  summarise(across(everything(), ~ sum(!is.na(.))))
