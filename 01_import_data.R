# 01_import_data

# Import csv

if (!requireNamespace("pacman", quietly = TRUE)) install.packages("pacman")
pacman::p_load(dplyr, tidyverse, stargazer, janitor, corrplot, haven, purrr, stringr, purrr)

files <- list.files("raw_data", pattern = "\\.csv$", full.names = TRUE)

get_col_types <- function(file) {
  project_id <- str_extract(basename(file), "data_[^_]+") %>%
    str_remove("^data_")
  
  df <- readr::read_delim(
    file,
    delim = "\t",
    locale = locale(encoding = "UTF-16LE"),
    quote = "\"",
    show_col_types = FALSE
  )
  
  tibble(
    project = project_id,
    file = basename(file),
    col = names(df),
    class = sapply(df, function(x) paste(class(x), collapse = ","))
  )
}

col_types_report <- map_dfr(files, get_col_types)

# Find columns with multiple classes across projects
problem_cols <- col_types_report %>%
  group_by(col) %>%
  summarize(classes = list(unique(class)), n_classes = n_distinct(class)) %>%
  filter(n_classes > 1)

# Show problem columns by project
problem_details <- col_types_report %>%
  filter(col %in% problem_cols$col) %>%
  arrange(col, project)

# Pivot to have projects as columns, classes as values
problem_wide <- problem_details %>%
  select(project, col, class) %>%
  pivot_wider(names_from = project, values_from = class)

problem_wide



# works


library(tidyverse)

# Columns that should be numeric
numeric_cols <- c(
  "FA06","FA06_CP","FA39","FA39_CP","FA40","FA40_CP","FA41","FA41_CP",
  "FA42","FA42_CP","FA43","FA43_CP","FA44","FA44_CP","FA45","FA45_CP",
  "FA46","FA46_CP","IC14","IC15","IT03","IT03_CP","IT10","IT10_CP",
  "IT11","IT11_CP","IT12","IT12_CP","IT13","IT13_CP","IT14","IT14_CP",
  "IT15","IT15_CP","IT16","IT16_CP","IT17","IT17_CP","LI16","LI16_CP",
  "LI21","LI21_CP","LI22","LI22_CP","LI23","LI23_CP","LI24","LI24_CP",
  "LI25","LI25_CP","LI26","LI26_CP","LI27","LI27_CP","LI28","LI28_CP",
  "TIME016","TIME020","TIME022","TIME028","TIME029"
)

# Columns that should be character
character_cols <- c(
  "SD05_04","SD06_01","SD06_02","SD07_05","SD19_04","STATUS"
)


files <- list.files("raw_data", pattern = "\\.csv$", full.names = TRUE)

read_and_tag <- function(file) {
  
  project_id <- str_extract(basename(file), "data_[^_]+") %>%
    str_remove("^data_")
  
  # Read all columns as character first
  df <- readr::read_delim(
    file,
    delim = "\t",
    locale = locale(encoding = "UTF-16LE"),
    quote = "\"",
    col_types = cols(.default = "c"),
    show_col_types = FALSE
  )
  
  # Coerce numeric columns
  df <- df %>%
    mutate(across(any_of(numeric_cols), as.numeric)) %>%
    mutate(across(any_of(character_cols), as.character)) %>%
    mutate(
      project = project_id,
      project_case = paste(project, CASE, sep = "_")
    )
  
  return(df)
}

merged_data <- map_dfr(files, read_and_tag)


# Save dataset

saveRDS(merged_data, "imported-data2.rds")



# Read data
df <- readRDS(file = "imported-data2.rds")
#df <- combined_df
df <- janitor::remove_empty(df, which = "cols")

# Remove rows where respondents never entered the survey (lastpage==0)


df <- df %>%
  filter(!(QUESTNNR == "base" & LASTPAGE == 0))

