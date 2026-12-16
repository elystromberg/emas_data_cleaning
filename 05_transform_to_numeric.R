# 05_transform_to_numeric
# Converts text variables to the numeric codes in the EMAS codebook.

# Text columns whose values are all numbers become numeric
# (the order codes stay text, as in the codebook)
is_numeric_like <- function(x) {
  is.character(x) && all(grepl("^-?[0-9]+(\\.[0-9]+)?$", x[!is.na(x)]))
}
keep_text <- c("factorial_attribute_order", "factorial_domain_order",
               grep("^list_item_order_", names(df), value = TRUE),
               "us_county", "nuts1_code", "nuts2_code", "nuts3_code",
               "ITL1", "ITL2", "ITL3")
num_vars  <- setdiff(names(df)[vapply(df, is_numeric_like, logical(1))], keep_text)
message("Converted to numeric: ", paste(num_vars, collapse = ", "))
df <- df %>% mutate(across(all_of(num_vars), as.numeric))

df <- df %>%
  mutate(birthyear = if_else(grepl("^[0-9]+$", birthyear),
                             as.numeric(birthyear), NA_real_))

codebook_subset <- list(
  redirect = list(
    levels = c("Complete", "No consent", "Screen out", "Attention check fail",
               "Speeder", "Quota full", "Dropped out"),
    codes  = 1:7),
  language = list(
    levels = c("Czech", "German", "Hungarian", "French", "English", "Dutch",
               "Spanish", "Swiss-German"),
    codes  = 1:8),
  country = list(
    levels = c("Czechia", "Germany", "Hungary", "Belgium", "Ireland", "Netherlands",
               "Spain", "Switzerland", "UK", "US"),
    codes  = 1:10),
  questionnaire_type = list(
    levels = c("base", "factorial", "factorial_attention", "factorial_jewish"),
    codes  = 1:4),
  postcode_classification = list(
    levels = c("Ambiguous: both", "Explicit sector", "Inferred sector only",
               "No postcode entry", "Outward code only", "Unclassified",
               "Unrecognised explicit sector"),
    codes  = 1:7),
  iat_device = list(
    levels = c("Computer", "Phone", "Tablet"),
    codes  = 1:3),
  iat_block_order = list(
    levels = c("GroupA", "GroupB"),
    codes  = 1:2)
)

recode_from_codebook <- function(x, levels, codes, name) {
  x <- as.character(x)
  unknown <- setdiff(unique(x), c(levels, NA))
  if (length(unknown) > 0)
    warning(name, ": values not in codebook (set to NA): ", paste(unknown, collapse = ", "))
  as.numeric(setNames(codes, levels)[x])
}

for (col in intersect(names(codebook_subset), names(df))) {
  cb <- codebook_subset[[col]]
  df[[col]] <- recode_from_codebook(df[[col]], cb$levels, cb$codes, col)
}

# Remaining TRUE/FALSE flags -> 0/1
df <- df %>% mutate(across(where(is.logical), as.integer))