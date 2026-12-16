# Runs the EMAS cleaning pipeline (scripts 01-08)
dir.create("clean_data", showWarnings = FALSE)

source("01_import_data.R")
source("02_rename_variables.R")
source("03_create_variables.R")
source("04_link_iat.R")
source("05_transform_to_numeric.R")
source("06_drop_and_order.R")
source("07_extending_data.R")
source("08_export_data.R")

writeLines(capture.output(sessionInfo()), "session_info.txt")