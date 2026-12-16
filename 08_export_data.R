# 07_export_data

############################################
# 7. Export
############################################

dir.create("clean_data", showWarnings = FALSE)

write.csv(
  df,
  "clean_data/emas_numeric.csv",
  row.names = FALSE,
  na = ""
)













