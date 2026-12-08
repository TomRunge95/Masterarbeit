check_tables <- function() {
  root <- normalizePath(".")
  work <- tempfile("regression-tables-")
  dir.create(file.path(work, "Skripte", "Analysen"), recursive = TRUE)
  dir.create(file.path(work, "Skripte", "Visualisierung"), recursive = TRUE)
  dir.create(file.path(work, "Daten"))
  on.exit({setwd(root); unlink(work, recursive = TRUE)})
  files <- c("Skripte/Analysen/reg_model_links.R", "Skripte/Analysen/reg_model_rechts.R",
             "Skripte/Visualisierung/Stargazer_Reg_Tabs.R",
             "Daten/df_links.RDATA", "Daten/df_rechts.RDATA")
  stopifnot(all(file.copy(file.path(root, files), file.path(work, files))))
  setwd(file.path(work, "Skripte", "Visualisierung"))
  env <- new.env(parent = globalenv())
  capture.output(sys.source("Stargazer_Reg_Tabs.R", envir = env), file = file.path(work, "output.txt"))
  tables <- list.files(pattern = "\\.tex$")
  stopifnot(length(tables) == 6L, all(file.info(tables)$size > 0))
  cat("Six regression tables generated successfully\n")
}
check_tables()
