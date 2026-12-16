# create logger ----
resultsFolder <- here("results")
if (!dir.exists(resultsFolder)) {
  dir.create(resultsFolder)
}

createLogFile(logFile = tempfile(pattern = "log_{date}_{time}"))
logMessage("LOG CREATED")

# run ----
source(here("cohorts", "instantiateCohorts.R"))
logMessage("Running PhenotypeDiagnostics")

diagnostics <- phenotypeDiagnostics(
  cohort = cdm$study_cohorts,
  databaseDiagnostics = list(),
  codelistDiagnostics = list(),
  cohortDiagnostics = list(),
  populationDiagnostics = list()
)

exportSummarisedResult(diagnostics,
  minCellCount = minCellCount,
  fileName = "phenotyper_results_{cdm_name}_{date}.csv",
  path = resultsFolder
)
logMessage("Finished")
