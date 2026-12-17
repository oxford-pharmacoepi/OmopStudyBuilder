test_that("study status updates accept case-insensitive values", {
  directory <- tempfile("study-status-")
  initStudy(directory, diagnostics = FALSE, study = FALSE)

  updateStudyStatus(directory, "active")

  readme <- readLines(file.path(directory, "README.md"))
  badge <- readLines(file.path(directory, "study-status.svg"))
  expect_true(any(grepl('alt="Study Status: Active"', readme, fixed = TRUE)))
  expect_true(any(grepl('fill="#9A6700"', badge, fixed = TRUE)))
  expect_error(updateStudyStatus(directory, "activee"), "choice")
})
