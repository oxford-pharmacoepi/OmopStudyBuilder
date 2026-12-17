studyStatusColors <- c(
  Created = "#6B7280",
  Started = "#0969DA",
  Active = "#9A6700",
  Complete = "#1A7F37",
  Published = "#8250DF",
  Suspended = "#CF222E"
)

normalizeStudyStatus <- function(status) {
  omopgenerics::assertCharacter(status, length = 1)
  status <- names(studyStatusColors)[match(tolower(status), tolower(names(studyStatusColors)))]
  omopgenerics::assertChoice(status, choices = names(studyStatusColors))
  status
}

writeStudyStatusBadge <- function(directory, status) {
  template <- readLines(system.file("templates", "study-status.svg", package = "OmopStudyBuilder"))
  badge <- whisker::whisker.render(template, list(
    STATUS = status,
    COLOR = unname(studyStatusColors[[status]])
  ))
  writeLines(badge, file.path(directory, "study-status.svg"))
}

#' Update a study's status badge
#'
#' Updates the local Study Status badge and its reference in the study's `README.md`.
#'
#' @param directory Path to the study directory containing `README.md`.
#' @param status New status: `Created`, `Started`, `Active`, `Complete`,
#'   `Published`, or `Suspended`.
#' @return The study directory, invisibly.
#' @export
#'
#' @examples
#' \dontrun{
#' library(OmopStudyBuilder)
#' updateStudyStatus(here::here("MyStudy"), "Active")
#' }
updateStudyStatus <- function(directory, status) {
  omopgenerics::assertCharacter(directory, length = 1)
  status <- normalizeStudyStatus(status)
  directory <- normalizePath(directory, mustWork = TRUE)
  readme <- file.path(directory, "README.md")
  if (!file.exists(readme)) {
    cli::cli_abort("No README.md found in study directory {.path {directory}}")
  }

  content <- readLines(readme, warn = FALSE)
  badge <- grep("study-status\\.svg", content)
  if (length(badge) != 1) {
    cli::cli_abort("Expected one Study Status badge in {.path {readme}}")
  }

  content[badge] <- paste0('<img src="study-status.svg" alt="Study Status: ', status, '">')
  writeLines(content, readme)
  writeStudyStatusBadge(directory, status)
  invisible(directory)
}
