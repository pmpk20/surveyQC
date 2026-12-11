.onAttach <- function(libname, pkgname) {
  packageStartupMessage(startup_message(pkgname))
}

#' Banner shown by `library(surveyQC)`: logo-inspired answer rows marked
#' keep, review or remove, with the version, title and citation. The version,
#' title and citation are read from DESCRIPTION and inst/CITATION, so they stay current.
#' @noRd
startup_message <- function(pkgname = "surveyQC") {
  desc <- utils::packageDescription(pkgname)
  cite <- tryCatch(
    gsub("[_<>]", "", format(utils::citation(pkgname), style = "text")),
    error = function(e) NULL)
  paste(c(
    "",
    paste0("  surveyQC ", desc$Version, "   survey Quality Control"),
    "  [ ][x][ ][ ]  (+) keep",
    "  [x][x][x][x]  (?) review",
    "  [ ][ ][ ][x]  (x) remove",
    "",
    desc$Title,
    "Docs: https://pmpk20.github.io/surveyQC/",
    "",
    if (length(cite)) strwrap(paste("Please cite:", cite[1]), width = 72),
    "Use citation(\"surveyQC\") for BibTeX."
  ), collapse = "\n")
}
