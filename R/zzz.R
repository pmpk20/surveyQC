.onAttach <- function(libname, pkgname) {
  packageStartupMessage(startup_message(pkgname))
}

#' Banner shown by `library(surveyQC)`: responses passing through the checks to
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
    "                         .-- keep",
    paste0("  responses -- checks --+-- review     surveyQC ", desc$Version),
    "                         '-- remove",
    "",
    desc$Title,
    "Docs: https://pmpk20.github.io/surveyQC/",
    "",
    if (length(cite)) strwrap(paste("Please cite:", cite[1]), width = 72),
    "Use citation(\"surveyQC\") for BibTeX."
  ), collapse = "\n")
}
