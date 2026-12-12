#' Synthetic RHC example data
#'
#' Returns a small synthetic dataset with the structure of the yearly DBF
#' files distributed by INCA through IntegradorRHC, generated for examples
#' and tests. It contains no real patient records.
#'
#' @return A data frame with 200 rows and 8 variables:
#' \describe{
#'   \item{DTPRICON}{Year of first consultation at the hospital.}
#'   \item{UFUH}{State (UF) of the hospital unit.}
#'   \item{SEXO}{Sex code: 1 = male, 2 = female.}
#'   \item{IDADE}{Age in years.}
#'   \item{RACACOR}{Race/color code, following IBGE categories.}
#'   \item{ALCOOLIS}{Alcohol consumption code.}
#'   \item{TABAGISM}{Tobacco consumption code.}
#'   \item{LOCTUDET}{Primary tumor site, ICD-10 code.}
#' }
#' @export
#'
#' @examples
#' head(rhc_example())
rhc_example <- function() {
  path <- system.file("extdata", "rhc_example.csv", package = "INCADataBr")
  utils::read.csv(path, stringsAsFactors = FALSE)
}
