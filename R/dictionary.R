#' RHC variable dictionary
#'
#' Returns the dictionary of the main categorical variables of the Hospital
#' Cancer Registry (RHC) used by [process_rhc()] for recoding, based on the
#' official data dictionary distributed by INCA through IntegradorRHC.
#'
#' @return A data frame with one row per category and the columns
#'   `variable` (column name in the DBF files), `code` (stored code),
#'   `label_pt` (label in Portuguese) and `label_en` (label in English).
#' @export
#'
#' @examples
#' rhc_dictionary()
rhc_dictionary <- function() {
  data.frame(
    variable = c(
      rep("SEXO", 2),
      rep("RACACOR", 6),
      rep("ALCOOLIS", 6),
      rep("TABAGISM", 6)
    ),
    code = c(
      1, 2,
      1, 2, 3, 4, 5, 9,
      1, 2, 3, 4, 8, 9,
      1, 2, 3, 4, 8, 9
    ),
    label_pt = c(
      "Masculino", "Feminino",
      "Branca", "Preta", "Amarela", "Parda", "Ind\u00edgena",
      "Sem informa\u00e7\u00e3o",
      "Nunca", "Ex-consumidor", "Sim", "N\u00e3o avaliado",
      "N\u00e3o se aplica", "Sem informa\u00e7\u00e3o",
      "Nunca", "Ex-consumidor", "Sim", "N\u00e3o avaliado",
      "N\u00e3o se aplica", "Sem informa\u00e7\u00e3o"
    ),
    label_en = c(
      "Male", "Female",
      "White", "Black", "Asian", "Brown", "Indigenous", "No information",
      "Never", "Former consumer", "Yes", "Not assessed",
      "Not applicable", "No information",
      "Never", "Former consumer", "Yes", "Not assessed",
      "Not applicable", "No information"
    ),
    stringsAsFactors = FALSE
  )
}
