#' Recode RHC categorical variables with labels
#'
#' Converts the coded categorical variables of a data frame returned by
#' [read_rhc()] into labelled factors, using the dictionary from
#' [rhc_dictionary()]. Variables that are not present are skipped, and
#' codes not found in the dictionary become `NA` with a warning.
#'
#' @param data A data frame of RHC records, as returned by [read_rhc()].
#' @param language Language of the labels: `"pt"` (Portuguese, default) or
#'   `"en"` (English).
#'
#' @return The same data frame, with the recoded variables as factors.
#' @export
#'
#' @examples
#' processed <- process_rhc(rhc_example())
#' table(processed$SEXO)
#'
#' processed_en <- process_rhc(rhc_example(), language = "en")
#' table(processed_en$SEXO)
process_rhc <- function(data, language = c("pt", "en")) {
  language <- match.arg(language)
  if (!is.data.frame(data)) {
    stop("`data` must be a data frame.", call. = FALSE)
  }

  dictionary <- rhc_dictionary()
  label_column <- paste0("label_", language)

  for (variable in unique(dictionary$variable)) {
    if (!variable %in% names(data)) {
      next
    }
    entries <- dictionary[dictionary$variable == variable, ]
    codes <- suppressWarnings(as.numeric(data[[variable]]))
    unknown <- setdiff(unique(codes[!is.na(codes)]), entries$code)
    if (length(unknown) > 0) {
      warning(
        "Unknown code(s) in `", variable, "`: ",
        paste(sort(unknown), collapse = ", "),
        ". They were converted to NA.",
        call. = FALSE
      )
    }
    data[[variable]] <- factor(
      codes,
      levels = entries$code,
      labels = entries[[label_column]]
    )
  }

  data
}
