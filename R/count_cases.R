#' Count cancer cases by variable
#'
#' Tabulates the number of records by one or more variables, which is the
#' basic operation behind most exploratory analyses of RHC data. Missing
#' values are reported as their own category instead of being silently
#' dropped, because several RHC variables have incomplete recording.
#'
#' @param data A data frame of RHC records, ideally processed with
#'   [process_rhc()] so categories carry labels.
#' @param ... Names of the variables to group by, as strings.
#' @param sort If `TRUE` (default), sort by decreasing number of cases.
#'
#' @return A data frame with the grouping variables, `n` (number of cases)
#'   and `percent` (percentage of the total).
#' @export
#'
#' @examples
#' processed <- process_rhc(rhc_example())
#' count_cases(processed, "SEXO")
#' count_cases(processed, "UFUH", "SEXO")
count_cases <- function(data, ..., sort = TRUE) {
  variables <- c(...)
  if (!is.data.frame(data)) {
    stop("`data` must be a data frame.", call. = FALSE)
  }
  if (length(variables) == 0) {
    stop("Inform at least one variable to group by.", call. = FALSE)
  }
  missing_variables <- setdiff(variables, names(data))
  if (length(missing_variables) > 0) {
    stop(
      "Variable(s) not found in `data`: ",
      paste(missing_variables, collapse = ", "),
      call. = FALSE
    )
  }

  grouped <- data[variables]
  for (variable in variables) {
    values <- as.character(grouped[[variable]])
    values[is.na(values)] <- "(missing)"
    grouped[[variable]] <- values
  }

  counts <- as.data.frame(
    table(grouped, dnn = variables),
    stringsAsFactors = FALSE
  )
  names(counts)[names(counts) == "Freq"] <- "n"
  counts <- counts[counts$n > 0, ]
  counts$percent <- 100 * counts$n / sum(counts$n)

  if (sort) {
    counts <- counts[order(-counts$n), ]
  }
  rownames(counts) <- NULL
  counts
}
