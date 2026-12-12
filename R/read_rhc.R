#' Read Hospital Cancer Registry DBF files
#'
#' Imports one or more yearly DBF files of the Hospital Cancer Registry
#' (RHC), as downloaded from the IntegradorRHC system maintained by INCA
#' (\url{https://irhc.inca.gov.br/RHCNet/}), and standardizes column names
#' (upper case) and the types of the main numeric variables.
#'
#' To download the files, open IntegradorRHC, choose "Tabulador Hospitalar"
#' and then "Download", select the database of all states and the years of
#' interest, and unzip the resulting archive. Files are named by year, for
#' example `rhc17.dbf`, `rhc18.dbf`.
#'
#' @param path Path to a DBF file, or a character vector of paths to
#'   combine several years into a single data frame.
#'
#' @return A data frame with the records of all files combined. Use
#'   [process_rhc()] to label the categorical variables.
#' @export
#'
#' @examples
#' # Synthetic example data shipped with the package
#' head(rhc_example())
#'
#' \dontrun{
#' rhc <- read_rhc(c("rhc17.dbf", "rhc18.dbf"))
#' rhc <- process_rhc(rhc)
#' }
read_rhc <- function(path) {
  if (!is.character(path) || length(path) == 0 || any(!nzchar(path))) {
    stop("`path` must be the path to one or more DBF files.", call. = FALSE)
  }
  missing_files <- path[!file.exists(path)]
  if (length(missing_files) > 0) {
    stop(
      "File(s) not found: ", paste(missing_files, collapse = ", "),
      call. = FALSE
    )
  }

  pieces <- lapply(path, function(file) {
    data <- foreign::read.dbf(file, as.is = TRUE)
    names(data) <- toupper(names(data))
    data
  })

  # Combine years keeping the union of columns
  all_columns <- unique(unlist(lapply(pieces, names)))
  pieces <- lapply(pieces, function(data) {
    for (column in setdiff(all_columns, names(data))) {
      data[[column]] <- NA
    }
    data[all_columns]
  })
  data <- do.call(rbind, pieces)
  rownames(data) <- NULL

  numeric_columns <- c("IDADE", "ALCOOLIS", "TABAGISM", "SEXO", "RACACOR",
                       "DTPRICON", "ANODIAG")
  for (column in intersect(numeric_columns, names(data))) {
    data[[column]] <- suppressWarnings(as.numeric(data[[column]]))
  }

  data
}
