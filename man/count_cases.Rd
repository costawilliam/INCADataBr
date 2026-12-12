\name{count_cases}
\alias{count_cases}
\title{Count cancer cases by variable}
\usage{
count_cases(data, ..., sort = TRUE)
}
\arguments{
\item{data}{A data frame of RHC records, ideally processed with
\code{\link{process_rhc}} so categories carry labels.}

\item{...}{Names of the variables to group by, as strings.}

\item{sort}{If \code{TRUE} (default), sort by decreasing number of cases.}
}
\value{
A data frame with the grouping variables, \code{n} (number of cases)
and \code{percent} (percentage of the total).
}
\description{
Tabulates the number of records by one or more variables, which is the
basic operation behind most exploratory analyses of RHC data. Missing
values are reported as their own category instead of being silently
dropped, because several RHC variables have incomplete recording.
}
\examples{
processed <- process_rhc(rhc_example())
count_cases(processed, "SEXO")
count_cases(processed, "UFUH", "SEXO")
}
