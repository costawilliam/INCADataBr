\name{process_rhc}
\alias{process_rhc}
\title{Recode RHC categorical variables with labels}
\usage{
process_rhc(data, language = c("pt", "en"))
}
\arguments{
\item{data}{A data frame of RHC records, as returned by \code{\link{read_rhc}}.}

\item{language}{Language of the labels: \code{"pt"} (Portuguese, default) or
\code{"en"} (English).}
}
\value{
The same data frame, with the recoded variables as factors.
}
\description{
Converts the coded categorical variables of a data frame returned by
\code{\link{read_rhc}} into labelled factors, using the dictionary from
\code{\link{rhc_dictionary}}. Variables that are not present are skipped, and
codes not found in the dictionary become \code{NA} with a warning.
}
\examples{
processed <- process_rhc(rhc_example())
table(processed$SEXO)

processed_en <- process_rhc(rhc_example(), language = "en")
table(processed_en$SEXO)
}
