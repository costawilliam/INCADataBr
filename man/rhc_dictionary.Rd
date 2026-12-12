\name{rhc_dictionary}
\alias{rhc_dictionary}
\title{RHC variable dictionary}
\usage{
rhc_dictionary()
}
\value{
A data frame with one row per category and the columns
\code{variable} (column name in the DBF files), \code{code} (stored code),
\code{label_pt} (label in Portuguese) and \code{label_en} (label in English).
}
\description{
Returns the dictionary of the main categorical variables of the Hospital
Cancer Registry (RHC) used by \code{\link{process_rhc}} for recoding, based on the
official data dictionary distributed by INCA through IntegradorRHC.
}
\examples{
rhc_dictionary()
}
