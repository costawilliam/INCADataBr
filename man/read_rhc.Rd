\name{read_rhc}
\alias{read_rhc}
\title{Read Hospital Cancer Registry DBF files}
\usage{
read_rhc(path)
}
\arguments{
\item{path}{Path to a DBF file, or a character vector of paths to
combine several years into a single data frame.}
}
\value{
A data frame with the records of all files combined. Use
\code{\link{process_rhc}} to label the categorical variables.
}
\description{
Imports one or more yearly DBF files of the Hospital Cancer Registry
(RHC), as downloaded from the IntegradorRHC system maintained by INCA
(\url{https://irhc.inca.gov.br/RHCNet/}), and standardizes column names
(upper case) and the types of the main numeric variables.
}
\details{
To download the files, open IntegradorRHC, choose "Tabulador Hospitalar"
and then "Download", select the database of all states and the years of
interest, and unzip the resulting archive. Files are named by year, for
example \code{rhc17.dbf}, \code{rhc18.dbf}.
}
\examples{
# Synthetic example data shipped with the package
head(rhc_example())

\dontrun{
rhc <- read_rhc(c("rhc17.dbf", "rhc18.dbf"))
rhc <- process_rhc(rhc)
}
}
