\name{rhc_example}
\alias{rhc_example}
\title{Synthetic RHC example data}
\usage{
rhc_example()
}
\value{
A data frame with 200 rows and 8 variables:
\describe{
\item{DTPRICON}{Year of first consultation at the hospital.}
\item{UFUH}{State (UF) of the hospital unit.}
\item{SEXO}{Sex code: 1 = male, 2 = female.}
\item{IDADE}{Age in years.}
\item{RACACOR}{Race/color code, following IBGE categories.}
\item{ALCOOLIS}{Alcohol consumption code.}
\item{TABAGISM}{Tobacco consumption code.}
\item{LOCTUDET}{Primary tumor site, ICD-10 code.}
}
}
\description{
Returns a small synthetic dataset with the structure of the yearly DBF
files distributed by INCA through IntegradorRHC, generated for examples
and tests. It contains no real patient records.
}
\examples{
head(rhc_example())
}
