## Synthetic example data with the structure of RHC DBF files.
## Contains no real patient records.
set.seed(2019)

n <- 200
rhc_example <- data.frame(
  DTPRICON = sample(2015:2023, n, replace = TRUE),
  UFUH = sample(c("RS", "SP", "RJ", "MG", "BA"), n, replace = TRUE,
                prob = c(0.2, 0.35, 0.2, 0.15, 0.1)),
  SEXO = sample(c(1, 2), n, replace = TRUE),
  IDADE = pmin(pmax(round(rnorm(n, mean = 58, sd = 15)), 0), 100),
  RACACOR = sample(c(1, 2, 3, 4, 5, 9), n, replace = TRUE,
                   prob = c(0.45, 0.1, 0.02, 0.35, 0.01, 0.07)),
  ALCOOLIS = sample(c(1, 2, 3, 4, 8, 9), n, replace = TRUE,
                    prob = c(0.3, 0.1, 0.15, 0.05, 0.05, 0.35)),
  TABAGISM = sample(c(1, 2, 3, 4, 8, 9), n, replace = TRUE,
                    prob = c(0.35, 0.15, 0.15, 0.05, 0.05, 0.25)),
  LOCTUDET = sample(c("C50", "C61", "C34", "C18", "C53", "C16", "C44"),
                    n, replace = TRUE),
  stringsAsFactors = FALSE
)

usethis::use_data(rhc_example, overwrite = TRUE)
