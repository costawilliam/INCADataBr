test_that("read_rhc validates paths", {
  expect_error(read_rhc("does-not-exist.dbf"), "not found")
  expect_error(read_rhc(""), "path")
  expect_error(read_rhc(123), "path")
})

test_that("read_rhc reads and combines DBF files", {
  skip_if_not_installed("foreign")
  file1 <- tempfile(fileext = ".dbf")
  file2 <- tempfile(fileext = ".dbf")
  on.exit(unlink(c(file1, file2)), add = TRUE)
  foreign::write.dbf(data.frame(SEXO = c(1L, 2L), IDADE = c(40L, 50L)), file1)
  foreign::write.dbf(data.frame(SEXO = 2L, IDADE = 60L, UFUH = "RS",
                                stringsAsFactors = FALSE), file2)

  data <- read_rhc(c(file1, file2))
  expect_equal(nrow(data), 3)
  expect_true(all(c("SEXO", "IDADE", "UFUH") %in% names(data)))
  expect_true(is.numeric(data$IDADE))
})

test_that("process_rhc labels categories in Portuguese and English", {
  data <- data.frame(SEXO = c(1, 2, 2), RACACOR = c(1, 4, 9))
  processed <- process_rhc(data)
  expect_true(is.factor(processed$SEXO))
  expect_equal(levels(processed$SEXO), c("Masculino", "Feminino"))

  processed_en <- process_rhc(data, language = "en")
  expect_equal(levels(processed_en$SEXO), c("Male", "Female"))
})

test_that("process_rhc warns about unknown codes", {
  data <- data.frame(SEXO = c(1, 7))
  expect_warning(process_rhc(data), "Unknown code")
})

test_that("count_cases tabulates and reports missing values", {
  data <- data.frame(SEXO = c("M", "F", "F", NA), stringsAsFactors = FALSE)
  counts <- count_cases(data, "SEXO")
  expect_equal(sum(counts$n), 4)
  expect_true("(missing)" %in% counts$SEXO)
  expect_equal(counts$n[1], 2)
  expect_error(count_cases(data, "NOPE"), "not found")
  expect_error(count_cases(data), "at least one")
})

test_that("rhc_dictionary is consistent", {
  dictionary <- rhc_dictionary()
  expect_true(all(c("variable", "code", "label_pt", "label_en") %in%
                    names(dictionary)))
  expect_false(any(duplicated(dictionary[c("variable", "code")])))
})
