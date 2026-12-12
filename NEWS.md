# INCADataBr 0.1.0

* First release of the rewritten package, designed for CRAN publication.
* `read_rhc()` imports yearly DBF files downloaded from IntegradorRHC and
  standardizes column names and types.
* `process_rhc()` recodes the main categorical variables (sex, race/color,
  alcohol and tobacco consumption, staging, primary tumor site) into
  labelled factors using the official RHC data dictionary.
* `rhc_dictionary()` exposes the variable dictionary used for recoding.
* `count_cases()` tabulates cases by one or more variables.
* `rhc_example()` synthetic dataset for examples and tests.

This package is a complete rewrite of the 2019 undergraduate-thesis version
(https://github.com/costawilliam/INCADataBr-tcc), which queried a private
database server. The new version works entirely with the public DBF files
distributed by INCA and requires no credentials.
