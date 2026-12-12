# INCADataBr

<!-- badges: start -->
[![R-CMD-check](https://github.com/costawilliam/incadatabr/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/costawilliam/incadatabr/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

Read, standardize and recode microdata from the Brazilian **Hospital Cancer
Registry** (*Registro Hospitalar de Câncer*, RHC), maintained by the National
Cancer Institute (INCA).

The RHC collects records of cancer cases treated in Brazilian hospitals and
distributes them as yearly DBF files through the
[IntegradorRHC](https://irhc.inca.gov.br/RHCNet/) system. Working with those
files traditionally required the Windows-only TabWin application or manual
recoding of dozens of coded variables. INCADataBr imports the files, applies
the official data dictionary to label categorical variables (sex, race/color,
alcohol and tobacco consumption, staging, primary tumor site) and provides
tabulation helpers for exploratory analysis — on any operating system, with no
credentials and no private server involved.

> **Histórico:** este pacote é uma reescrita completa, pensada para publicação
> no CRAN, da versão desenvolvida como Trabalho de Conclusão de Curso em
> Ciência da Computação na Universidade Feevale (2019), preservada em
> [INCADataBr-tcc](https://github.com/costawilliam/INCADataBr-tcc).

## Installation

```r
# Development version from GitHub
# install.packages("remotes")
remotes::install_github("costawilliam/incadatabr")
```

## Getting the data

INCA does not provide an API or direct download links for RHC microdata. To
obtain the files:

1. Open [IntegradorRHC](https://irhc.inca.gov.br/RHCNet/visualizaTabNetExterno.action).
2. In "Tabulador Hospitalar", choose "Download".
3. Select the database of all states ("Base de dados de todos os estados")
   and submit.
4. Select the TabWin definition file model, choose the years you want and
   submit. The download is generated as a compressed archive.
5. Unzip it: you will get one DBF file per year, such as `rhc17.dbf`,
   `rhc18.dbf`, and so on.

## Usage

```r
library(INCADataBr)

# Import one or more years
rhc <- read_rhc(c("rhc17.dbf", "rhc18.dbf"))

# Label categorical variables (Portuguese by default, English available)
rhc <- process_rhc(rhc)
rhc_en <- process_rhc(rhc, language = "en")

# Tabulate cases
count_cases(rhc, "SEXO")
count_cases(rhc, "UFUH", "SEXO")
```

No data at hand? The package ships synthetic example data with the same
structure as the real files:

```r
processed <- process_rhc(rhc_example())
count_cases(processed, "SEXO")
```

## License

MIT © William Jackson da Costa
