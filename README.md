
# Internet Recreational Catch Analysis Package

<!-- badges: start -->
[![R build status](https://github.com/nick-komick/iRecAnalysisPkg/workflows/R-CMD-check/badge.svg)](https://github.com/nick-komick/iRecAnalysisPkg/actions)
[![R-CMD-check](https://github.com/Pacific-salmon-assess/iRecAnalysisPkg/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/Pacific-salmon-assess/iRecAnalysisPkg/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

The iRecAnalysisPkg supports the processing and analysis of recreational fishing effort and catch data collected through the Internet Recreational Effort and Catch (iREC) survey of tidal waters recreational fishing licence holders in British Columbia.

The iREC survey is conducted by Fisheries and Oceans Canada (DFO) to estimate recreational fishing effort and catch in British Columbia's tidal waters.


For the latest notes on package modifications check the [NEWS Page](https://github.com/Pacific-salmon-assess/iRecAnalysisPkg/blob/master/NEWS.md)

## Installation

You can install the released version of iRecAnalysisPkg from [GitHub](https://github.com/Pacific-salmon-assess/iRecAnalysisPkg) with:

``` r
install.packages("remotes")
remotes::install_git("https://github.com/Pacific-salmon-assess/iRecAnalysisPkg.git")
```

It is important to note that to retrieve licence data (only on the DFO network), you need to have `ROracle` package installed.  Because the CRAN version of this package is problematic to install directly, it is not a required package.  This allows for automated package testing through GitHub Actions.   However, if you want to retrieve the licence data (only within the DFO network) you must install the `ROracle` package directly from the Oracle website and also install the Oracle client software.

## Example

To open the user interface to carry out iRec Functions:

``` r
library(iRecAnalysisPkg)
library(ROracle) #Needed to access licence database
runUI()
```

