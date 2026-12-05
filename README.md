# Internet Recreational Effort and Catch (iREC) Analysis

<!-- badges: start -->
[![R-CMD-check](https://github.com/Pacific-salmon-assess/iRecAnalysisPkg/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/Pacific-salmon-assess/iRecAnalysisPkg/actions/workflows/R-CMD-check.yaml)
![Version](https://img.shields.io/github/r-package/v/Pacific-salmon-assess/iRecAnalysisPkg?label=Version&color=blue)
<!-- badges: end -->

## Overview

The `iRecAnalysisPkg` provides tools for processing and analysis of recreational fishing effort and catch data collected through the Internet Recreational Effort and Catch (iREC) reporting program.

The iREC reporting program is conducted by Fisheries and Oceans Canada (DFO) to estimate recreational fishing effort and catch in British Columbia's tidal waters. Information collected from recreational tidal waters fishing licence holders supports the development of estimates used in fisheries management, stock assessment, scientific research and reporting.

For more information, visit the [DFO iREC reporting program website](https://www.pac.dfo-mpo.gc.ca/fm-gp/rec/report-declarez-eng.html).

## Prerequisites

The `iRecAnalysisPkg` is primarily intended for internal use by Fisheries and Oceans Canada (DFO). Its functionality is accessible directly in R or through a Shiny graphical user interface.

Retrieving recreational fishing licence data from the National Recreational Licensing System (NRLS) Oracle database requires access to the DFO network, valid database credentials and appropriate permissions.

Prior to installing `iRecAnalysisPkg`, ensure that Oracle Instant Client and the `ROracle` package are installed and configured correctly.

### Oracle Instant Client and ROracle Setup

1. Install **Oracle Instant Client** through Software Center on your DFO computer. Select the 64 bit (x64) version, which is recommended for most current R installations.

2. Download the corresponding **Oracle Instant Client SDK** ZIP file from the [Oracle Instant Client website](https://www.oracle.com/database/technologies/instant-client.html). The SDK version and architecture must match those of the installed Oracle Instant Client.

3. Extract the SDK ZIP file and copy its contents into the existing Oracle Instant Client installation directory, preserving the folder structure. For example:

   `C:/Oracle/12.2.0_Instant_x64`

4. Open RStudio and configure the Oracle environment variables:

   ```r
   Sys.setenv(OCI_LIB64 = "C:/Oracle/12.2.0_Instant_x64")
   Sys.setenv(OCI_INC = "C:/Oracle/12.2.0_Instant_x64/sdk/include")
   ```

   **Note:** The paths above are provided as examples. Update them to reflect the Oracle Instant Client version and installation directory on your computer.

5. Install the `ROracle` package:

   ```r
   install.packages("ROracle")
   ```

   Alternatively, a compatible version of `ROracle` may be installed through Software Center, where available.

6. Verify that `ROracle` has been installed and can be loaded successfully:

   ```r
   library(ROracle)
   ```

### Data and Configuration Requirements

The package relies on input datasets and YAML configuration (`.yml`) files to support iREC data processing and analysis.

The configuration files define input and output file paths, analysis settings and processing parameters. Before initiating an analysis, ensure that the required datasets and configuration files are available in the designated analysis directory.

## Installation

If the `remotes` package is not already installed, install it using:

```r
install.packages("remotes")
```

Install the current version of `iRecAnalysisPkg` from the official GitHub repository:

```r
remotes::install_github("Pacific-salmon-assess/iRecAnalysisPkg")
```

## Using the Package

### Shiny Application

The package provides a Shiny graphical user interface that facilitates iREC data processing and analysis without requiring users to execute individual R functions manually.

To launch the application, load the required packages and specify the analysis directory:

```r
library(iRecAnalysisPkg)
library(ROracle)

runUI(analysis_dir = "C:/path/to/analysis")
```

Replace the example path with the location of your iREC analysis directory. Ensure that the required input datasets and YAML configuration (`.yml`) files are available before launching the application.

Alternatively, users with access to the shared iREC drive can launch the application using the provided Windows batch (`.bat`) file without manually executing the commands in RStudio.

### Direct Access in R

Package functions can also be accessed directly in R, independently of the Shiny application. This allows users to incorporate individual functions into custom analytical workflows, scripts and automated processes.

To access the package documentation:

```r
help(package = "iRecAnalysisPkg")
```

To list the exported package functions:

```r
getNamespaceExports("iRecAnalysisPkg")
```

## Package Updates

For details on package updates, new functionality, methodological changes and bug fixes, refer to the [NEWS page](https://github.com/Pacific-salmon-assess/iRecAnalysisPkg/blob/main/NEWS.md).
