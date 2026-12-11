# CLAUDE.md

This file provides guidance to Claude Code when working with code in this repository.

## Project Overview

wxsumr is an R package for summarizing rainfall and temperature data. It is largely based on the Stata package called wxsum (https://github.com/jdavidm/wxsum). 

## Dependencies

Dependencies on third-party R packages should be kept to a minimum, although third-party packages are not prohibited. All packages within tidyverse are acceptable. Additional third-party packages are allowable after review by me.

## Function Documentation.

All functions should be documented with roxygen2 style.

## Testing

All functions, internal and external, should be tested with unit tests using the R package testthat.
