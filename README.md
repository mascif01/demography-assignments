# demography-assignments
Computer assignments in R for the Demography course at ENSAI (Master's in Data Science for Public Decision Making). Each folder contains the script and the written report.

## Contents
### 1. Mortality basics

R script and report on basic mortality measures.

- Cohort probability of dying before age 1 and Lexis diagrams
- Crude death rate, population pyramids and age-specific death rates for Sweden and Russia
- Age-standardised rates and decomposition of the difference between crude rates
- Survival probabilities and completion of a life table
- Stationary population and life expectancy at birth

Files: `first_assignment.R`, `first_assignment.pdf`

### 2. Mortality smoothing

R script and report on modelling and smoothing mortality rates.

- Kannisto model fitted by maximum likelihood (Poisson likelihood) on Swedish data
- Simulated death counts and Lee-Carter model in a Poisson framework
- Direct smoothing of the crude death rate and of death counts (penalised, with the
  smoothing parameter chosen by BIC)
- Two-dimensional smoothing of the mortality surface over ages and years

Files: `second_assignment.R`, `second_assignment.pdf`

### 3. Fertility and population projections

R script and report on fertility measures and projections.

- CBR, GFR, age-specific and total fertility rates, mean and variance of the age at childbearing
- Gross and net reproduction rates (France) and parity progression ratios (Colombia)
- Total fertility rate and replacement TFR over time (Czech Republic)
- Lee-Carter forecast of Danish female mortality, with a random walk with drift for the time index
- Cohort-component projection of the Danish female population to 2054

Files: `third_assignment.R`, `third_assignment.pdf`

## Requirements
R with `ggplot2`, `dplyr`, `tidyr`, `readr`, `MortalitySmooth`, `svcm`, `nlme`,
`tidyverse`, `demography` and `forecast`.

## Data and course material
The datasets and the helper file `FUNCTIONSleecarter.r` come from the course and are
not included. Paths in the scripts point to my local folders and need to be adapted.

## Notes
This is a learning project. I wrote the code with AI support and then studied each part
to understand it.
