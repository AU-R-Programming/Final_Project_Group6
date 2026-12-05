# Final Project Group 6 - SPIDER

## Group Members: Sam Norton, Madison Ogle

## Package Availability
Package can be found on GitHub
<https://github.com/AU-R-Programming/Final_Project_Group6>

## Spider Algorithm
The `spider` algorithm takes a response and set of predictors to develop models of increasing depth (i.e. predictors), retaining only those models which hold up under a specified criterion (e.g. AIC). 

## Installation
The `spider` algorithm can be installed by:

1. Installing `devtools` if not already installed
```
install.packages("devtools")
```
2. Installing the package from GitHub
```
devtools::install_github(https://github.com/AU-R-Programming/Final_Project_Group6)
```

## Example
```
y <- data[[response]]
X <- data[, c("predictor_1", "predictor_2", "predictor_3", "predictor_4", "predictor_5")] 
spider(y, X, p_max = 3, q = 0.6)
```
## Spider Variant

