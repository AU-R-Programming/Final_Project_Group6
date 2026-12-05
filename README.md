# Final Project Group 6 - SPIDER

## Group Members: Sam Norton, Madison Ogle

## Spider Algorithm
The `spider` algorithm takes a response and set of predictors to develop models of increasing depth (i.e. predictors), retaining only those models which hold up under a specified criterion (e.g. AIC). 

## Example
```
y <- data[[response]]
X <- data[, c("predictor_1", "predictor_2", "predictor_3", "predictor_4", "predictor_5")] 
spider(y, X, p_max = 3, q = 0.6)
```
## Spider Variant

