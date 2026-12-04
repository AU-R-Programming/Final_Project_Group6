# SPIDER DESIGN

## Base Spider algorithm

The base `spider` algorithm is used to 

It produces an S3 object (a list of 7 objects) of class "spider" with the following objects:

- group: a list of length d (the highest dimension achieved when the algorithm ran). Each object within group is a matrix, with one row for each retained model and one column for each predictor in the model.
- criteria: a list of length d, containing vectors aligned to the corresponding matrix in group. 


## Variant Spider algorithm
