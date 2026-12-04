# SPIDER DESIGN

## Base Spider algorithm

### Algorithm Explanation
The base `spider` algorithm is used to 

### Data Structure
It produces an S3 object (a list of 7 objects) of class "spider" with the following objects:

- **group**: a list of length d (the highest dimension achieved when the algorithm ran). Each object within group is a matrix, with one row for each retained model and one column for each predictor in the model.
- **criteria**: a list of length d, containing vectors aligned to the corresponding matrix in group, which store the criteria values (usually AIC) associated with the corresponding model.
- **selected_group**:
- **id_screening**:
- **thresholds**:
- **model_weights**:
- **meta**: a large list containing the metadata from the `spider` run, including:
	- call: the call passed when the algorithm was run
	- n: number of observations for each predictor
	- p: number of predictors
	- predictor_names: names of each predictor
	- design_columns: names of the columns passed to the design
	- var_cols: integers mapped to variable names
	- 


### Invariants

### Stopping Behavior

## Variant Spider algorithm
