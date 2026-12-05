# SPIDER DESIGN

## Base Spider algorithm

### Algorithm Explanation

The base `spider` algorithm takes a response `y` and a set of predictors `X`, creates singleton models for each predictor `p` (y ~ p), scores each singleton model by `criterion`, retains only the top `q`-quantile predictors as a screening subset, 
then increases the dimension of the models by adding each retained predictor to every other predictor. It repeats this cycle (scoring each model, retaining the top `q`-quantile models, then adding the screening subset to each retained model in the next dimension) up to `p_max` dimensions, or until there are no eligible child models at the next dimension.

Prior to running the algorithm, `spider` validates the inputs to ensure the algorithm will execute properly.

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
	- p_max, q, m, family, criterion_label, seed, quantile_type, na_action, tolerance: the arguments passed to the `spider( )` call.
	- n_dropped: number of variables (predictors) dropped from the dataset
	- variable_info: information on the predictor columns including the predictor name, original_position, type, and number of columns
	- encodings: contains information for any encoded predictors
	- removed_predictors: any removed predictors
	- n_candidates: number of candidates processed at each dimension
	- completed_depth: number of dimensions evaluated
	- stop_reason: reason the algorithm was stopped (e.g. 'reached p_max')
	- warnings: any warnings encountered

### Invariants

After the algorithm is run, several invariants need to be verified, including:

1. Each group[[d]] has exactly d columns, that is, each dimension contains the appropriate number of predictors (e.g., dimension 3 contains 3 predictors); 
2. Criteria[[d]] has one value per row of group[[d]], that is, there is a criteria for each model evaluated per dimension;
3. Every stored predictor row is strictly increasing, that is, stored canonically
4. No duplicate models occur within a dimension (e.g. a model that is 1-2-4 and a model that is 2-1-4 are identical, only the order of the predictors changes)
5. Selected_group[[d]] contains valid row indices, meaning the selected (retained) model indices correspond to the row in group that identifies the model predictors
6. Scores of retained models satisfy the recorded threshold, that is, the threshold of scores set by `q`-quantile
7. Every model within a dimension `d` has a retained parent in the prior dimension `d-1`
8. Rerunning the algorithm with the same seed produces the same results
9. Different seeds only affect steps involving random sampling, that is, when capping the number of candidates at `m`
10. The function handles a single candidate row without dropping matrix dimensions
11. Invalid `p_max`, `q`, `m`, or incompatible `X` and `y` produce informative errors
12. Tied criterion values follow the documented retention rule, meaning 
13. A failed or nonfinite candidate fit follows a documented policy without corrupting alignment

This is able to be done easily by the user using `check_spider( )`, included in the package, which evaluates 1 - 7. All other invariants are tested in the vignette in the section `Invariants and Testing` 

### Stopping Behavior
The function stops if it encounters any of the following:

- improper input arguments
- no singleton argument has a finite score
- there are no eligible children
- no models are retained at a dimension
- it reaches p_max
