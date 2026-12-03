# AI Usage

## Systems Utilized

- Sam Norton: 
- Madison Ogle: 

## AI Chat links

- Sam Norton: 
- Madison Ogle:

## AI Usage Examples:

1. The initial generated baseline `spider` algorithm worked fine on a dataframe or matrix with all numeric values (`mtcars`). However, when it was applied to the `College` dataset, it was halted, because `College` contains a column with "Yes" and "No" values. We had to modify the validation and data cleaning step to accomodate structures like thism, and store necessary information in the metadata.
2. The use of `encode_predictors` seemed useful, but for alternate datasets with categorical variables beyond binary variables (i.e., Yes/No, TRUE/FALSE), this would create issues and lead to false associations. The decision was made to remove columns that are not numeric, retain only the numeric columns, report and columns (predictors) removed this way, and document it in the meta.
3. 
