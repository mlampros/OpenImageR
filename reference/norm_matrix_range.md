# Normalize a matrix to specific range of values

Normalize a matrix to specific range of values

## Usage

``` r
norm_matrix_range(data, min_value = -1, max_value = 1)
```

## Arguments

- data:

  a matrix

- min_value:

  the new minimum value for the input *data*

- max_value:

  the new maximum value for the input *data*

## Value

a matrix. If all values of the input *data* are equal then all values of
the output are equal to *min_value*

## Examples

``` r

set.seed(1)
mt = matrix(1:48, 8, 6)

res = norm_matrix_range(mt, min_value = -1, max_value = 1)
```
