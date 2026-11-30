# 1 degree squares of CWP 5 degree square codes

A CWP 5 degree square code (7 digits starting with 6: size, quadrant,
latitude on 2 digits, longitude on 3 digits, those of the corner nearest
to the point 0, 0) covers 25 CWP 1 degree squares. This function lists
them, for example to share the values of a 5 degree square between its 1
degree squares. It is the opposite of
[`cwp_grid_to_5deg()`](https://bastienird.github.io/CWP.dataset/reference/cwp_grid_to_5deg.md)
and needs no database.

## Usage

``` r
cwp_grid_to_1deg(code)
```

## Arguments

- code:

  Character vector of CWP 5 degree square codes. Any other code (1
  degree square, irregular area, `NA`) is an error.

## Value

A data frame with one row per distinct code and 1 degree square:
`code_5deg` and `code_1deg`.

## Details

The 1 degree squares on land are listed too: keep the ones you want with
a list of codes, for example the squares at sea of the CWP grid of FAO
(column `ON_LAND_P` of `cl_areal_grid`).

## Examples

``` r
squares <- cwp_grid_to_1deg("6205170")
nrow(squares)
#> [1] 25
head(squares)
#>   code_5deg code_1deg
#> 1   6205170   5205170
#> 2   6205170   5205171
#> 3   6205170   5205172
#> 4   6205170   5205173
#> 5   6205170   5205174
#> 6   6205170   5206170

# Share a value equally between the 1 degree squares
d <- data.frame(geographic_identifier = "6205170", measurement_value = 100)
d <- merge(d, squares, by.x = "geographic_identifier", by.y = "code_5deg")
d$measurement_value <- d$measurement_value / nrow(squares)
```
