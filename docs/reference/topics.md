# Extract most likely topics

`topics()` returns the most likely topics for documents based on the
`theta` parameter.

## Usage

``` r
topics(x, min_prob = 0, select = NULL)
```

## Arguments

- x:

  a LDA model fitted by
  [`textmodel_seededlda()`](https://koheiw.github.io/seededlda/reference/textmodel_seededlda.md)
  or
  [`textmodel_lda()`](https://koheiw.github.io/seededlda/reference/textmodel_lda.md)

- min_prob:

  ignores topics if their probability is lower than this value.

- select:

  returns the selected topic with the highest probability; specify by
  the names of columns in `x$theta`.

## Value

Returns predicted topics as a vector.

## Details

Users can access the original matrix `x$theta` for likelihood scores;
run `max.col(x$theta)` to obtain the same result as `topics(x)`.
