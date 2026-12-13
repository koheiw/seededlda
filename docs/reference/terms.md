# Extract most likely terms

`terms()` returns the most likely terms for topics based on the `phi`
parameter.

## Usage

``` r
terms(x, n = 10)
```

## Arguments

- x:

  a LDA model fitted by
  [`textmodel_seededlda()`](https://koheiw.github.io/seededlda/reference/textmodel_seededlda.md)
  or
  [`textmodel_lda()`](https://koheiw.github.io/seededlda/reference/textmodel_lda.md).

- n:

  the number of terms to be extracted.

## Value

Returns a character matrix with the most frequent words in each topic.

## Details

Topic terms are sorted in the descending order within topics based on
the values in `x$phi`.
