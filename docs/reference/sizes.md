# Compute the sizes of topics

Compute the sizes of topics as the proportions of topic words in the
corpus.

## Usage

``` r
sizes(x)
```

## Arguments

- x:

  a LDA model fitted by
  [`textmodel_seededlda()`](https://koheiw.github.io/seededlda/reference/textmodel_seededlda.md)
  or
  [`textmodel_lda()`](https://koheiw.github.io/seededlda/reference/textmodel_lda.md)

## Value

a numeric vector in the same lengths as `k`.
