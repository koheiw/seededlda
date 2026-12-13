# Create a dictionary from topic terms

`as.dictionary()` creates a
[quanteda::dictionary](https://quanteda.io/reference/dictionary.html)
object from top topic terms.

## Usage

``` r
# S3 method for class 'textmodel_lda'
as.dictionary(x, n = 10, separator = NULL, ...)
```

## Arguments

- x:

  a model fitted by
  [`textmodel_lda()`](https://koheiw.github.io/seededlda/reference/textmodel_lda.md).

- n:

  the number of terms in the dictionary for each topic.

- separator:

  the character in between multi-word dictionary values.

- ...:

  not used.

## Value

Returns a
[quanteda::dictionary](https://quanteda.io/reference/dictionary.html)
object.
