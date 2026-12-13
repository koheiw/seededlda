# Benchmaking LDA

Distributed LDA (Latent Dirichlet Allocation) can dramatically speeds up
your analysis by using multiple processors on your computer. The number
of topic is small in this example, but the distributed algorithm is
highly effective in identifying many topics (`k > 100`) in a large
corpus.

### Preperation

We prepare the Sputnik corpus on Ukraine in the same way as in [the
introduction](https://koheiw.github.io/seededlda/articles/pkgdown/basic.md).

``` r

library(seededlda)
library(quanteda)
library(topicmodels)
library(microbenchmark)
library(ggplot2)

corp <- readRDS("data_corpus_sputnik2022.rds") |>
    head(1000)
toks <- tokens(corp, remove_punct = TRUE, remove_symbols = TRUE, 
               remove_numbers = TRUE, remove_url = TRUE)
dfmt <- dfm(toks) |> 
    dfm_remove(stopwords("en")) |>
    dfm_remove("*@*") |>
    dfm_trim(max_docfreq = 0.1, docfreq_type = "prop")
tmmt <- convert(dfmt, to = "tm")
```

### 10 topics

``` r

microbenchmark(
    "topicmodels" = LDA(tmmt, k = 10, method = "Gibbs"),
    "seededlda seri" = textmodel_lda(dfmt, k = 10),
    "seededlda para" = textmodel_lda(dfmt, k = 10, batch_size = 0.01),
    "seededlda auto" = textmodel_lda(dfmt, k = 10, batch_size = 0.01, auto_iter = TRUE),
    times = 10
) |>
autoplot(log = FALSE)
#> Coordinate system already present. Adding new coordinate system, which will
#> replace the existing one.
```

![](benchmark_files/figure-html/unnamed-chunk-3-1.png)

### 50 topics

``` r

microbenchmark(
    "topicmodels" = LDA(tmmt, k = 50, method = "Gibbs"),
    "seededlda seri" = textmodel_lda(dfmt, k = 50),
    "seededlda para" = textmodel_lda(dfmt, k = 50, batch_size = 0.01),
    "seededlda auto" = textmodel_lda(dfmt, k = 50, batch_size = 0.01, auto_iter = TRUE),
    times = 10
) |>
autoplot(log = FALSE)
#> Coordinate system already present. Adding new coordinate system, which will
#> replace the existing one.
```

![](benchmark_files/figure-html/unnamed-chunk-4-1.png)
