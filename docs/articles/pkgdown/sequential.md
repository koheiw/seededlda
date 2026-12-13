# Sequential LDA

Sequential LDA (Latent Dirichlet Allocation) can identify topics of
sentences more accurately than the standard LDA, because it considers
the topics of the preceding sentence to classify the current sentence.
The topics of the preceding sentences not only make the transition of
topics smoother but help to mitigate the data sparsity.

### Preperation

We use the Sputnik corpus on Ukraine, but preparation in this example is
slightly different from [the
introduction](https://koheiw.github.io/seededlda/articles/pkgdown/basic.md).
Since Sequential LDA is created for classification of sentences, we
apply
[`corpus_reshape()`](https://quanteda.io/reference/corpus_reshape.html)
to the corpus to segment the texts

``` r

library(seededlda)
library(quanteda)
library(ggmatplot)

corp <- readRDS("data_corpus_sputnik2022.rds") |>
    corpus_reshape(to = "sentences")
toks <- tokens(corp, remove_punct = TRUE, remove_symbols = TRUE, 
               remove_numbers = TRUE, remove_url = TRUE)
dfmt <- dfm(toks) |> 
    dfm_remove(stopwords("en")) |>
    dfm_remove("*@*") |>
    dfm_trim(max_docfreq = 0.1, docfreq_type = "prop")
```

As a result, the DFM has more documents (221453) with sentence number
appended to the document names. The sentences make the sparsity of the
DFM very high (99.98%).

``` r

print(dfmt)
#> dfm of 221,453 documents x 58,965 features (2,231,987 occurrences, 99.98%
#> sparsity) and 4 docvars.
#>                features
#> docs            monday us president joe biden reiterated united states
#>   s1092644731.1      1  1         1   1     1          1      1      1
#>   s1092644731.2      0  0         0   0     1          0      0      0
#>   s1092644731.3      0  0         0   0     0          0      0      0
#>   s1092644731.4      0  0         2   0     1          0      0      0
#>   s1092644731.5      0  0         1   0     0          0      0      0
#>   s1092644731.6      0  0         0   0     0          0      0      0
#>                features
#> docs            commitment diplomacy
#>   s1092644731.1          1         1
#>   s1092644731.2          0         0
#>   s1092644731.3          0         1
#>   s1092644731.4          0         1
#>   s1092644731.5          0         1
#>   s1092644731.6          0         0
#> [ reached max_ndoc ... 221,447 more documents, reached max_nfeat ... 58,955 more
#> features ]
```

### Sequential LDA

You can enable the sequential algorithm only by setting `gamma = 0.5`.
If the value is smaller than this, the topics of the previous sentence
affect less in classifying the current sentence.

``` r

lda_seq <- textmodel_lda(dfmt, k = 10, gamma = 0.5, 
                         batch_size = 0.01, auto_iter = TRUE,
                         verbose = TRUE)
#> Fitting LDA with 10 topics
#>  ...initializing
#>  ...using up to 28 threads for distributed computing
#>  ......allocating 2215 documents to each thread
#>  ...Gibbs sampling in up to 2000 iterations
#>  ......iteration 100 elapsed time: 1.50 seconds (delta: 0.59%)
#>  ......iteration 200 elapsed time: 2.88 seconds (delta: 0.04%)
#>  ......iteration 300 elapsed time: 4.40 seconds (delta: -0.00%)
#>  ...computing theta and phi
#>  ...complete
```

``` r

knitr::kable(terms(lda_seq))
```

| topic1 | topic2 | topic3 | topic4 | topic5 | topic6 | topic7 | topic8 | topic9 | topic10 |
|:---|:---|:---|:---|:---|:---|:---|:---|:---|:---|
| us | ukrainian | minister | military | russia | us | energy | us | russian | russia |
| discuss | russian | president | operation | nato | russian | oil | biden | russia | war |
| joins | said | prime | russian | us | military | gas | president | said | said |
| sputnik | sputnik | photo | ukrainian | security | weapons | prices | house | sanctions | world |
| joined | people | go | russia | said | said | russia | joe | sputnik | us |
| get | one | johnson | special | russian | ukrainian | russian | said | european | people |
| also | city | uk | february | china | nuclear | us | white | eu | think |
| political | forces | mediabank | forces | moscow | defense | price | administration | gas | can |
| journalist | war | secretary | donetsk | countries | russia | sanctions | trump | moscow | now |
| hour | azov | party | donbass | foreign | kiev | inflation | new | foreign | one |

### Seeded Sequential LDA

You can also enable the sequential algorithm in [Seeded
LDA](https://koheiw.github.io/seededlda/articles/pkgdown/seeded.md) only
by setting `gamma > 0`.

``` r

dict <- dictionary(file = "dictionary.yml")
print(dict)
#> Dictionary object with 5 key entries.
#> - [economy]:
#>   - market*, money, bank*, stock*, bond*, industry, company, shop*
#> - [politics]:
#>   - parliament*, congress*, white house, party leader*, party member*, voter*,
#>     lawmaker*, politician*
#> - [society]:
#>   - police, prison*, school*, hospital*
#> - [diplomacy]:
#>   - ambassador*, diplomat*, embassy, treaty
#> - [military]:
#>   - military, soldier*, terrorist*, air force, marine, navy, army
```

``` r

lda_seed <- textmodel_seededlda(dfmt, dict, residual = 2, gamma = 0.5, 
                                batch_size = 0.01, auto_iter = TRUE,
                                verbose = TRUE)
#> Fitting LDA with 7 topics
#>  ...loading seed words
#>  ...initializing
#>  ...using up to 28 threads for distributed computing
#>  ......allocating 2215 documents to each thread
#>  ...Gibbs sampling in up to 2000 iterations
#>  ......iteration 100 elapsed time: 1.52 seconds (delta: 0.21%)
#>  ......iteration 200 elapsed time: 3.05 seconds (delta: 0.05%)
#>  ......iteration 300 elapsed time: 4.58 seconds (delta: -0.00%)
#>  ...computing theta and phi
#>  ...complete
```

``` r

knitr::kable(terms(lda_seed))
```

| economy   | politics   | society    | diplomacy | military  | other1    | other2    |
|:----------|:-----------|:-----------|:----------|:----------|:----------|:----------|
| energy    | biden      | us         | russia    | military  | said      | us        |
| gas       | us         | discuss    | us        | russian   | russian   | sputnik   |
| oil       | president  | joins      | said      | ukrainian | russia    | china     |
| russian   | said       | war        | russian   | operation | countries | russia    |
| russia    | congress   | also       | nato      | forces    | nato      | said      |
| sanctions | house      | police     | security  | russia    | grain     | photo     |
| prices    | joe        | joined     | moscow    | special   | sputnik   | india     |
| said      | party      | get        | president | said      | also      | also      |
| us        | one        | journalist | states    | kiev      | minister  | taiwan    |
| market    | government | political  | military  | donetsk   | ukrainian | countries |

The plot show the topic probability of the first 100 sentences from an
article in the corpus. Thanks to the sequential algorithm, adjacent
sentences are classified into the same topics.

``` r

ggmatplot(lda_seed$theta[paste0("s1104078647.", 1:100),], 
          plot_type = "line", linetype = 1, 
          xlab = "Sentence", ylab = "Probability", legend_title = "Topic")
```

![](sequential_files/figure-html/unnamed-chunk-9-1.png)

### References

- Du, L., Buntine, W., Jin, H., & Chen, C. (2012). Sequential latent
  Dirichlet allocation. Knowledge and Information Systems, 31(3),
  475–503. <https://doi.org/10.1007/s10115-011-0425-1>
- Watanabe, K., & Baturo, A. (2023). Seeded Sequential LDA: A
  Semi-Supervised Algorithm for Topic-Specific Analysis of Sentences.
  Social Science Computer Review.
  <https://doi.org/10.1177/08944393231178605>
