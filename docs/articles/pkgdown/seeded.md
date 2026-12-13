# Seeded LDA

Seeded LDA (Latent Dirichlet Allocation) can identify pre-defined topics
in the corpus with a small number of seed words. Seeded LDA is useful
when you want to match topics with theoretical concepts in deductive
analysis.

### Preperation

We prepare the Sputnik corpus on Ukraine in the same way as in [the
introduction](https://koheiw.github.io/seededlda/articles/pkgdown/basic.md).

``` r

library(seededlda)
library(quanteda)

corp <- readRDS("data_corpus_sputnik2022.rds")
toks <- tokens(corp, remove_punct = TRUE, remove_symbols = TRUE, 
               remove_numbers = TRUE, remove_url = TRUE)
dfmt <- dfm(toks) |> 
    dfm_remove(stopwords("en")) |>
    dfm_remove("*@*") |>
    dfm_trim(max_docfreq = 0.1, docfreq_type = "prop")
print(dfmt)
```

    #> dfm of 8,063 documents x 58,664 features (1,432,511 occurrences, 99.77%
    #> sparsity) and 4 docvars.
    #>              features
    #> docs          reiterated commitment diplomacy worsened reporters urge best
    #>   s1092644731          1          1         8        1         2    1    1
    #>   s1092643478          0          0         0        0         0    0    0
    #>   s1092643372          0          0         0        0         0    0    0
    #>   s1092643164          0          0         0        0         0    0    0
    #>   s1092641413          0          0         6        0         0    0    0
    #>   s1092640142          0          0         0        0         0    0    0
    #>              features
    #> docs          forward continuing buildup
    #>   s1092644731       1          2       2
    #>   s1092643478       0          0       0
    #>   s1092643372       1          0       0
    #>   s1092643164       0          0       0
    #>   s1092641413       0          1       0
    #>   s1092640142       0          0       0
    #> [ reached max_ndoc ... 8,057 more documents, reached max_nfeat ... 58,654 more
    #> features ]

We will use seed words in a
[dictionary](https://github.com/koheiw/seededlda/tree/master/vignettes)
to define the topics.

``` r

dict <- dictionary(file = "dictionary.yml")
print(dict)
```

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

### Seeded LDA

The function does not have `k` because it determines the number of
topics based on the keys. You can use the distributed algorithm
`batch_size = 0.01` and convergence detection `auto_iter = TRUE` to
speed up analysis.

``` r

lda_seed <- textmodel_seededlda(dfmt, dict, batch_size = 0.01, auto_iter = TRUE,
                                verbose = TRUE)
```

    #> Fitting LDA with 5 topics
    #>  ...loading seed words
    #>  ...initializing
    #>  ...using up to 28 threads for distributed computing
    #>  ......allocating 81 documents to each thread
    #>  ...Gibbs sampling in up to 2000 iterations
    #>  ......iteration 100 elapsed time: 0.80 seconds (delta: 0.14%)
    #>  ......iteration 200 elapsed time: 1.50 seconds (delta: 0.03%)
    #>  ......iteration 300 elapsed time: 2.19 seconds (delta: 0.01%)
    #>  ......iteration 400 elapsed time: 2.87 seconds (delta: 0.01%)
    #>  ......iteration 500 elapsed time: 3.56 seconds (delta: 0.01%)
    #>  ......iteration 600 elapsed time: 4.24 seconds (delta: 0.01%)
    #>  ......iteration 700 elapsed time: 4.92 seconds (delta: 0.01%)
    #>  ......iteration 800 elapsed time: 5.61 seconds (delta: 0.00%)
    #>  ......iteration 900 elapsed time: 6.28 seconds (delta: 0.00%)
    #>  ......iteration 1000 elapsed time: 6.99 seconds (delta: -0.00%)
    #>  ...computing theta and phi
    #>  ...complete

``` r

knitr::kable(terms(lda_seed))
```

| economy   | politics    | society    | diplomacy   | military  |
|:----------|:------------|:-----------|:------------|:----------|
| bank      | congress    | joins      | diplomatic  | army      |
| company   | politicians | police     | ambassador  | soldiers  |
| money     | british     | joined     | cooperation | dpr       |
| industry  | parliament  | journalist | taiwan      | terrorist |
| markets   | johnson     | hour       | lavrov      | air       |
| per       | lawmakers   | talk       | alliance    | civilians |
| india     | trump       | author     | diplomat    | lpr       |
| companies | voters      | analyst    | embassy     | systems   |
| fuel      | twitter     | professor  | chinese     | missile   |
| banks     | truss       | spoke      | turkey      | shelling  |

### Seeded LDA with residual topics

Seeded LDA can have both seeded and unseeded topics. If `residula = 2`,
two unseeded topics are added to the model. You can change the name of
these topics through `options(seededlda_residual_name)`.

``` r

lda_res <- textmodel_seededlda(dfmt, dict, residual = 2, batch_size = 0.01, auto_iter = TRUE,
                                verbose = TRUE)
```

    #> Fitting LDA with 7 topics
    #>  ...loading seed words
    #>  ...initializing
    #>  ...using up to 28 threads for distributed computing
    #>  ......allocating 81 documents to each thread
    #>  ...Gibbs sampling in up to 2000 iterations
    #>  ......iteration 100 elapsed time: 0.87 seconds (delta: 0.25%)
    #>  ......iteration 200 elapsed time: 1.67 seconds (delta: 0.07%)
    #>  ......iteration 300 elapsed time: 2.44 seconds (delta: 0.02%)
    #>  ......iteration 400 elapsed time: 3.23 seconds (delta: 0.02%)
    #>  ......iteration 500 elapsed time: 4.01 seconds (delta: 0.01%)
    #>  ......iteration 600 elapsed time: 4.79 seconds (delta: 0.01%)
    #>  ......iteration 700 elapsed time: 5.60 seconds (delta: 0.01%)
    #>  ......iteration 800 elapsed time: 6.37 seconds (delta: 0.01%)
    #>  ......iteration 900 elapsed time: 7.16 seconds (delta: -0.01%)
    #>  ...computing theta and phi
    #>  ...complete

``` r

knitr::kable(terms(lda_res))
```

| economy  | politics    | society    | diplomacy  | military  | other1      | other2     |
|:---------|:------------|:-----------|:-----------|:----------|:------------|:-----------|
| bank     | congress    | joins      | diplomatic | army      | india       | photo      |
| company  | british     | police     | ambassador | soldiers  | grain       | rights     |
| money    | politicians | journalist | taiwan     | dpr       | indian      | human      |
| industry | parliament  | joined     | lavrov     | terrorist | cooperation | research   |
| markets  | johnson     | hour       | alliance   | air       | africa      | russians   |
| per      | lawmakers   | talk       | diplomat   | civilians | turkey      | refugees   |
| banks    | voters      | analyst    | embassy    | lpr       | african     | twitter    |
| fuel     | trump       | author     | chinese    | systems   | south       | video      |
| stream   | truss       | hunter     | finland    | shelling  | sea         | law        |
| nord     | leader      | professor  | treaty     | missile   | iran        | activities |

### References

- Lu, B., Ott, M., Cardie, C., & Tsou, B. K. (2011). Multi-aspect
  sentiment analysis with topic models. 2011 IEEE 11th International
  Conference on Data Mining Workshops, 81–88.
- Watanabe, K., & Baturo, A. (2023). Seeded Sequential LDA: A
  Semi-Supervised Algorithm for Topic-Specific Analysis of Sentences.
  Social Science Computer Review.
  <https://doi.org/10.1177/08944393231178605>
