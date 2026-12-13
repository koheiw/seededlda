# Distributed LDA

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

corp <- readRDS("data_corpus_sputnik2022.rds")
toks <- tokens(corp, remove_punct = TRUE, remove_symbols = TRUE, 
               remove_numbers = TRUE, remove_url = TRUE)
dfmt <- dfm(toks) |> 
    dfm_remove(stopwords("en")) |>
    dfm_remove("*@*") |>
    dfm_trim(max_docfreq = 0.1, docfreq_type = "prop")
print(dfmt)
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
```

### Distributed LDA

When `batch_size = 0.01`, the distributed algorithm allocates 1% of the
documents in the corpus to each processor. It uses all the processors by
default, but you can limit the number through
`options(seededlda_threads)`.

``` r

lda_dist <- textmodel_lda(dfmt, k = 10, batch_size = 0.01, verbose = TRUE)
#> Fitting LDA with 10 topics
#>  ...initializing
#>  ...using up to 28 threads for distributed computing
#>  ......allocating 81 documents to each thread
#>  ...Gibbs sampling in 2000 iterations
#>  ......iteration 100 elapsed time: 1.01 seconds (delta: 0.37%)
#>  ......iteration 200 elapsed time: 1.93 seconds (delta: 0.06%)
#>  ......iteration 300 elapsed time: 2.81 seconds (delta: 0.03%)
#>  ......iteration 400 elapsed time: 3.68 seconds (delta: 0.02%)
#>  ......iteration 500 elapsed time: 4.59 seconds (delta: 0.03%)
#>  ......iteration 600 elapsed time: 5.49 seconds (delta: 0.02%)
#>  ......iteration 700 elapsed time: 6.38 seconds (delta: 0.03%)
#>  ......iteration 800 elapsed time: 7.29 seconds (delta: 0.02%)
#>  ......iteration 900 elapsed time: 8.20 seconds (delta: 0.00%)
#>  ......iteration 1000 elapsed time: 9.11 seconds (delta: 0.02%)
#>  ......iteration 1100 elapsed time: 10.02 seconds (delta: 0.00%)
#>  ......iteration 1200 elapsed time: 10.94 seconds (delta: 0.01%)
#>  ......iteration 1300 elapsed time: 11.84 seconds (delta: 0.01%)
#>  ......iteration 1400 elapsed time: 12.75 seconds (delta: -0.00%)
#>  ......iteration 1500 elapsed time: 13.66 seconds (delta: -0.01%)
#>  ......iteration 1600 elapsed time: 14.56 seconds (delta: -0.00%)
#>  ......iteration 1700 elapsed time: 15.47 seconds (delta: 0.00%)
#>  ......iteration 1800 elapsed time: 16.39 seconds (delta: 0.01%)
#>  ......iteration 1900 elapsed time: 17.36 seconds (delta: 0.00%)
#>  ......iteration 2000 elapsed time: 18.33 seconds (delta: 0.02%)
#>  ...computing theta and phi
#>  ...complete
```

Despite the much shorter execution time, it identifies topic terms very
similar to [the standard
LDA](https://koheiw.github.io/seededlda/articles/pkgdown/basic.html#topic-terms).

``` r

knitr::kable(terms(lda_dist))
```

| topic1 | topic2 | topic3 | topic4 | topic5 | topic6 | topic7 | topic8 | topic9 | topic10 |
|:---|:---|:---|:---|:---|:---|:---|:---|:---|:---|
| per | india | joins | british | twitter | lavrov | grain | air | dpr | taiwan |
| fuel | indian | joined | johnson | photo | alliance | turkey | systems | civilians | chinese |
| stream | cooperation | journalist | finland | video | zelensky | africa | missile | shelling | beijing |
| nord | trade | hour | sweden | police | negotiations | african | missiles | plant | iraq |
| companies | delhi | talk | french | rights | agreements | sea | equipment | zaporozhye | south |
| crude | development | trump | truss | human | peskov | iran | training | lpr | east |
| pipeline | ties | author | macron | russians | spokesman | turkish | aircraft | biological | professor |
| imports | india’s | hunter | boris | refugees | proposals | saudi | army | mariupol | analyst |
| natural | summit | mark | say | nazi | minsk | wheat | vehicles | mediabank | university |
| cap | interests | spoke | leader | ukrainians | diplomatic | exports | pentagon | kherson | history |

### Distributed LDA with convergence detection

By default, the algorithm fits LDA through as many as 2000 iterations
for reliable results, but we can minimize the number using the
convergence detection mechanism to further speed up your analysis. When
`auto_iter = TRUE`, the algorithm stop inference on convergence
(`delta < 0`) and return the result.

``` r

lda_auto <- textmodel_lda(dfmt, k = 10, batch_size = 0.01, auto_iter = TRUE,
                          verbose = TRUE)
#> Fitting LDA with 10 topics
#>  ...initializing
#>  ...using up to 28 threads for distributed computing
#>  ......allocating 81 documents to each thread
#>  ...Gibbs sampling in up to 2000 iterations
#>  ......iteration 100 elapsed time: 1.00 seconds (delta: 0.37%)
#>  ......iteration 200 elapsed time: 1.89 seconds (delta: 0.07%)
#>  ......iteration 300 elapsed time: 2.77 seconds (delta: 0.04%)
#>  ......iteration 400 elapsed time: 3.67 seconds (delta: 0.02%)
#>  ......iteration 500 elapsed time: 4.56 seconds (delta: -0.01%)
#>  ...computing theta and phi
#>  ...complete
```

``` r

knitr::kable(terms(lda_auto))
```

| topic1 | topic2 | topic3 | topic4 | topic5 | topic6 | topic7 | topic8 | topic9 | topic10 |
|:---|:---|:---|:---|:---|:---|:---|:---|:---|:---|
| photo | british | grain | finland | per | russians | india | alliance | joins | dpr |
| mediabank | johnson | turkey | sweden | fuel | rights | taiwan | lavrov | joined | air |
| soviet | stream | sea | hunter | crude | law | chinese | zelensky | journalist | civilians |
| ap | nord | africa | twitter | companies | course | indian | negotiations | hour | systems |
| zelensky | german | iran | intelligence | imports | know | beijing | agreements | analyst | missile |
| nazi | truss | african | company | cap | say | biological | diplomatic | talk | shelling |
| children | congress | black | post | natural | human | cooperation | peskov | author | missiles |
| screenshot | boris | turkish | swedish | bank | important | south | spokesman | professor | army |
| twitter | bill | saudi | investigation | production | interests | research | minsk | mark | lpr |
| israel | chancellor | cooperation | business | costs | citizens | summit | proposals | spoke | artillery |

### References

- Newman, D., Asuncion, A., Smyth, P., & Welling, M. (2009). Distributed
  Algorithms for Topic Models. The Journal of Machine Learning Research,
  10, 1801–1828.
- Watanabe, K. (2023). Speed Up Topic Modeling: Distributed Computing
  and Convergence Detection for LDA, [working
  paper](https://blog.koheiw.net/wp-content/uploads/2023/05/Distributed-LDA-02.pdf).
