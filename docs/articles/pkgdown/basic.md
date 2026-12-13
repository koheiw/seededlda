# Introduction to seededlda

**seededlda** was created mainly for semi-supervised topic modeling but
it can perform unsupervised topic modeling too. I explain the basic
functions of the package taking unsupervised LDA (Latent Dirichlet
Allocation) as an example in this page and discuss semi-supervised LDA
in [a separate
page](https://koheiw.github.io/seededlda/articles/pkgdown/seeded.md).

### Preperation

We use [the corpus of Sputnik
articles](https://www.dropbox.com/s/abme18nlrwxgmz8/data_corpus_sputnik2022.rds?dl=1)
about Ukraine in the examples. In the preprocessing, we remove
grammatical words `stopwords("en")`, email addresses `"*@*` and words
that occur in more than 10% of documents `max_docfreq = 0.1` from the
document-feature matrix (DFM).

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

### Standard LDA

You can fit LDA on the DFM only by setting the number of topics `k = 10`
to identify. When `verbose = TRUE`, it shows the progress of the
inference through iterations. It takes long time to fit LDA on a large
corpus, but the [distributed
algorithm](https://koheiw.github.io/seededlda/articles/pkgdown/distributed.md)
will speed up your analysis dramatically.

``` r

lda <- textmodel_lda(dfmt, k = 10, verbose = TRUE)
```

    #> Fitting LDA with 10 topics
    #>  ...initializing
    #>  ...Gibbs sampling in 2000 iterations
    #>  ......iteration 100 elapsed time: 8.41 seconds (delta: 0.10%)
    #>  ......iteration 200 elapsed time: 15.80 seconds (delta: 0.04%)
    #>  ......iteration 300 elapsed time: 23.07 seconds (delta: 0.02%)
    #>  ......iteration 400 elapsed time: 30.31 seconds (delta: 0.02%)
    #>  ......iteration 500 elapsed time: 37.51 seconds (delta: -0.00%)
    #>  ......iteration 600 elapsed time: 45.05 seconds (delta: 0.01%)
    #>  ......iteration 700 elapsed time: 52.68 seconds (delta: -0.00%)
    #>  ......iteration 800 elapsed time: 59.85 seconds (delta: -0.03%)
    #>  ......iteration 900 elapsed time: 67.17 seconds (delta: -0.01%)
    #>  ......iteration 1000 elapsed time: 74.42 seconds (delta: 0.00%)
    #>  ......iteration 1100 elapsed time: 81.82 seconds (delta: 0.00%)
    #>  ......iteration 1200 elapsed time: 89.14 seconds (delta: -0.01%)
    #>  ......iteration 1300 elapsed time: 96.32 seconds (delta: 0.00%)
    #>  ......iteration 1400 elapsed time: 103.63 seconds (delta: -0.01%)
    #>  ......iteration 1500 elapsed time: 110.81 seconds (delta: 0.00%)
    #>  ......iteration 1600 elapsed time: 118.10 seconds (delta: 0.03%)
    #>  ......iteration 1700 elapsed time: 125.33 seconds (delta: 0.01%)
    #>  ......iteration 1800 elapsed time: 132.58 seconds (delta: 0.01%)
    #>  ......iteration 1900 elapsed time: 139.81 seconds (delta: 0.01%)
    #>  ......iteration 2000 elapsed time: 147.03 seconds (delta: 0.01%)
    #>  ...computing theta and phi
    #>  ...complete

### Topic terms

Once the model is fit, you can can interpret the topics by reading the
most salient words in the topics.
[`terms()`](https://koheiw.github.io/seededlda/reference/terms.md) shows
words that are most frequent in each topic at the top of the matrix.

``` r

knitr::kable(terms(lda))
```

| topic1 | topic2 | topic3 | topic4 | topic5 | topic6 | topic7 | topic8 | topic9 | topic10 |
|:---|:---|:---|:---|:---|:---|:---|:---|:---|:---|
| per | azov | joins | french | taiwan | alliance | india | air | trump | british |
| stream | mediabank | joined | iran | chinese | lavrov | grain | systems | hunter | johnson |
| nord | civilians | journalist | biological | beijing | finland | indian | missile | congress | twitter |
| fuel | video | hour | saudi | interests | sweden | cooperation | missiles | democrats | truss |
| crude | mariupol | talk | israel | strategic | negotiations | africa | dpr | republicans | german |
| pipeline | photo | author | research | say | peskov | trade | lpr | republican | boris |
| companies | killed | analyst | macron | soviet | agreements | sea | plant | bill | chancellor |
| natural | human | spoke | france | never | proposals | african | zaporozhye | biden’s | photo |
| imports | crimes | mark | intelligence | know | zelensky | summit | equipment | election | sunak |
| cap | battalion | sean | activities | course | spokesman | south | artillery | senate | london |

### Document topics

You can also predict the topics of documents using
[`topics()`](https://koheiw.github.io/seededlda/reference/topics.md). I
recommend extracting the document variables from the DFM in the fitted
object `lda$data` and saving the topics in the data.frame.

``` r

dat <- docvars(lda$data)
dat$topic <- topics(lda)
```

``` r

knitr::kable(head(dat[,c("date", "topic", "head")], 10))
```

| date | topic | head |
|:---|:---|:---|
| 2022-01-31 | topic6 | Biden: US Desires Diplomacy But ‘Ready No Matter What Happens’ If Ukraine Tensions Worsen |
| 2022-01-31 | topic1 | EU Trade Commissioner Says Nord Stream 2 ‘on Pause’ Pending Review of Compliance With European Laws |
| 2022-01-31 | topic6 | Russian Assets in UK May Be Frozen in Accordance With New Sanctions Bill, Foreign Secretary Says |
| 2022-01-31 | topic9 | Hunter Biden Was Reportedly Subpoenaed Over Dealings With China a Year Before Presidential Election |
| 2022-01-31 | topic6 | US Urges UN Security Council to Act on Ukraine Crisis as Russia Denies Invasion Claims |
| 2022-01-31 | topic6 | UN Security Council Holds Meeting on Ukrainian Crisis |
| 2022-01-31 | topic5 | The Depth of US Cold War Thinking and Murder of JFK |
| 2022-01-31 | topic6 | UK PM Johnson Says He Will Tell Putin to ‘Step Back From the Brink’ in Ukraine |
| 2022-01-31 | topic10 | Kremlin on UK Sanctions Threat: Attack on Russian Businesses Means There Will Be Retaliation |
| 2022-01-31 | topic6 | Ukraine Crisis Escalation Forces Boris Johnson to Cancel Visit to Japan, Reports Say |

### References

- Heinrich, G. (2008). Parameter estimation for text analysis.
  <http://www.arbylon.net/publications/text-est.pdf>
- Watanabe, K., & Baturo, A. (2023). Seeded Sequential LDA: A
  Semi-Supervised Algorithm for Topic-Specific Analysis of Sentences.
  Social Science Computer Review.
  <https://doi.org/10.1177/08944393231178605>
