require(quanteda)
require(seededlda)

corp <- readRDS("~/Corpus/data_corpus_guardian2016-10k.rds")

toks <- tokens(corp,
               remove_punct = TRUE,
               remove_symbols = TRUE,
               remove_number = TRUE, xptr = TRUE) |>
		tokens_tolower()
dfmt <- dfm(toks)

microbenchmark::microbenchmark(
    dfm = textmodel_lda(
    	dfmt, k = 20, verbose = TRUE, batch_size = 0.01,
    	max_iter = 500
    ),
    tokens = textmodel_lda(
    	toks, k = 20, verbose = TRUE, batch_size = 0.01,
    	max_iter = 500
    ),
    times = 3
)
