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
    old = seededlda.old::textmodel_lda(
    	dfmt, k = 20, verbose = TRUE, batch_size = 0.01,
    	max_iter = 500,
    ),
    new = seededlda::textmodel_lda(
    	dfmt, k = 20, verbose = TRUE, batch_size = 0.01,
    	max_iter = 500,
    ),
    times = 3
)

microbenchmark::microbenchmark(
	dfm = seededlda::textmodel_lda(
		dfmt, k = 20, verbose = TRUE, batch_size = 0.01,
		max_iter = 500,
	),
	tokens = seededlda::textmodel_lda(
		toks, k = 20, verbose = TRUE, batch_size = 0.01,
		max_iter = 500,
	),
	times = 3
)

lda_dfmt <- seededlda::textmodel_lda(
	dfmt, k = 20, verbose = TRUE, batch_size = 0.01, max_iter = 100
)
lda_toks <- seededlda::textmodel_lda(
	toks, k = 20, verbose = TRUE, batch_size = 0.01, max_iter = 100
)

