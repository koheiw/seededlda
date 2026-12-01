require(quanteda)
require(seededlda)

corp <- data_corpus_moviereviews[1:500] |>
	corpus_reshape()

toks <- tokens(corp,
			   remove_punct = TRUE,
			   remove_symbols = TRUE,
			   remove_number = TRUE, padding = FALSE)

dict <- dictionary(list(romance = c("love*", "couple*"),
						sifi = c("alien*", "star", "space")))
dfmt <- dfm(toks) |>
	dfm_remove(stopwords(), min_nchar = 2)

test_that("seedwords works in the same way", {

	skip_if_not_installed("seededlda.old")

	set.seed(1234)
	lda0 <- seededlda.old::textmodel_seededlda(
		dfmt, dict, residual = 1,
		auto_iter = TRUE, verbose = FALSE) # v1.4.4
	topic0 <- topics(lda0)

	set.seed(1234)
	lda <- seededlda::textmodel_seededlda(
		dfmt, dict, residual = 1,
		auto_iter = TRUE, verbose = FALSE) # current
	topic <- topics(lda)

	expect_gt(mean(topic == topic0, na.rm = TRUE), 0.99)
	expect_equal(mean(lda$theta - lda0$theta), 0)
	expect_equal(mean(lda$phi - lda0$phi), 0)
	expect_equal(lda$last_iter - lda0$last_iter, 0)

})

test_that("gamma works in the same way", {

	skip_if_not_installed("seededlda.old")

	set.seed(1234)
	lda0 <- seededlda.old::textmodel_seededlda(
		dfmt, dict, residual = 1, gamma = 0.5,
		auto_iter = TRUE, verbose = FALSE) # v1.4.4
	topic0 <- topics(lda0)

	set.seed(1234)
	lda <- seededlda::textmodel_seededlda(
		dfmt, dict, residual = 1, gamma = 0.5,
		auto_iter = TRUE, verbose = FALSE) # current
	topic <- topics(lda)

	expect_gt(mean(topic == topic0, na.rm = TRUE), 0.99)
	expect_equal(mean(lda$theta - lda0$theta), 0)
	expect_equal(mean(lda$phi - lda0$phi), 0)
	expect_equal(lda$last_iter - lda0$last_iter, 0)

})

test_that("adjust_alpha works in the same way", {

	skip_if_not_installed("seededlda.old")

	set.seed(1234)
	lda0 <- seededlda.old::textmodel_seededlda(
		dfmt, dict, residual = 1, adjust_alpha = 0.25,
		auto_iter = TRUE, verbose = FALSE) # v1.4.4
	topic0 <- topics(lda0)
	term0 <- terms(lda0)

	set.seed(1234)
	lda <- seededlda::textmodel_seededlda(
		dfmt, dict, residual = 1, adjust_alpha = 0.25,
		auto_iter = TRUE, verbose = FALSE) # current
	topic <- topics(lda)
	term <- terms(lda)

	expect_gt(mean(topic == topic0, na.rm = TRUE), 0.99)
	expect_equal(mean(lda$theta - lda0$theta), 0)
	expect_equal(mean(lda$phi - lda0$phi), 0)
	expect_equal(lda$last_iter - lda0$last_iter, 0)

})

test_that("batch_size works in the same way", {

	skip_if_not_installed("seededlda.old")
	skip("distributed LDA cannot produce the same result")

	set.seed(1234)
	lda0 <- seededlda.old::textmodel_seededlda(
		dfmt, dict, residual = 1, batch_size = 0.1,
		auto_iter = FALSE, max_iter = 500, verbose = FALSE) # v1.4.4
	topic0 <- topics(lda0)

	set.seed(1234)
	lda <- seededlda::textmodel_seededlda(
		dfmt, dict, residual = 1, batch_size = 0.1,
		auto_iter = FALSE, max_iter = 500, verbose = FALSE) # current
	topic <- topics(lda)

	expect_gt(mean(topic == topic0, na.rm = TRUE), 0.70)
	expect_equal(mean(lda$theta - lda0$theta), 0, tolerance = 0.001)
	expect_equal(mean(lda$phi - lda0$phi), 0, tolerance = 0.001)
	#expect_equal(lda$last_iter - lda0$last_iter, 0)

})
