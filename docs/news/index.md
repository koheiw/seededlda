# Changelog

## Changes in v1.5.1

CRAN release: 2026-12-11

- Specify the random number generator in C++ to produce consistent
  results across platforms including Clang-based systems such as MacOS.

## Changes in v1.5.0

CRAN release: 2026-12-09

- Significantly reduce the execution time of distributed LDA by
  improving random number generation.
- Add `include_data` to reduce the size of the fitted objects when it is
  set to `FALSE`.
- Replace for-loops with Armadillo’s vectorized operations to simplify
  the C++ code.
- Make the structure of `textmodel_lda` objects more consistent.

## Changes in v1.4.4

CRAN release: 2026-05-28

- Fix texts to pass checks on CRAN.

## Changes in v1.4.3

CRAN release: 2025-09-28

- Add `as.dictionary` to create a dictionary object from topic terms.
- Suppress messages from internal functions.
- Move **quanteda** from Depends to Imports.

## Changes in v1.4.2

CRAN release: 2025-01-07

- Fix tests for **quanteda** v4.2.0.

## Changes in v1.4.1

CRAN release: 2024-09-06

- Fix regression in 1.4.0 on Linux-like OS.

## Changes in v1.4.0

CRAN release: 2024-09-05

- Use configure to link the TBB library on MacOS.
- Add `adjust_alpha` as an experimental argument to optimize `alpha`
  automatically.
- Add `update_model` to update terms of existing models to classify
  documents with unseen words more accurately.

## Changes in v1.3.2

CRAN release: 2024-07-03

- Improve the way to convert `std::vector` to `arma::mat`.

## Changes in v1.3.1

CRAN release: 2024-06-25

- Fix C++ code for Armadillo v14.

## Changes in v1.3.0

CRAN release: 2024-06-19

- Add
  [`perplexity()`](https://koheiw.github.io/seededlda/reference/perplexity.md)
  to compute perplexity scores of fitted LDA models.
- Improve documentation.

## Changes in v1.2.1

CRAN release: 2024-04-11

- Fix tests on systems when the TBB library is unavailable.

## Changes in v1.2.0

CRAN release: 2024-04-10

- The RcppParallel package is no longer required as the TBB library in
  the operating system (Linux and MacOS) or Rtools (Windows) is used.
- Linux and MacOS must have the TBB library to enable parallel computing
  before installing this package from the source.

## Changes in v1.1.1

- Allow `alpha` and `beta` to be a vector for asymmetric Dirichlet
  priors.

## Changes in v1.1.0

CRAN release: 2023-07-01

- Remove `uniform` to simplify the computation of seed word weights.
- Add `levels` argument to better handle hierarchical dictionaries.

## Changes in v1.0.1

CRAN release: 2023-06-12

- Fix the error when
  [`textmodel_seqlda()`](https://koheiw.github.io/seededlda/reference/textmodel_seqlda.md)
  is called.
- Save values in the Array object in double to avoid rounding error
  ([\#60](https://github.com/koheiw/seededlda/issues/60)).

## Changes in v1.0.0

CRAN release: 2023-05-31

- Add `auto_iter` to
  [`textmodel_seededlda()`](https://koheiw.github.io/seededlda/reference/textmodel_seededlda.md)
  and
  [`textmodel_lda()`](https://koheiw.github.io/seededlda/reference/textmodel_lda.md)
  to stop Gibbs sampling automatically before `max_iter` is reached.
- Add `batch_size` to
  [`textmodel_seededlda()`](https://koheiw.github.io/seededlda/reference/textmodel_seededlda.md)
  and
  [`textmodel_lda()`](https://koheiw.github.io/seededlda/reference/textmodel_lda.md)
  to enable the distributed LDA algorithm for parallel computing.

## Changes in v0.9.0

CRAN release: 2023-04-30

- Add the gamma parameter to
  [`textmodel_seededlda()`](https://koheiw.github.io/seededlda/reference/textmodel_seededlda.md)
  and
  [`textmodel_lda()`](https://koheiw.github.io/seededlda/reference/textmodel_lda.md)
  for sequential classification.
- Add
  [`textmodel_seqlda()`](https://koheiw.github.io/seededlda/reference/textmodel_seqlda.md)
  as as short cut for `textmodel_lda(gamma = 0.5)`.
- Improve the calculation of weights for seed words.
- Add the `regularize` argument to
  [`divergence()`](https://koheiw.github.io/seededlda/reference/divergence.md)
  for the regularized topic divergence measure.

## Changes in v0.8.4

CRAN release: 2023-03-23

- Fix for deprecation in Matrix 1.5-4.

## Changes in v0.8.3

CRAN release: 2023-03-17

- Add `data_corpus_moviereviews` to the package to reduce dependency.

## Changes in v0.8.2

CRAN release: 2022-10-09

- Add `min_prob` and `select` to
  [`topics()`](https://koheiw.github.io/seededlda/reference/topics.md)
  for greater flexibility
- Change the divergence measure from Kullback-Leibler to Jensen-Shannon.
- Add `weighted`, `min_size`, `select` to
  [`divergence()`](https://koheiw.github.io/seededlda/reference/divergence.md)
  for regularized topic divergence scores.

## Changes in v0.8.1

CRAN release: 2022-03-28

- Change
  [`textmodel_seededlda()`](https://koheiw.github.io/seededlda/reference/textmodel_seededlda.md)
  to set positive integer values to `residual`.
- Fix a bug in
  [`textmodel_seededlda()`](https://koheiw.github.io/seededlda/reference/textmodel_seededlda.md)
  that ignores n-grams when `concatenator` is not “\_“.
- Change
  [`topics()`](https://koheiw.github.io/seededlda/reference/topics.md)
  to return document names.
- Add
  [`divergence()`](https://koheiw.github.io/seededlda/reference/divergence.md)
  to optimize the number of topics or the seed words
  ([\#26](https://github.com/koheiw/seededlda/issues/26)).

## Changes in v0.8.0

CRAN release: 2022-01-07

- Add the `model` argument to
  [`textmodel_lda()`](https://koheiw.github.io/seededlda/reference/textmodel_lda.md)
  to replace [`predict()`](https://rdrr.io/r/stats/predict.html).

## Changes in v0.7.0

- Change the `textmodel_seededlda` object to save dictionary and related
  settings ([\#18](https://github.com/koheiw/seededlda/issues/18))

## Changes in v0.6.0

CRAN release: 2021-04-08

- Add [`predict()`](https://rdrr.io/r/stats/predict.html) to identify
  topics of unseen documents
  ([\#9](https://github.com/koheiw/seededlda/issues/9))
- Allow selecting seed words based on their frequencies using
  [`dfm_trim()`](https://quanteda.io/reference/dfm_trim.html) in
  [`textmodel_seededlda()`](https://koheiw.github.io/seededlda/reference/textmodel_seededlda.md)
  via `...` ([\#8](https://github.com/koheiw/seededlda/issues/8))

## Changes in v0.5.1

CRAN release: 2020-12-17

- Change
  [`topics()`](https://koheiw.github.io/seededlda/reference/topics.md)
  to return factor with NA for empty documents
- Fix a bug in initializing LDA that leads to incorrect phi
  ([\#4](https://github.com/koheiw/seededlda/issues/4) and
  [\#6](https://github.com/koheiw/seededlda/issues/6))

## Changes in v0.5

CRAN release: 2020-09-10

- Implement original LDA estimator using the LDAGibbs++ library
