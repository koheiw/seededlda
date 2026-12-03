build_lda <- function(...) {

  args <- list(...)
  result <- list(
  	k = NULL,
  	max_iter = NULL,
  	last_iter = NULL,
  	auto_iter = NULL,
  	adjust_alpha = NULL,
  	alpha = NULL,
  	beta = NULL,
  	epsilon = NULL,
  	gamma = NULL,
  	phi = NULL,
  	theta = NULL,
  	words = NULL,
  	data = NULL,
  	ntoken = NULL,
  	batch_size = NULL,
  	concatenator = NULL,
  	call = NULL,
  	version = utils::packageVersion("seededlda")
  )
  for (m in intersect(names(result), names(args[["model"]])))
    result[m] <- args[["model"]][m]
  for (n in intersect(names(result), names(args)))
    result[n] <- args[n]
  class(result) <- c("textmodel_lda", "textmodel", "list")
  return(result)
}


build_seededlda <- function(...) {

  args <- list(...)
  result <- list(
	k = NULL,
	max_iter = NULL,
	last_iter = NULL,
	auto_iter = NULL,
	adjust_alpha = NULL,
	alpha = NULL,
	beta = NULL,
	epsilon = NULL,
	gamma = NULL,
	phi = NULL,
	theta = NULL,
	words = NULL,
	data = NULL,
	ntoken = NULL,
	batch_size = NULL,
	concatenator = NULL,
	dictionary = NULL,
	valuetype = NULL,
	case_insensitive = NULL,
	seeds = NULL,
	residual = NULL,
	weight = NULL,
	call = NULL,
	version = utils::packageVersion("seededlda")
  )
  for (m in intersect(names(result), names(args[["model"]])))
    result[m] <- args[["model"]][m]
  for (m in intersect(names(result), names(args))) {
    result[m] <- args[m]
  }
  class(result) <- c("textmodel_lda", "textmodel", "list")
  return(result)
}

