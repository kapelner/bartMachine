#The engine keeps the unpacked trees of the last models (UnpackedTrees in src/rcpp_bart.cpp), so that predictions one after the other unpack them once.
#Whatever is kept, predictions must be those of the model that is asked.

kept = function() as.integer(bartMachine:::bart_unpacked_trees_cpp(FALSE)[["models"]])
forget = function() bartMachine:::clear_prediction_cache()
engine_mean = function(model, X) bartMachine:::bart_posterior_mean_cpp(model$fit$forest, as.matrix(X), 1L)
set.seed(1)
trees_X = data.frame(a = runif(60), b = runif(60))
trees_y = trees_X$a + rnorm(60, sd = 0.1) #the same for all, as the predictions depend on its range too
trees_fit = function(seed) bartMachine(trees_X, trees_y, num_trees = 5, num_burn_in = 20, num_samples = 30, seed = seed, verbose = FALSE)

test_that("kept trees give the same predictions as unpacking them again", {
	m = trees_fit(1)
	forget()
	fresh = engine_mean(m, trees_X)
	expect_identical(kept(), 1L)
	expect_identical(engine_mean(m, trees_X), fresh)
	expect_identical(kept(), 1L)
	copy = m
	copy$note = "changed elsewhere" #a copied model shares its trees
	expect_identical(engine_mean(copy, trees_X), fresh)
	expect_identical(kept(), 1L)
	expect_identical(engine_mean(unserialize(serialize(m, NULL)), trees_X), fresh)
	forget()
	expect_identical(kept(), 0L)
})

test_that("a changed model never uses the trees kept of another", {
	m = trees_fit(1)
	other = trees_fit(2)
	forget()
	fresh = engine_mean(m, trees_X)
	fresh_other = engine_mean(other, trees_X)
	expect_false(identical(fresh, fresh_other))
	#the trees of another model in place of its own
	changed = m
	changed$fit$forest$bytes = other$fit$forest$bytes
	expect_identical(engine_mean(changed, trees_X), fresh_other)
	#single bytes changed in place, in a vector that only this model holds: R must copy it, and what is damaged must be found out
	alone = unserialize(serialize(m, NULL))
	expect_identical(engine_mean(alone, trees_X), fresh)
	size = length(alone$fit$forest$bytes)
	alone$fit$forest$bytes[seq_len(size)] = as.raw(255)
	expect_error(engine_mean(alone, trees_X))
	expect_error(engine_mean(alone, trees_X))
	#the numbers beside the trees
	alone = m
	alone$fit$forest$num_samples = 29L
	expect_error(engine_mean(alone, trees_X))
	expect_identical(engine_mean(m, trees_X), fresh)
})

test_that("nothing of the kept trees is in the model", {
	m = trees_fit(1)
	forget()
	before = serialize(m, NULL)
	engine_mean(m, trees_X)
	expect_identical(serialize(m, NULL), before)
})

test_that("an interrupted prediction leaves the kept trees usable", {
	skip_on_cran()
	m = trees_fit(1)
	forget()
	fresh = engine_mean(m, trees_X)
	many = trees_X[rep(seq_len(60), 50000), ]
	stopped = tryCatch({
		setTimeLimit(elapsed = 0.15, transient = TRUE)
		for (i in 1 : 1000) engine_mean(m, many)
		FALSE
	}, interrupt = function(e) TRUE, error = function(e) TRUE, finally = setTimeLimit()) #in the engine the limit is an interrupt, in R an error
	expect_true(stopped)
	expect_identical(engine_mean(m, trees_X), fresh)
})

test_that("the memory of the kept trees is limited", {
	m = trees_fit(1)
	forget()
	fresh = engine_mean(m, trees_X)
	size = bartMachine:::bart_unpacked_trees_cpp(FALSE)[["bytes"]]
	#many copies of the trees, each in a vector of its own
	copies = as.integer(ceiling(2^26 / size)) + 5L
	bytes = serialize(m$fit$forest, NULL)
	x = as.matrix(trees_X[1, ])
	for (i in seq_len(copies)) bartMachine:::bart_posterior_mean_cpp(unserialize(bytes), x, 1L)
	expect_lt(kept(), copies)
	expect_lte(bartMachine:::bart_unpacked_trees_cpp(FALSE)[["bytes"]], 2^26)
	expect_identical(engine_mean(m, trees_X), fresh)
	forget()
})
