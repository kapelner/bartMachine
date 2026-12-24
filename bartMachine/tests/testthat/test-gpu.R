# The way to the GPU and back to the CPU from R. The comparisons of the results are in cpp_tests/test_gpu.cpp, which does not need a GPU either.

test_that("the CPU predicts, with the same results, if a GPU is asked for and its library is missing", {
  set.seed(1)
  X = data.frame(x1 = runif(1200), x2 = runif(1200))
  y = 3 * X$x1 + rnorm(1200)
  model = bartMachine(X[1:200, ], y[1:200], num_trees = 50, num_burn_in = 50, num_iterations_after_burn_in = 500, seed = 1, verbose = FALSE)
  withr::local_envvar(BARTMACHINE_GPU = NA, BARTMACHINE_GPU_LIBRARY = NA)
  predicted = predict(model, X)
  expect_match(bart_machine_gpu_status(), "^CPU \\(no GPU was asked for\\)")
  withr::local_envvar(BARTMACHINE_GPU = "auto", BARTMACHINE_GPU_LIBRARY = file.path(tempdir(), "no_such_library"))
  expect_identical(predict(model, X), predicted)
  expect_match(bart_machine_gpu_status(), "^CPU \\(the GPU library could not be loaded")
})

test_that("the GPU is chosen, and the GPUs are listed", {
  withr::local_envvar(BARTMACHINE_GPU = NA, BARTMACHINE_GPU_LIBRARY = file.path(tempdir(), "no_such_library"))
  withr::defer(set_bart_machine_gpu("off", verbose = FALSE))
  expect_output(set_bart_machine_gpu("off"), "bartMachine predicts on: CPU (no GPU was asked for)", fixed = TRUE)
  expect_silent(set_bart_machine_gpu("auto", verbose = FALSE))
  expect_match(bart_machine_gpu_status(), "^CPU \\(the GPU library could not be loaded")
  expect_error(set_bart_machine_gpu("cuda"), "gpu")
  devices = bart_machine_gpu_devices()
  expect_named(devices, c("name", "vendor", "backend", "precision", "integrated", "memory"))
  expect_equal(nrow(devices), 0)
})
