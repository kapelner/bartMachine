# Makes the fixtures of models saved by bartMachine releases before 1.4.4, which load through the lenient loader
# (LenientDeserializer, see check_serialization()):
#   bartMachine_1.3.6_serialized.rds               regression and classification, saved by 1.3.6
#   bartMachine_1.4.3_serialized.rds               regression and classification, saved by 1.4.3
#   bartMachine_1.4.1_classification_serialized.rds a classification model saved by 1.4.1, which must be refused
# Run it in a fresh R session with only that release installed in the library given:
#   Rscript make_bartMachine_legacy_serialized.R <library of bartMachine 1.3.6, 1.4.1 or 1.4.3> <output .rds>
# The models are as small as in make_bartMachine_1.4.4_serialized.R (n = 30, 5 trees, 10 kept samples).
args = commandArgs(TRUE)
options(java.parameters = c("-Xmx1g", "--add-modules=jdk.incubator.vector"))
library(bartMachine, lib.loc = args[1])
version = as.character(packageVersion("bartMachine", lib.loc = args[1]))
stopifnot(version %in% c("1.3.6", "1.4.1", "1.4.3"))
set_bart_machine_num_cores(2)
set.seed(1)
n = 30
X = data.frame(x1 = runif(n), x2 = runif(n))
y = 2 * X$x1 + rnorm(n, sd = 0.1)
y_class = factor(ifelse(X$x1 + rnorm(n, sd = 0.2) > 0.5, "yes", "no"))
X_new = X[1:3, ]
fit = function(response){
	set.seed(1) #these releases drew the libraries of random draws from R's generator
	bartMachine(X, response, num_trees = 5, num_burn_in = 5, num_iterations_after_burn_in = 10, serialize = TRUE,
		verbose = FALSE, seed = 1)
}
bm_cls = fit(y_class)
fixture = list(version = version, X_new = X_new, bm_cls = bm_cls, prob_cls = predict(bm_cls, X_new, type = "prob", verbose = FALSE))
if (version != "1.4.1"){ #1.4.1 only for its (wrongly fit, so refused) classification model
	bm_reg = fit(y)
	fixture = c(fixture, list(bm_reg = bm_reg, pred_reg = predict(bm_reg, X_new), sigsqs = get_sigsqs(bm_reg)))
}
saveRDS(fixture, args[2], compress = "xz")
