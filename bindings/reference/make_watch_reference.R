# Writes what R plots with bart_machine_watch(), for bart_plot_build(): Rscript make_watch_reference.R
# It needs ggplot2 but no installed bartMachine: it takes plot_background_draws() and what that calls from this checkout's R code.
# The draws are not of a model but of the formulas below, which cpp_tests/test_bindings.cpp has too, so that the test can give both the same.
# watch/plots.txt, fields separated by tabs, a line for each of the following per case:
#   text  <case> <title> <subtitle> <x label> <y label> <title of the legend>    a line break is written as \n
#   ylim  <case> <lower> <upper>                                                 before ggplot2's 5%
#   chain <case> <label> <color> <points> <first x> <second x> <last x> <sum of y>
#   vline <case> <x or none> <color>
# Numbers as %.17g.
here = local({ a = commandArgs(FALSE); f = sub("^--file=", "", a[grep("^--file=", a)]); if (length(f)) dirname(normalizePath(f)) else "." })
from = new.env()
for (file in c("bart_package_background.R", "bart_package_convergence.R")){
	for (e in parse(file.path(here, "..", "..", "R", "R", file))){
		if (is.call(e) && identical(e[[1]], as.name("=")) && is.call(e[[3]]) && identical(e[[3]][[1]], as.name("function"))) eval(e, from)
	}
}
quantile = stats::quantile

# of iteration t (from 0) of chain c (from 1): far off at the start, as real ones are
sigsq_of = function(t, c) 1 + c / 8 + 32 / (1 + t) + ((t * 37 + c * 11) %% 64) / 64
num_leaves_of = function(t, c) 50 + 10 * c + (t * 37 + c * 11) %% 64
draws_of = function(lasts, sigsq){
	do.call(rbind, lapply(seq_along(lasts), function(c){
		if (is.na(lasts[c])) return(NULL)
		t = 0 : lasts[c]
		d = data.frame(chain = c, iteration = t)
		if (sigsq) d$sigsq = sigsq_of(t, c)
		d$num_leaves = num_leaves_of(t, c)
		d
	}))
}
convergence_of = function(quantity, rhat, ess_bulk, num_chains, num_draws_per_chain, every = 1, reason = NA_character_){
	list(diagnostics = data.frame(quantity = quantity, rhat = rhat, ess_bulk = ess_bulk), num_chains = num_chains, num_draws_per_chain = num_draws_per_chain, every = every,
		reason = reason)
}
both = c("f(x)", "sigma^2")
cases = list(
	thinned = list(lasts = c(2600, 2300), sigsq = TRUE, burn_in = 250, convergence = convergence_of(both, c(1.0123, 1.0049), c(812.4, 1502.6), 2, 2051)),
	burning_in = list(lasts = c(40, 12, NA, 33), sigsq = FALSE, burn_in = 250, convergence = convergence_of("f(x)", NaN, NaN, 4, 0, reason = "too few draws after the burn-in")),
	at_the_end_of_the_burn_in = list(lasts = 250, sigsq = TRUE, burn_in = 250, convergence = NULL),
	last_unthinned = list(lasts = 999, sigsq = TRUE, burn_in = 0, convergence = convergence_of(both, c(1, NaN), c(1234567, NaN), 1, 999)),
	first_thinned = list(lasts = 1000, sigsq = TRUE, burn_in = 100, convergence = convergence_of(both, c(1.1, 1.2), c(11, 12), 1, 901)),
	many = list(lasts = rep(12345, 8), sigsq = TRUE, burn_in = 1000, convergence = convergence_of(both, c(1.0004, 1.0312), c(16000.4, 912.5), 8, 11346, every = 5)))

number = function(x) sprintf("%.17g", x)
one_line = function(x) gsub("\n", "\\\\n", if (is.null(x)) "" else x)
lines = character(0)
add = function(...) lines <<- c(lines, paste(..., sep = "\t"))
for (name in names(cases)){
	case = cases[[name]]
	p = from$plot_background_draws(draws_of(case$lasts, case$sigsq), case$burn_in, case$convergence)
	built = ggplot2::ggplot_build(p)
	labels = ggplot2::get_labs(p)
	add("text", name, labels$title, one_line(labels$subtitle), labels$x, labels$y, labels$colour)
	add("ylim", name, number(p$coordinates$limits$y[1]), number(p$coordinates$limits$y[2]))
	d = built$data[[1]]
	stopifnot(d$alpha == 0.7, d$linewidth == 0.3)
	chains = levels(p$data$chain)
	for (g in seq_along(chains)){
		one = d[d$group == g, ]
		add("chain", name, chains[g], one$colour[1], nrow(one), number(one$x[1]), number(one$x[2]), number(one$x[nrow(one)]), number(sum(one$y)))
	}
	if (length(built$data) == 2) add("vline", name, number(built$data[[2]]$xintercept), built$data[[2]]$colour) else add("vline", name, "none", "")
}
con = file(file.path(here, "watch", "plots.txt"), "wb") #the same line ends everywhere
writeLines(lines, con)
close(con)
