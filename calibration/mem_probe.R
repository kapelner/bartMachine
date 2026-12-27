# The memory probe of the calibration study (competitors.R's mem_probe()): runs one package's fit, exactly as the study
# runs it (competitors.R's fit_predict_<pkg>), in a fresh R process and writes its peak memory in MB.
#
#   Rscript calibration/mem_probe.R <input.rds> <output.rds>
#
# The input holds the package, the data, the seed, the type and the study's settings. The package and the data are
# loaded first; then R's garbage is collected, R's peak heap count is reset and so is the process's peak resident set
# size (VmHWM; writing 5 to /proc/self/clear_refs, Linux >= 4.0). After the fit:
#   mem_r  R's peak heap use during the fit above its use before it (gc's "max used"): exact, R counts its own objects
#   mem    the fit's peak memory: the larger of the rise of the peak resident size above the resident size before the
#          fit (R and compiled allocations alike, on all threads) and mem_r. Both are lower bounds: memory the process
#          freed while loading and reuses does not raise its resident size, and R's count leaves out compiled code.
args <- commandArgs(trailingOnly = TRUE)
inp <- readRDS(args[1])
.libPaths(inp$lib)
for (nm in names(inp$settings)) assign(nm, inp$settings[[nm]], envir = globalenv())
source(file.path(inp$dir, "competitors.R"))
for (f in inp$sources) source(file.path(inp$dir, f))  # e.g. study_multiclass.R, whose adapters fit_predict_mc_* are there

ns <- if (!is.null(inp$ns)) inp$ns else if (startsWith(inp$pkg, "bartMachine")) "bartMachine" else inp$pkg
suppressMessages(loadNamespace(ns))
if (ns == "bartMachine") suppressMessages(library(bartMachine))  # the multiclass adapters call bartMachine() unqualified
if (ns == "bartMachine") bartMachine::set_bart_machine_num_cores(inp$cores, verbose = FALSE)
fit_predict <- get(paste0("fit_predict_", inp$pkg))
X <- inp$X; y <- inp$y; X_test <- inp$X_test; seed <- inp$seed; type <- inp$type; cores <- inp$cores
rm(inp)

kb <- function(field) {
  line <- grep(paste0("^", field, ":"), readLines("/proc/self/status", warn = FALSE), value = TRUE)
  as.numeric(gsub("[^0-9]", "", line[1]))
}
g <- gc(full = TRUE, reset = TRUE)
r0 <- sum(g[, 2])
writeLines("5", "/proc/self/clear_refs")
rss0 <- kb("VmRSS")
res <- fit_predict(X, y, X_test, seed, type, cores)
rss_rise <- (kb("VmHWM") - rss0) / 1024
mem_r <- max(0, sum(gc()[, 6]) - r0)
saveRDS(list(mem = max(rss_rise, mem_r), mem_r = mem_r), args[2])
