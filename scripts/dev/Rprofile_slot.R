# Used as R_PROFILE_USER by compute_slot.sh: reads the user's own profile, then gives bartMachine the slot's thread count.
local({
  own <- Sys.getenv("R_PROFILE_USER_ORIGINAL", path.expand("~/.Rprofile"))
  if (nzchar(own) && file.exists(own)) sys.source(own, envir = globalenv())
  threads <- suppressWarnings(as.integer(Sys.getenv("BARTMACHINE_THREADS")))
  if (!is.na(threads) && threads >= 1) {
    setHook(packageEvent("bartMachine", "onLoad"), function(...) bartMachine::set_bart_machine_num_cores(threads, verbose = FALSE))
  }
})
