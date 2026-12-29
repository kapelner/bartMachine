.onLoad = function(libname, pkgname){
	assign("bartMachine_globals", new.env(), envir = parent.env(environment()))
}

.onAttach = function(libname, pkgname){
	if (isTRUE(getOption("bartMachine.verbose", TRUE))){ #quiet mode (?bartMachine)
		packageStartupMessage("Welcome to bartMachine v", packageVersion("bartMachine"), "!")
	}
}

.onUnload = function(libpath){
	bart_background_forget_cpp("") #no thread may run the engine's code once it is gone
}
