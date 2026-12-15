##evaluate a call into bartMachine's Java engine and turn a Java exception into a readable R error
##e.g. bart_java_call(.jcall(java_bart_machine, "V", "Build"), "building the model")
##
##This is needed as rJava (as of 1.0.18) does not check for a Java exception after a .jcall with return signature "V"
##(the exception stays pending and is raised by whatever .jcall comes next) and, for calls returning an array, it
##converts the null result first and fails with a cryptic 'invalid class "jobjRef" object ... got class "NULL"' error
##while the actual Java exception is still pending.
bart_java_call = function(expr, action){
	tryCatch({
		result = expr
		rJava::.jcheck() #raise a Java exception left pending by a void call
		result
	}, error = function(e){
		#prefer a Java exception still pending (e.g. when rJava failed converting a null array) over the R error
		pending = tryCatch(rJava::.jgetEx(clear = TRUE), error = function(e2){NULL})
		msg = if (!is.null(pending)){
			bart_java_error_message(pending, conditionMessage(e), action)
		} else if (!is.null(e$jobj) || inherits(e, "Throwable")){
			bart_java_error_message(e$jobj, conditionMessage(e), action)
		} else {
			NULL
		}
		if (is.null(msg)){
			stop(e) #not a Java exception: pass it on unchanged
		}
		stop(simpleError(msg, call = NULL))
	})
}

##build a readable message from a Java exception (jobj may be NULL when rJava could not give us the exception)
bart_java_error_message = function(jobj, raw_msg, action){
	#walk the Java cause chain
	descriptions = character(0)
	class_names = character(0)
	task_info = character(0)
	throwable = jobj
	depth = 0
	while (!is.null(throwable) && !rJava::is.jnull(throwable) && depth < 20){
		depth = depth + 1
		class_name = tryCatch(rJava::.jcall(rJava::.jcall(throwable, "Ljava/lang/Class;", "getClass"), "S", "getName"),
				error = function(e2){if (inherits(throwable, "jobjRef")) gsub("/", ".", throwable@jclass) else NA_character_})
		description = tryCatch(rJava::.jcall(throwable, "S", "toString"), error = function(e2){class_name})
		if (identical(class_name, "bartMachine.ParallelTasks$TaskFailedException")){
			info = tryCatch(paste(rJava::.jcall(throwable, "S", "getTaskNoun"), rJava::.jcall(throwable, "I", "getTaskNumber"), "of", rJava::.jcall(throwable, "I", "getNumTasks")),
					error = function(e2){NA_character_})
			if (!is.na(info)){
				task_info = c(task_info, info)
			}
		} else {
			descriptions = c(descriptions, description)
		}
		class_names = c(class_names, class_name)
		throwable = tryCatch(rJava::.jcall(throwable, "Ljava/lang/Throwable;", "getCause"), error = function(e2){NULL})
		rJava::.jcheck(silent = TRUE)
	}
	if (length(descriptions) == 0){
		#we could not inspect the Java exception: fall back on rJava's message
		descriptions = raw_msg
	}
	root = descriptions[length(descriptions)]
	msg = paste0("bartMachine's Java engine failed while ", action,
			if (length(task_info) > 0) paste0(" (in ", paste(task_info, collapse = " > "), ")"),
			": ", root)
	if (length(descriptions) > 1){
		msg = paste0(msg, "\nJava cause chain: ", paste(descriptions, collapse = "\n  caused by: "))
	}
	is_oom = any(class_names %in% "java.lang.OutOfMemoryError", na.rm = TRUE) || grepl("OutOfMemoryError", paste(c(raw_msg, descriptions), collapse = " "))
	if (is_oom){
		max_heap = tryCatch(rJava::.jcall(rJava::.jcall("java/lang/Runtime", "Ljava/lang/Runtime;", "getRuntime"), "J", "maxMemory") / 1e9,
				error = function(e2){NA})
		msg = paste0(msg, "\nJava ran out of memory",
				if (!is.na(max_heap)) paste0(" (its maximum heap is ", round(max_heap, 2), "GB)"),
				". Hint: restart R and raise the heap with e.g. ",
				"options(java.parameters = c(\"-Xmx8g\", \"--add-modules=jdk.incubator.vector\")) before calling library(bartMachine), ",
				"or use fewer cores, fewer trees or mem_cache_for_speed = FALSE.")
	}
	msg
}

##turn a flat column-major vector returned by one of the Java "...ColumnMajor" methods into the matrix that
##.jcall(..., "[[D", ..., simplify = TRUE) used to return for the corresponding row-major Java matrix.
##Getting one primitive array and setting its dimensions avoids rJava's reflective per-row conversion of a
##double[][] (which boxes every entry). Give exactly one of nrow or ncol; like rJava, no rows gives a 0 x 0 matrix.
bart_java_matrix = function(flat, nrow = NULL, ncol = NULL){
	if (is.null(nrow)){
		nrow = if (ncol == 0) 0L else length(flat) %/% ncol
	}
	if (nrow == 0){
		return(matrix(flat[0], nrow = 0, ncol = 0))
	}
	if (length(flat) %% nrow != 0){
		stop("bartMachine internal error: a matrix returned from Java has ", length(flat), " entries which is not a multiple of its ", nrow, " rows.", call. = FALSE)
	}
	dim(flat) = c(as.integer(nrow), length(flat) %/% as.integer(nrow))
	flat
}
