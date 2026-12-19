##private: draws the trees of kept posterior samples to PNG files in the working directory, one file per sample with its
##trees side by side (print_tree_illustrations = TRUE in bartMachine)
print_tree_illustrations_to_files = function(bart_machine, samples = seq_len(bart_machine$num_iterations_after_burn_in), dir = ".", verbose = TRUE){
	if (verbose){
		cat("printing the illustrations of the trees of", length(samples), "posterior samples, which is slow...\n")
	}
	files = file.path(dir, sprintf("BART_sample_%05d.png", samples))
	for (i in seq_along(samples)){
		trees = tree_layouts(bart_machine, samples[i])
		widths = vapply(trees, function(tree) max(tree$x) + 1, numeric(1))
		deepest = max(vapply(trees, function(tree) max(tree$depth), numeric(1)))
		grDevices::png(files[i], width = min(30000, 90 * sum(widths)), height = 90 * (deepest + 2)) #same bits: drawing only (whole widths of tree layouts)
		tryCatch(draw_trees(trees, widths, deepest, samples[i]), finally = grDevices::dev.off())
	}
	invisible(files)
}

##private: for each tree of kept sample g, a data frame with a row per node: its place (x: leaves are 1 apart, a split node
##is midway between its daughters), depth, daughters (rows) and label
tree_layouts = function(bart_machine, g){
	forest = forest_arrays(bart_machine)
	features = bart_machine$training_data_features_with_missing_features
	to_response = function(v) if (forest$classification) v else (v + 0.5) * (forest$y_max - forest$y_min) + forest$y_min
	lapply(seq_len(forest$num_trees), function(m){
		k = (g - 1) * forest$num_trees + m
		at = (forest$tree_start[k] + 1) : forest$tree_start[k + 1]
		num_nodes = length(at)
		split = forest$split_attribute[at] >= 0
		left = ifelse(split, forest$left_child[at] + 1L, NA)
		depth = integer(num_nodes)
		x = numeric(num_nodes)
		next_leaf = 0
		place = function(i, d){
			depth[i] <<- d
			if (split[i]){
				place(left[i], d + 1L)
				place(left[i] + 1L, d + 1L)
				x[i] <<- (x[left[i]] + x[left[i] + 1L]) / 2
			} else {
				next_leaf <<- next_leaf + 1
				x[i] <<- next_leaf
			}
		}
		place(1L, 0L)
		label = ifelse(split,
			paste0(features[pmax(forest$split_attribute[at], 0) + 1], " <= ", signif(forest$value[at], 3)),
			signif(to_response(forest$value[at]) , 3))
		data.frame(x = x, depth = depth, split = split, left = left, label = label, stringsAsFactors = FALSE)
	})
}

##private: draws the laid out trees side by side on the current device. For a single tree of a regression the sum of the
##other trees is missing, so the leaf labels are on the scale of y only up to a shift.
draw_trees = function(trees, widths, deepest, sample){
	grid.newpage()
	offset = 0
	for (m in seq_along(trees)){
		tree = trees[[m]]
		pushViewport(viewport(x = unit(offset / sum(widths), "npc"), width = unit(widths[m] / sum(widths), "npc"), just = "left", #same bits: drawing only
			xscale = c(0, widths[m]), yscale = c(deepest + 1, -1)))
		grid.rect(gp = gpar(col = "gray80", fill = NA))
		grid.text(paste0("sample ", sample, ", tree ", m), y = unit(-0.7, "native"), gp = gpar(fontsize = 9, col = "gray40"))
		for (i in which(tree$split)){
			for (d in tree$left[i] + 0 : 1){
				grid.lines(unit(c(tree$x[i], tree$x[d], tree$x[d]), "native"), unit(c(tree$depth[i], tree$depth[i], tree$depth[d]), "native"))
			}
		}
		grid.text(tree$label, unit(tree$x, "native"), unit(tree$depth, "native") + unit(ifelse(tree$split, 7, -7), "pt"),
			gp = gpar(fontsize = 9, col = ifelse(tree$split, "black", "blue")))
		popViewport()
		offset = offset + widths[m]
	}
	invisible(NULL)
}
