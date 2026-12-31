#!/usr/bin/env Rscript
# The figure of the vignette on the burn-in (R/vignettes/burn-in.Rmd), from the result table of calibration/two_starts/:
#   Rscript scripts/vignette/burn_in_figure.R
# Needs python3 with Pillow (another one: PYTHON=...), as the other figures (quantize_png.py).
# truth.csv: root mean square bias of E f(x) (b250, ...; in posterior SDs, noise of the reference subtracted) and the error of the fits with 8 chains relative to a
# burn-in of 250 (rmse1000, ...; of f for simulated data, of y for real data). Means over the data sets of a kind, geometric for the errors.
suppressPackageStartupMessages(library(ggplot2))
root <- normalizePath(file.path(dirname(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])), "..", ".."))
truth <- read.csv(file.path(root, "calibration", "two_starts", "results", "truth.csv"))
KINDS <- c(energy = "Energy efficiency (real)", step = "Step function", friedman = "Friedman's function")
INK <- "#191919"; MUTED <- "#666666"; GRID <- "#e6e6e6"
COLORS <- setNames(c("#257de0", "#f47230", "#00b894"), KINDS[c("friedman", "step", "energy")])
PANELS <- c("Distance from the posterior\n(bias of f(x), in posterior SDs)", "Error of the predictions\n(relative to a burn-in of 250)")
rows <- do.call(rbind, lapply(names(KINDS), function(k) {
  t <- truth[truth$cell == k, ]; at <- c(250, 500, 1000, 2000, 4000, 8000, 16000)
  rbind(data.frame(kind = KINDS[[k]], panel = PANELS[1], burn_in = at, value = colMeans(t[paste0("b", at)])),
    data.frame(kind = KINDS[[k]], panel = PANELS[2], burn_in = c(250, 1000, 4000, 16000), value = c(1, exp(colMeans(log(t[c("rmse1000", "rmse4000", "rmse16000")]))))))
}))
rows$panel <- factor(rows$panel, PANELS); rows$kind <- factor(rows$kind, names(COLORS))
ends <- rows[rows$panel == PANELS[2] & rows$burn_in == 16000, ]
ends$label <- sprintf("%+.0f%%", 100 * (ends$value - 1))
p <- ggplot(rows, aes(burn_in, value, color = kind)) +
  geom_hline(data = data.frame(panel = factor(PANELS[2], PANELS), y = 1), aes(yintercept = y), color = MUTED, linetype = "42", linewidth = 0.5) +
  geom_line(linewidth = 0.9) + geom_point(size = 2.4) +
  geom_text(data = ends, aes(label = label), color = INK, hjust = -0.25, size = 3.4, show.legend = FALSE) +
  facet_wrap(~panel, scales = "free_y") +
  scale_x_log10(breaks = c(250, 1000, 4000, 16000), labels = c("250", "1,000", "4,000", "16,000"), expand = expansion(mult = c(0.04, 0.24))) +
  geom_blank(data = data.frame(kind = rows$kind[1], panel = factor(PANELS[c(1, 2, 2)], PANELS), burn_in = 250, value = c(0, 0.75, 1.2))) +
  scale_color_manual(values = COLORS) +
  labs(x = "Burn-in iterations", y = NULL, color = NULL) +
  theme_minimal(base_size = 11) + theme(legend.position = "bottom", panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
    panel.grid.major.y = element_line(color = GRID, linewidth = 0.35), strip.text = element_text(color = INK, hjust = 0, size = 10.5), text = element_text(color = INK),
    axis.text = element_text(color = MUTED), panel.spacing = grid::unit(1.6, "lines"), plot.background = element_rect(fill = "white", color = NA))
out <- file.path(root, "R", "vignettes", "burn_in_distance_and_error.png")
ggsave(out, p, width = 7.4, height = 3.7, dpi = 160)
print(round(xtabs(value ~ kind + burn_in + panel, rows), 3))
if (system2(Sys.getenv("PYTHON", "python3"), c(shQuote(file.path(root, "scripts", "vignette", "quantize_png.py")), shQuote(out))) != 0) stop("quantize_png.py failed")
