library(tidyverse)
library(lubridate)

test_run <- FALSE

set_test_mode <- function() {
	test_run <<- TRUE
}

unset_test_mode <- function() {
	test_run <<- FALSE
}

results_dir <- Sys.getenv("POSEIDON_RESULTS", "results/r")
dir.create(results_dir, recursive = TRUE, showWarnings = FALSE)

save_table <- function(data, name) {
	write_csv(data, file.path(results_dir, paste0(name, ".csv")))
}

save_plot <- function(plot, name, width = 9, height = 5) {
	ggsave(
		file.path(results_dir, paste0(name, ".png")),
		plot,
		width = width,
		height = height,
		dpi = 130,
		bg = "white"
	)
}

theme_set(theme_minimal(base_size = 12))
