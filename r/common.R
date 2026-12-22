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
save_pdf <- function(plots, filename) {
  cairo_pdf(
    file.path(results_dir, paste0(filename, ".pdf")),
    width = 10,
    height = 7,
    onefile = TRUE
  )

  on.exit(dev.off())

  for (p in plots) {
    print(p)
  }
}

regions <- tribble(
  ~region,      ~south, ~north, ~west, ~east,
  "Japan",          30,     46,   128,   147,
  "California",     32,     42,  -125,  -114,
  "Chile",         -56,    -17,   -77,   -66,
  "Turkey",         35,     43,    25,    45
)

in_region <- function(data, box) {
  data |> filter(between(latitude, box$south, box$north),
                 between(longitude, box$west, box$east))
}

distance_km <- function(lat, lon, lat0, lon0) {
  r <- pi / 180
  a <- sin((lat - lat0) * r / 2)^2 +
    cos(lat * r) * cos(lat0 * r) * sin((lon - lon0) * r / 2)^2
  2 * 6371 * asin(sqrt(pmin(1, pmax(0, a))))
}

valid_locations <- function(data) {
  data |> filter(between(latitude, -90, 90), between(longitude, -180, 180))
}

sample_rows <- function(data, limit, seed = 42) {
  if (nrow(data) <= limit) return(data)
  set.seed(seed)
  slice_sample(data, n = limit)
}

theme_set(theme_minimal(base_size = 12))
