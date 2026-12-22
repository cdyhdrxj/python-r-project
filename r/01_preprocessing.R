source("r/common.R")

load_catalog <- function(path = Sys.getenv("POSEIDON_CSV", "poseidon.csv")) {
	if (!file.exists(path)) {
		stop(
			"Catalog not found: ",
			path,
			". Set POSEIDON_CSV or put poseidon.csv in the project root."
		)
	}
	df <- read_csv(
		path,
		col_types = cols(id = col_character(), time = col_datetime()),
		show_col_types = FALSE
	)

	if (test_run) {
		set.seed(42)
		df <- df |> slice_sample(n = 100000)
	}

	df
}

inspect_catalog <- function(df) {
	glimpse(df)
	print(summary(df))
	print(df, n = 5)
	print(colSums(is.na(df)))
	print(sum(duplicated(df$id)))

	quality_cols <- c("net", "nst", "dmin", "rms", "gap")
	print(
		df |>
			summarise(across(all_of(quality_cols), ~ mean(is.na(.x)) * 100))
	)
	df |>
		group_by(type) |>
		summarise(
			count = n(),
			across(all_of(quality_cols), ~ mean(is.na(.x)) * 100),
			.groups = "drop"
		) |>
		arrange(desc(count)) |>
		print(n = 50)
}

preprocess_catalog <- function(df) {
	drop_cols <- c(
		"horizontal_error",
		"depth_error",
		"mag_error",
		"mag_nst",
		"place",
		"nst",
		"dmin",
		"gap"
	)
	cols_to_logical <- c("tsunami")
	cols_to_factor <- c("status", "type", "mag_type")
	cols_to_integer <- c(
		"sig",
		"year",
		"month",
		"day",
		"hour",
		"minute",
		"second",
		"lat_bin",
		"lon_bin"
	)

	# Keep the original preprocessing choices; keep id for matching Python rows.
	df |>
		select(!all_of(drop_cols)) |>
		mutate(
			across(all_of(cols_to_logical), as.logical),
			across(all_of(cols_to_factor), ~ str_to_lower(str_squish(.x))),
			across(all_of(cols_to_factor), as.factor),
			across(all_of(cols_to_integer), as.integer)
		)
}

run_preprocessing_manual <- function() {
	raw <- load_catalog()
	inspect_catalog(raw)
	df <- preprocess_catalog(raw)
	glimpse(df)
	print(colSums(is.na(df)))
}
