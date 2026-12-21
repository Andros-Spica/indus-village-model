
split_trajectory_runs <- function(csv_gz, work_dir, block_size = 1000L) {
  con <- gzfile(csv_gz, open = "rt")
  on.exit(close(con), add = TRUE)

  readLines(con, n = 6L, warn = FALSE)  # BehaviorSpace preamble
  header <- readLines(con, n = 1L, warn = FALSE)
  stopifnot(length(header) == 1L)

  repeat {
    lines <- readLines(con, n = block_size, warn = FALSE)
    if (!length(lines)) break

    block <- data.table::fread(
      text = paste(c(header, lines), collapse = "\n"),
      drop = c("womenAgeStructure", "menAgeStructure"),
      check.names = TRUE,
      showProgress = FALSE
    )

    for (id in unique(block[["X.run.number."]])) {
      out <- file.path(work_dir, sprintf("run-%06d.csv", id))
      data.table::fwrite(
        block[X.run.number. == id],
        file = out,
        append = file.exists(out)
      )
    }
  }

  files <- list.files(work_dir, pattern = "^run-[0-9]+\\.csv$", full.names = TRUE)
  if (!length(files)) stop("No BehaviorSpace runs were read.")
  files
}

summarise_v142_sweep_run <- function(path, parameter_names) {
  raw <- data.table::fread(path, check.names = TRUE, showProgress = FALSE)
  data.table::setorder(raw, X.step.)

  stopifnot(
    data.table::uniqueN(raw[["X.run.number."]]) == 1L,
    !anyDuplicated(raw[["X.step."]])
  )

  # Preserve the actual last record, including its stop reason.
  terminal_raw <- raw[.N]
  horizon <- as.integer(terminal_raw$max.iterations *
                        terminal_raw$year.length.in.days)

  # Match the chapter's analysis window.
  daily <- raw[X.step. >= 1L & X.step. <= horizon]
  if (!nrow(daily)) stop("No daily observations in ", basename(path))
  rm(raw)

  daily <- daily |>
    preprocess_simdata(
      model_version = "v1.4.2",
      full_trajectory = TRUE,
      trajectory_id_vars = "run_number"
    ) |>
    compute_density_metrics(burn_in_fraction = burn_in_fraction) |>
    classify_regulation_regimes(
      overshoot_magnitude_threshold = overshoot_magnitude_threshold,
      overshoot_time_threshold = overshoot_time_threshold,
      oscillatory_threshold = oscillatory_threshold,
      stress_threshold = stress_threshold
    ) |>
    ungroup()

  # preprocess_simdata() assigns cur_group_id() within its input.
  # Processing a single run therefore assigns 1 each time. Restore the
  # original BehaviorSpace ID before combining results across runs.
  daily$run_unique_id <- daily$run_number

  last <- slice_tail(daily, n = 1)
  late <- daily$step > horizon / 2
  complete_late_window <- sum(late) == horizon - floor(horizon / 2) &&
    all(is.finite(daily$pressure[late]))
  reached_horizon <- isTRUE(
    terminal_raw$stopCondition == "ticks = max-iterations-in-days"
  )

  endpoints <- last |>
    select(run_unique_id, residence_rule, labour_demand_per_capita,
           step, totalIndividuals, survival, pressure, time_above_capacity) |>
    mutate(
      stop_condition = terminal_raw$stopCondition,
      terminal_population = terminal_raw$totalIndividuals,
      reached_horizon = reached_horizon,
      late_days = sum(late),
      pressure_late = if (
        reached_horizon && terminal_raw$totalIndividuals > 0 &&
        complete_late_window && last$step == horizon
      ) mean(daily$pressure[late]) else NA_real_
    )

  # Reproduce the existing plotting and laboured-share sampling convention.
  sampled <- daily[seq.int(1L, nrow(daily), by = 10L), ]

  list(
    parameters = daily |>
      slice_head(n = 1) |>
      select(all_of(unique(c(
        "max_iterations", "year_length_in_days", "max_population",
        parameter_names, "coale_demeny_region",
        "maturity_age_in_years", "gestation_period_in_days"
      )))),
    plot_data = sampled |>
      select(run_unique_id, step, residence_rule, labour_demand_per_capita,
             log_totalIndividuals, carrying_capacity, survival, laboured_share),
    endpoints = endpoints
  )
}
