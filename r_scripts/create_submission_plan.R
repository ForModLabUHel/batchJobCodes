# Create an exclusive output directory for one submission.
create_unique_job_directory <- function(
    job_name,
    parent_dir = file.path(get_user_output_root(), "generated")
) {
  parent_dir <- ensure_directory(parent_dir)

  repeat {
    candidate <- tempfile(
      pattern = paste0(job_name, "_"),
      tmpdir = parent_dir
    )

    if (dir.create(candidate, showWarnings = FALSE)) {
      return(candidate)
    }

    if (!file.exists(candidate)) {
      stop("Unable to create job directory: ", candidate)
    }
  }
}

create_submission_plan <- function(
    job_name,
    generated_dir,
    config_file,
    framework_dir,
    environment = "prod"
) {
  cfg <- load_job_config(config_file)
  roots <- select_root_paths(cfg$root_paths, environment)
  
  job <- get_config_entry(
    cfg$jobs,
    job_name,
    "job"
  )

  job <- resolve_job_paths(job, roots)
  
  n_sets <- set_job_nParam(job$n_sets)
  n_chains <- set_job_nParam(job$n_chains)
  input_directory <- job$input_directory
  init_name <- set_cal_name(job$init_name, "calInit")
  output_prefix <- set_cal_name(job$output_prefix, "calOut")
  extension <- set_cal_name(job$extension, "rdata")

  if (!is.null(input_directory) && nzchar(input_directory)) {
    return(create_file_based_submission_plan(
      job_name = job_name,
      input_directory = input_directory,
      generated_dir = generated_dir,
      config_file = config_file,
      framework_dir = framework_dir,
      reporting_job_name = job$reporting_job,
      init_name = init_name,
      output_prefix = output_prefix,
      extension = extension,
      environment = environment
    ))
  }
  
  create_chain_plan(
    job_name,
    n_sets,
    n_chains,
    generated_dir = generated_dir,
    config_file = config_file,
    framework_dir,
    environment = environment
  )
}

set_job_nParam <- function(n_param) {
  if(is.null(n_param) ||
     is.na(n_param)   ||
     n_param <= 1) {
     n_param <- 1
  }
  n_param
}

set_cal_name <- function(value, default, lowercase = FALSE) {
  if (is.null(value) || length(value) != 1 ||
     is.na(value) || !nzchar(value)) {
   return(default)
  }
  value <- sub("^\\.", "", as.character(value))
  if (lowercase) {
   tolower(value)
  } else {
   value
  }
}

create_file_based_submission_plan <- function(
    job_name,
    input_directory,
    generated_dir,
    config_file,
    framework_dir,
    reporting_job_name = NULL,
    init_name = "calInit",
    output_prefix = "calOut",
    extension = "rdata",
    create_job = create_batch_job,
    environment = "prod"
) {
  cfg <- load_job_config(config_file)
  roots <- select_root_paths(cfg$root_paths, environment)
  job <- get_config_entry(cfg$jobs, job_name, "job")
  job <- resolve_job_paths(job, roots)
  n_sets <- set_job_nParam(job$n_sets)
  n_chains <- set_job_nParam(job$n_chains)
  init_name <- set_cal_name(
    if (is.null(job$init_name)) init_name else job$init_name,
    init_name
  )
  output_prefix <- set_cal_name(
    if (is.null(job$output_prefix)) output_prefix else job$output_prefix,
    output_prefix
  )
  extension <- set_cal_name(
    if (is.null(job$extension)) extension else job$extension,
    extension
  )

  validate_cal_files(
    input_directory,
    n_sets,
    n_chains,
    init_name,
    output_prefix,
    extension,
    throw = TRUE
  )

  run_table <- create_cal_run_table(
    input_directory,
    n_sets,
    n_chains,
    init_name,
    output_prefix,
    extension
  )

  if (nrow(run_table) == 0) {
    message(
      "All calibration sets and chains are complete; ",
      "no batch jobs were submitted."
    )
    return(data.frame(
      job_key = character(),
      job_file = character(),
      depends_on = character(),
      stringsAsFactors = FALSE
    ))
  }

  array_specs <- create_cal_array_specs(run_table)
  run_table_file <- file.path(
    generated_dir,
    paste0(job_name, "_calibration_run_table.csv")
  )
  dir.create(generated_dir, recursive = TRUE, showWarnings = FALSE)
  utils::write.table(
    run_table,
    run_table_file,
    sep = "|",
    row.names = FALSE,
    quote = FALSE
  )
  rows <- list()
  previous_job_key <- ""

  for (set_row in split(array_specs, array_specs$set_id)) {
    if (!set_row$needs_run) {
      next
    }

    original_set_rows <- run_table[
      run_table$set_id == set_row$set_id,
    ]
    original_set_id <- unique(original_set_rows$original_set_id)
    if (length(original_set_id) != 1) {
      stop(
        "Each run-table set must map to one original calibration set",
        call. = FALSE
      )
    }

    job_key <- paste0(job_name, "_", set_row$set_id)
    job_file <- create_job(
      job_name = job_name,
      generated_dir = generated_dir,
      config_file = config_file,
      extra_values = list(
        framework_dir = framework_dir,
        batch_environment = environment,
        set_id = original_set_id,
        array_spec = set_row$array_spec,
        run_table_file = normalizePath(
          run_table_file,
          winslash = "/",
          mustWork = FALSE
        )
      ),
      output_name = job_key
    )

    rows[[length(rows) + 1]] <- data.frame(
      job_key = job_key,
      job_file = normalizePath(job_file),
      depends_on = previous_job_key,
      stringsAsFactors = FALSE
    )
    previous_job_key <- job_key

    if (!is.null(reporting_job_name) &&
        nzchar(reporting_job_name) &&
        set_row$set_id < max(array_specs$set_id)) {
      report_key <- paste0(job_name, "_report_", set_row$set_id)
      report_file <- create_job(
        job_name = reporting_job_name,
        generated_dir = generated_dir,
        config_file = config_file,
        extra_values = list(
          framework_dir = framework_dir,
          batch_environment = environment,
          set_id = original_set_id,
          array_spec = "1"
        ),
        output_name = report_key
      )

      rows[[length(rows) + 1]] <- data.frame(
        job_key = report_key,
        job_file = normalizePath(report_file),
        depends_on = previous_job_key,
        stringsAsFactors = FALSE
      )
      previous_job_key <- report_key
    }
  }

  do.call(rbind, rows)
}

create_chain_plan <- function(
    job_name,
    n_sets,
    n_chains,
    generated_dir,
    config_file,
    framework_dir,
    environment = "prod"
) {
  rows <- vector(
    "list",
    n_sets
  )
  
  for(set_id in seq_len(n_sets))
  {
    job_key <- paste0(
      job_name,
      "_",
      set_id
    )
    
    job_file <- create_batch_job(
      job_name = job_name,
      generated_dir = generated_dir,
      config_file = config_file,
      extra_values = list(
        framework_dir = framework_dir,
        batch_environment = environment,
        set_id = set_id,
        array_spec = paste0(
          "1-",
          n_chains
        )
      ),
      output_name = job_key
    )
    
    rows[[set_id]] <- data.frame(
      job_key = job_key,
      job_file = normalizePath(job_file),
      depends_on =
        if(set_id == 1)
          ""
      else
        paste0(job_name, "_", set_id - 1),
      stringsAsFactors = FALSE
    )
  }
  
  do.call(
    rbind,
    rows
  )
}