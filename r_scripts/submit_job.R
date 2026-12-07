# Create a submission plan from a named YAML job.


# PARSE AND VALIDATE ARGS -------------------------------------------------


args <- commandArgs(trailingOnly = TRUE)

if (length(args) < 1 ||
    length(args) > 2 ||
    !nzchar(args[1])) {
  stop("Usage: submit_job.R <job_name> [prod|test]")
}

job_name <- args[1]
environment <- if (length(args) == 2) args[2] else "prod"
if (!environment %in% c("prod", "test")) {
  stop("Environment must be either 'prod' or 'test'")
}
config_file <- "config/config.yml"


# SET VARIABLES -----------------------------------------------------------


framework_dir <- normalizePath(
  getwd(),
  winslash = "/",
  mustWork = TRUE
)


# SOURCE ------------------------------------------------------------------


source(file.path(
  framework_dir,
  "r_scripts",
  "create_batch_job.R"
))
source(file.path(
  framework_dir,
  "r_scripts",
  "create_submission_plan.R"
))
source(file.path(
  framework_dir,
  "r_scripts",
  "validate_cal_files.R"
))
source(file.path(
  framework_dir,
  "r_scripts",
  "handle_cal_files.R"
))


# LOAD AND VALIDATE CONFIG ------------------------------------------------


cfg <- load_job_config(config_file)

if (!job_name %in% names(cfg$jobs)) {
  stop(
    "Unknown job '", job_name, "'. Available jobs: ",
    paste(sort(names(cfg$jobs)), collapse = ", ")
  )
}


# CREATE GENERATED DIR ----------------------------------------------------
# Directory for programmatically generated files.


output_root <- ensure_directory(get_user_output_root())
generated_dir <- create_unique_job_directory(
  job_name,
  file.path(output_root, "generated")
)


# CREATE PLAN FILE --------------------------------------------------------


plan_file <- file.path(
  generated_dir,
  paste0(job_name, "_submission_plan.csv")
)

plan <- create_submission_plan(
  job_name = job_name,
  generated_dir = generated_dir,
  config_file = config_file,
  framework_dir = framework_dir,
  environment = environment
)

write.table(
  plan,
  plan_file,
  sep = "|",
  row.names = FALSE,
  quote = FALSE
)

cat(plan_file)
