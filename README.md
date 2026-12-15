# Batch job codes

## Run a job

1. Navigate into the `batchJobCodes` directory.
2. Create `config/config.yml` (if there isn't one yet) using the example below. Add a job, a resource tier, shared Slurm settings, and the paths used on the cluster. Leave out `input_directory` for a regular job. It is only required for running the file-based jobs (calibration runs).
3. Set `runner_script` to an R script available on the cluster. It is sourced once per chain (array job); job settings are available in its environment, including custom values under `params`.
4. From the project directory, submit the job:

   ```sh
   ./submit.sh my_job
   ```

   To use the test roots instead, add `--env test`:

   ```sh
   ./submit.sh my_job --env test
   ```

Example configuration:

```yaml
jobs:
# Regular job
  my_job:
    tier: standard
    runner_script: PROJECT:r_scripts/run_model.R
    database: DATABASE:path/to/specific/database
    n_sets: 3
    n_chains: 4
    params:
      seed: 1234
# Calibration
  my_cal_job:  
    tier: standard
    runner_script: PROJECT:r_scripts/run_model.R
    database: DATABASE:path/to/specific/database
    input_directory: DATABASE:path/to/input/files
    n_sets: 10
    n_chains: 21
    params:
      seed: 1234
      nIters:50000
# The specific resources for a job. These should be set to the optimal values.
resource_tiers:
  standard:
    cpus_per_task: 4
    mem: 8G
    time: "01:00:00"
    
 # output_umask is a permissions setting.
shared_resources:
  partition: my_partition
  account: my_account
  output: output_%j.txt
  error: errors_%j.txt
  output_umask: "0007"
  ntasks: 1
  nodes: 1

root_paths:
  PROJECT: /path/to/project
  DATABASE: /path/to/databases

  PROJECT_TEST: /path/to/test/project
  DATABASE_TEST: /path/to/test/databases
```

`tier` selects the Slurm resources; `shared_resources` sets resources and logging shared by jobs. Paths such as `PROJECT:r_scripts/run_model.R` use the named roots in `root_paths`. Set `PROJECT` to the production working directory on the cluster and `DATABASE` to the production database path. To enable `--env test`, also define `PROJECT_TEST` and `DATABASE_TEST`; test mode uses those paths for the corresponding `PROJECT:` and `DATABASE:` references and starts the job in `PROJECT_TEST`. Production is the default. So you don't need to modify any job paths when testing, just set `PROJECT_TEST` and `DATABASE_TEST` in the `root_paths` section and run with `--env test`.


Each `runner_script` should be a job-specific R wrapper: the framework sources it once for each chain, and the wrapper calls your actual analysis code. Job settings are available as R variables in the wrapper's environment; custom settings are in `params`. Slurm variables are available with `Sys.getenv()`. For example, with the configuration above, `r_scripts/run_model.R` could contain:

```r
source(file.path(project_root, "R", "model.R"))

run_model(
  set_id = as.integer(Sys.getenv("SET_ID")),
  chain_id = as.integer(Sys.getenv("SLURM_ARRAY_TASK_ID")),
  seed = params$seed
)
```

Here `model.R` is your own code and defines `run_model()`. Adapt the call and arguments to your analysis.

Each set corresponds to one Slurm job; `n_sets` is the number of jobs in the dependency chain, and each set starts only after the previous one succeeds. `n_chains` is the number of tasks in each job's Slurm array, with one task per chain. If either value is omitted or set to 1 or less, it defaults to one. When canceling a job, it is enough to only cancel the first job in the chain and all the other dependent jobs will be cancelled automatically.  

For file-based calibration runs, submitting when all sets and chains are already complete displays a message and does not submit any batch jobs.

Generated job scripts are stored in the user's home directory under `~/batchJobCodesFiles/generated` by default, and Slurm stdout/stderr logs under `~/batchJobCodesFiles/sbaOut`. These are framework files and logs and each user must manage clean-up of these files themselves; your analysis controls where its result files go.To change the base directory, add or update this line in your home `.Renviron` file; `Rscript` reads it when you submit:

```text
BATCH_JOB_CODES_DIR=/absolute/path/to/batch-job-files
```

`output_umask` controls default permissions for files created by the job. Submission requires `Rscript` with the `yaml` package and Slurm's `sbatch`; compute nodes also use `srun` and the R module configured in the job template.

## Project structure

- `submit.sh` validates the project layout, asks R to generate a submission plan for the selected environment, and submits each job with its dependency.
- `config/config.yml` holds job definitions, named resource tiers, shared Slurm settings, and cluster path roots. It is ignored by Git; `config/config_example.yml` is a template.
- `r_scripts/create_batch_job.R` loads and validates configuration, resolves paths, and fills placeholders in `slurm/job_template.sh` to create each Slurm script.
- `r_scripts/create_submission_plan.R` creates one job per set and describes the order in which sets depend on each other.
- `slurm/job_template.sh` defines the Slurm directives and starts `r_scripts/runner.R`; the generated scripts are written to the output directory described above.
- `r_scripts/runner.R` loads the selected job configuration, sets up the environment for that chain, and sources the configured custom runner.
- `tests/` contains the `testthat` tests for configuration, job planning, and related helpers.
