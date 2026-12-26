# StanFlowR

An R package for orchestrating Stan and Torsten model workflows through native CmdStan command-line tools.

> **Status: active development, not stable.** The API may change without notice and this package is not production-ready. Test coverage is partial and some workflows (Nextflow/HPC generation in particular) are not yet exercised by automated tests.

## Objective

StanFlowR aims to run reproducible Bayesian modelling workflows — Stan and Torsten (Stan's pharmacometrics fork) — on HPC clusters and cloud compute, without requiring `cmdstanr` or `rstan`. It shells out directly to CmdStan's `make` build system and compiled binaries, manages the model/data/output directory layout, and supports MPI-parallel sampling (`mpirun`), OpenMP threading, and GPU offload. For cluster submission it can generate SLURM-targeting Nextflow pipelines that wrap its own run functions.

## Installation

Not on CRAN.

```r
# install.packages("remotes")
remotes::install_github("csetraynor/StanFlowR")
```

## Usage

```r
library(StanFlowR)

create_project_skeleton()   # Models/, Scripts/, DerivedData/, ...

# place your Stan program at Models/mymodel.stan, then:
cmdstan_mkdir("mymodel")    # stages it under Models/mymodel/model/

write_data(list(N = 10L, y = rnorm(10)),
           modelName = "mymodel", tag = "v1")   # -> Models/mymodel/data/mymodel_v1.data.json

options(StanFlowR.cmdstan_path = "/path/to/cmdstan")   # or Sys.setenv(CMDSTAN_PATH = ...)
compile_cmdstan("mymodel")

run_cmdstan(chain = 1, modelName = "mymodel", tag = "v1",
            data = "Models/mymodel/data/mymodel_v1.data.json")

post <- read_post("mymodel", tag = "v1")
```

For MPI, pass `mpi = TRUE, mpi_nprocs = <n>` to `run_cmdstan()`. For cluster submission, `generate_nextflow()` writes a `.nf` file that calls `run_cmdstan()` per chain as a SLURM job; `launch_nextflow()` runs it.

### Using a different models directory

By default, models live in `Models/`. If your project uses another name, such as `models/` or `stan_models/`, tell StanFlowR once per session:

```r
stanflowr_model_dir("models")   # sets options(stanflowr.modelDir = "models")
stanflowr_model_dir()           # the directory functions will use
```

To make this the default for a project, add `options(stanflowr.modelDir = "models")` to the `.Rprofile` in the project root. Any function that takes `modelDir` also accepts it per call, as a relative or absolute path. Without the argument or the option, StanFlowR uses `models/` or `Models/` if exactly one of them exists in the working directory. If both exist, it stops and asks you to choose. If neither exists, it falls back to `Models/`. Inside it, each model has `<modelDir>/<mod>/model/` and `<modelDir>/<mod>/data/`.

`generate_nextflow()` writes the directory into the generated `run_cmdstan()` call when it isn't `Models`, because the cluster job doesn't read your project's `.Rprofile`. Its `data_file` and `initfile` paths are written as you give them.

### Creating a child model from an existing one

`copy_model_from()` is the Stan/Torsten analogue of `bbr::copy_model_from()`: it copies a parent's `.stan` file into a new model directory, prepends a header recording the parent/date/description, writes a metadata YAML file, and (optionally) copies the parent's data/init files renamed to the child's name. It never copies fit output.

```r
copy_model_from("mod3", "mod4", description = "Reduced covariates: fix CRCL/B4SIGENE/ALB/SEXM at run6")

model_lineage("mod4")           # e.g. c("mod3", "mod4")
model_tree()                    # all models, with parent/description/tags
check_parent_changed("mod4")    # has mod3's .stan changed since mod4 was copied?
```

See `man/` for full argument documentation of each exported function (there are no vignettes yet).

## Status

Works today: local/MPI/threaded CmdStan compilation and execution, CmdStan CSV output reading, project-directory scaffolding, Nextflow/SLURM script generation, model lineage (`copy_model_from()`/`model_lineage()`/`model_tree()`/`check_parent_changed()`).

TO DO:
- Cloud HPC platform support (e.g. Metworx) 
- No CI, no Docker/Singularity/Apptainer images.
- Test coverage is limited to `write_stan_json()`/`new_stanrdump()`/`is_legal_stan_vname()`; the compile/run/Nextflow code paths are untested.
- Several `run_stan.R` functions (`run_cmdstan_fixed`, `run_gpu_cmdstan`, `run_mp_cmdstan`, `mpi_run_cmdstan`, `mprunModel`, `mpi_runModel`) are deprecated wrappers kept for backward compatibility; use `run_cmdstan()` instead.

## License

GPL (>= 3). See `LICENSE.md`.
