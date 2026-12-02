# MultiOBenchmark
 
This repository contains the scripts used to run the benchmark presented in
*Cancer multi-omics joint dimension reduction leads to reliable and
interpretable survival predictions*
([arXiv:2611.32382](https://arxiv.org/abs/2611.32382)). It focuses on
measuring the performance of joint dimension reduction (JDR) methods for
survival prediction from multi-omics data, but could be reused for
other tasks, methods and data.
 
Related repositories:
 
- [benchbatch](https://github.com/vlegoff/benchbatch): R package that wraps
  mlr3 and batchtools to run an mlr3 benchmark in an HPC setting.
- [survjdr](https://github.com/vlegoff/survjdr): R package implementing the
  JDR methods as mlr3 learners.
- [JDR_bootstrap](https://github.com/vlegoff/JDR_bootstrap): code for the
  bootstrap experiments on interpretability.
## Repository structure
 
| Path | Content |
|------|---------|
| `R/` | Scripts for each step of the benchmark (`populate.R`, `run.R`, `results.R`, `cv_results.R`, ...) |
| `configs/` | Configuration files: datasets and resampling (`configs/data/`), learners (`configs/learners/`), scheduler resources (`configs/resources/`) |
| `data/` | Input data (to be downloaded from Zenodo, see below) and scripts to rebuild the tensorized datasets |
| `env/` | Conda environment installation (`install_env.sh`) |
| `hpc/` | templates for HPC schedulers (slurm and pegasus) |
| `templates/` | Template scripts to run each step on an HPC cluster |
| `registries/` | batchtools registries created by the populate step |
| `results/` | Results produced by the results and cv_results steps |
| `example_cox.sh`, `example_RGCCA.sh` | Small examples runnable on a local machine |
| `merge_results.sh` | Merges all results into a clean set of csv files |
| `plot_benchmark.R` | Plots of the benchmark results |
 
## Software installation
 
The code relies heavily on the [mlr3](https://mlr3.mlr-org.com) R framework
and on two custom packages, [benchbatch](https://github.com/vlegoff/benchbatch)
and [survjdr](https://github.com/vlegoff/survjdr).
 
These packages, mlr3, the JDR methods and all other dependencies are
contained in a conda environment, which can be installed by running:
 
```
bash env/install_env.sh
```
 
## Input data
 
All data used in the paper (the original datasets and the tensorized
datasets), together with the intermediary results produced by the benchmark,
are available on Zenodo: <https://zenodo.org/records/24402988>.
 
To run the benchmark, download the file `benchmark.tar.gz` from [Zenodo](https://zenodo.org/records/24402988) 
and uncompress it at the root of this repository. The paths used in the config files should match (for
instance `data/herrmann2021/COAD.csv` and `data/folds.rds`, the resampling
folds used in the article).
 
### Tensors construction
 
The tensorized datasets are included in the Zenodo record. If you wish to
rebuild them from the non-tensorized data:
 
1. Run `data/vlegoff_gene_map.R` and `data/vlegoff_mirna.R`. They
   respectively construct the correspondence files mapping gene symbols to
   Ensembl gene ids, and miRNAs to their targets.
2. From these files and the non-tensorized data, run
   `data/vlegoff_create_tensor.R`, which creates the csv files of the
   tensorized datasets.
## Running the benchmark
 
Running the benchmark is done in three main steps:
 
- **populate**: a batchtools registry is created to store the jobs to run and
  is "populated" with the appropriate jobs, as described in the config files.
  Each (outer) resampling of a learner counts as one job.
- **run**: jobs from the registry are run in parallel, either on separate
  cores of a single machine or, more realistically, on multiple machines of an
  HPC setup.
- **results**: performance metrics are computed for the finished jobs of a
  registry and gathered into a `.csv` file. For dimension reduction methods
  only, results from the inner cross-validation are gathered into a separate
  `.csv` file (**cv_results** step).
Finally, the `merge_results.sh` script gathers all results into a clean set of
csv files.
 
### Examples
 
Two examples on a small subset of the data are provided:
 
- `example_cox.sh` runs reference methods on clinical data and LASSO on
  multi-omics data;
- `example_RGCCA.sh` runs supervised RGCCA.
Both are made to run on a local machine using 8 cores. They need the data from
Zenodo (see above) in `data/`.
 
The steps of the second example are detailed below.
 
#### Populate
 
```
Rscript R/populate.R \
    -l configs/learners/example_RGCCA.conf.R \
    -r registries/example_RGCCA \
    -d configs/data/TCGA_example.conf.R \
    -N 8 \
    -s 1234
```
 
The learners to run are defined in a config file (here
`configs/learners/example_RGCCA.conf.R`). It is an R file that should contain
a list named `learners` of mlr3 learners.
 
The datasets on which to run these learners are defined in another config file
(here `configs/data/TCGA_example.conf.R`), which contains information about
the resampling and the datasets. It should contain:
 
- `cv`: a valid mlr3 resampling object;
- `task_type`: the type of task;
- `datasets`: a list where each element defines a dataset with the path to the
  corresponding csv file, the target variables for the task and, optionally,
  strata for resampling.
```r
cv = rsmp("cv", folds=5)
 
task_type = "survival" # or "regression", "classification"
 
datasets = list(
    "COAD"=list(
        path="data/herrmann2021/COAD.csv",
        target=c("time", "status"),
        strata=c("status")
    ),
    "KIRP"=list(
        path="data/herrmann2021/KIRP.csv",
        target=c("time", "status"),
        strata=c("status")
    )
)
```
 
Alternatively, a custom resampling can be provided as a named list of folds
for each dataset. This is how the folds used in the article are loaded:
 
```r
cv = rsmp("custom")
folds = readRDS("data/folds.rds") # folds used in the article (from Zenodo)
paired_cv = TRUE # each resampling is attributed to the corresponding dataset
datasets = list(...)
```
 
#### Run
 
The run step launches the jobs defined by these configuration files:
 
```
Rscript R/run.R \
    -m multicore \
    -r registries/example_RGCCA \
    -N 8 \
    --resubmit_not_finished
```
 
Here `-r` is the registry created by the populate step.
 
#### Results
 
The results step computes the performance metrics:
 
```
Rscript R/results.R \
    -r registries/example_RGCCA \
    -d results/example_RGCCA \
    -m measures.conf.R \
    -N 8 \
    -C 100 -v
```
 
The metrics are defined in a config file containing a `measures` list of
valid mlr3 measure objects:
 
```r
measures = list(
    msr("surv.cindex", weight_meth="G2", p_max=0.9, id="cindex_p0.9"),
    msr("surv.graf", p_max=0.9, id="graf_p0.9"),
    msr("time_train"),
    msr("time_predict"),
    msr("time_both")
)
```
 
#### Inner cross-validation results
 
For dimension reduction methods only, the cv_results step gathers the inner
cross-validation metrics and the Cox model weights:
 
```
Rscript R/cv_results.R \
    -f results/cv_logs/example_RGCCA \
    -c data/folds.rds \
    -d results/cv_logs/example_RGCCA \
    -N 8
```
 
### HPC considerations
 
Ideally, the benchmark should be run on an HPC cluster. In such a setup it is
more convenient to run each step with a separate script. Templates for these
scripts are provided in the `templates` folder. The main difference is in the
run step, which takes an argument indicating which scheduler to use, as well
as a config file defining scheduler-specific variables (e.g. the number of
cores). See for instance `configs/resources/pegasus.conf.R.tmpl` and
`configs/resources/slurm.conf.R.tmpl`.
 
The provided templates are adapted to our local HPC cluster and will need to
be modified to run on another one. Most notably, they rely on an uncommon
scheduler and the run step requires the Pegasus micro-scheduler, but can be
adapted to run with Slurm.
 
## Citation
 
If you use this code or data, please cite:
 
> *Cancer multi-omics joint dimension reduction leads to reliable and
> interpretable survival predictions*. arXiv:2611.32382.
> <https://arxiv.org/abs/2611.32382>
 
Data and intermediary results: <https://zenodo.org/records/24402988>.

