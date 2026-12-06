# cities-learning-dec

Code and data for a typology of the world's urban centres and for the analysis
of the case study literature across the resulting city types.

The typology groups the 11,422 urban centres of the GHSL Urban Centre Database
2024A into four types. It is built with deep embedded clustering (DEC): an
autoencoder compresses the city characteristics into a four-dimensional
embedding, DEC clusters the embedding, and the final type of a city is the
consensus over an ensemble of 50 training runs. The types are then linked to a
database of case studies, governance descriptors and city-network memberships.

## Repository layout

| Folder | Content |
|---|---|
| `script/` | The pipeline, numbered in run order (see below), and `run_pipeline.sh` |
| `data/` | Input data, intermediate files and results; `data/clustering_results/` holds the clustering outputs used in the paper |
| `clustering_models/` | Stored autoencoder embeddings of the 50 runs and the hyperparameter search |
| `plots/` | Figures of the main analysis |
| `robustness/` | Two robustness checks, each a self-contained copy of the pipeline: `rural_filter/` and `appraisal/` |

Pipeline steps:

| Step | Script | Language | What it does |
|---|---|---|---|
| 01 | `01_clean_data.R` | R | Clean GHSL data, add climate variables |
| 02 | `02_find_best_params.py` | Python | Autoencoder hyperparameter search |
| 03 | `03_DEC_training.py` | Python | Train autoencoder and DEC, 50 runs for 3 to 11 clusters |
| 04 | `04_clustering_assignments_4clusters.py` | Python | Consensus cluster assignments |
| 05 | `05_stability_analysis.py` | Python | Ensemble stability analysis |
| 06 | `06_plot_clustering_performance.R` | R | Clustering performance figure |
| 07 | `07_typology_validation.R` | R | Typology validation figure |
| 08 | `08_small_island_identification.R` | R | Identify small-island cities |
| 09 | `09_clean_IPCC_regions.R` | R | Assign IPCC regions |
| 10, 11 | `10_data_base_A.R`, `11_data_base_B.R` | R | Build the database workbook |
| 11.1–11.3 | `11.1_attribute_vdem.R`, `11.2_attribute_CCLW.R`, `11.3_attribute_c2c_NW_memb.R` | R | Governance descriptors and city-network memberships |
| 12 | `12_analyse_results_8.R` | R | Main analysis and figures |
| 13 | `13_analyze_governance.R` | R | Governance figure |
| 14 | `14_compare_to_dev_stat.R` | R | Comparison to development status |

Step 07 reads the database workbook and therefore runs after step 11.

## Getting the data

Large files (`*.csv`, `*.parquet`, `*.xlsx`, `*.pdf`, `*.gpkg`, `*.fst`, `*.tif`)
are stored with [git LFS](https://git-lfs.com):

```bash
git lfs install
git clone https://github.com/SimonMontfort/cities-learning-dec
cd cities-learning-dec
git lfs pull
```

## Environments

Three environments are involved. The clustering was trained on an Apple M2
under macOS 12.6.

| Used for | Environment |
|---|---|
| All R scripts | R 4.5.2 with current CRAN packages (among them sf 1.1.3, ggplot2 4.0.3, ggdist 3.3.3, see 0.15.0), plus `vdemdata` 16.0 and `ClimActor` 2.0.0 from GitHub |
| Python, main analysis | Python 3.11 with pip-installed TensorFlow 2.19.0, Keras 3.9.2, NumPy 2.1.3, scikit-learn 1.6.1: `script/environment_dec_minimal.yml` |
| Python, robustness checks | Python 3.11 with pip-installed TensorFlow 2.18.0, Keras 3.9.2, NumPy 2.2.5, scikit-learn 1.6.1: `script/environment_robustness.yml` |

R packages from GitHub:

```r
remotes::install_github("vdeminstitute/vdemdata")
remotes::install_github("datadrivenenvirolab/ClimActor")
```

V-Dem version: step 11.1 reads the 2025 country values, which are
only in `vdemdata` 16.0 or later.

Python environment for the main analysis:

```bash
conda env create -f script/environment_dec_minimal.yml
conda activate cities-dec-main
```

Python environment for the robustness checks:

```bash
conda env create -f script/environment_robustness.yml
conda activate cities-dec-robustness
pip install numpy==2.2.5
```

The last step is separate because TensorFlow 2.18.0 declares NumPy below 2.1.
pip prints an error about this dependency conflict ("tensorflow 2.18.0 requires
numpy<2.1.0,>=1.26.0, but you have numpy 2.2.5") and then
"Successfully installed numpy-2.2.5". That is expected: the install has worked.

## Reproducing the main analysis

The clustering outputs used in the paper are stored in the repository. All R
steps start from these stored outputs, so every figure can be regenerated
without retraining.

| Part | Reproduces? |
|---|---|
| R: data preparation, database, analysis tables | Identical data outputs |
| R: figures | Identical content; small styling differences between ggplot2 versions |
| Python: input scaling | Exactly |
| Python: autoencoder embeddings | Exactly on the original machine with the environment above; small shift on other machines |
| Python: DEC clustering | Not bit-identical between reruns. On the original machine, 23 of 50 runs return identical labels and every run keeps at least 99.6% of cities in the same cluster; about 98% per run on another machine |
| Python: consensus typology | Exactly: retraining all 50 runs on the original machine returns the same type for all 11,422 cities |

### R: figures

Five scripts write all figures in `plots/`. They read the stored clustering
results and the stored database, so they can be run on their own, from the
repository root:

```bash
Rscript --vanilla script/06_plot_clustering_performance.R   # figA2
Rscript --vanilla script/12_analyse_results_8.R             # fig1, fig2, fig4, fig5, fig6, figA5, figA6, figA7, figA8, briefing
Rscript --vanilla script/13_analyze_governance.R            # fig3
Rscript --vanilla script/07_typology_validation.R           # figA1
Rscript --vanilla script/14_compare_to_dev_stat.R           # p_dev_group_comparison, p_overlap
```

or in one call, with a log per step in `logs/pipeline_<timestamp>/`:

```bash
script/run_pipeline.sh --only 06,12,13,07,14
```

Figures A3 and A4 belong to the appraisal robustness check (see below).

The bootstrap behind figure A5 is seeded (`set.seed(42)`), so it gives the same
intervals on every run.

### R: all steps

To rebuild the intermediate data and the database as well:

```bash
script/run_pipeline.sh --only 01,06,08,09,10,11,11.1,11.2,11.3,12,13,07,14
```

Step 10 rebuilds `data/database/case_selection_and_literature.xlsx`; the
pipeline keeps the previous workbook as `case_selection_and_literature.previous.xlsx`.
Step 08 is memory-hungry; it runs on a machine with 16 GB.

A rerun gives identical data outputs: the cleaned input data (01), the
small-island classification (08), IPCC regions (09), the database workbook
(10, 11), the V-Dem, CCLW and city-network attributes (11.1–11.3) and the
analysis tables (12). 

To compare a regenerated file with the committed version:

```bash
Rscript --vanilla script/08_small_island_identification.R
git diff --stat data/islands/sids_and_si_city_ids.csv     # no output = identical
```

### Python: clustering

```bash
conda activate cities-dec-main
python script/03_DEC_training.py                       # train: 50 runs for 3 to 11 clusters (slow)
python script/04_clustering_assignments_4clusters.py   # consensus typology
python script/05_stability_analysis.py                 # stability analysis
```

`03_DEC_training.py` reuses
`clustering_models/latent_representation/latent_run_<run>.pkl` when the file
exists. Running it inside the repository therefore reuses the stored
embeddings. To retrain the autoencoders from scratch, move that directory away
first.

The training is seeded. With the environment above, on the original machine,
retraining all 50 runs for four clusters gives:

- **embeddings:** identical to the stored ones in all 50 runs;
- **DEC clustering:** very nearly but not bit-identical. 23 of 50 runs return
  exactly the stored cluster labels, and in every run at least 99.6% of cities
  keep their cluster;
- **consensus typology:** identical to the stored one. All 11,422 cities keep
  their type.

On another machine, or with another TensorFlow release, the embeddings shift
slightly and the shift carries through the DEC clustering. On an Apple M3
under macOS 26 the embeddings of one ensemble member differ from the stored
ones by about 0.04 on average (the embedding dimensions have a standard
deviation of 2 to 3), and about 98% of cities receive the same cluster.

## Robustness checks

Each check lives in its own folder under `robustness/` with its own `script/`,
`data/`, `clustering_models/` and `plots/`. Each repeats the pipeline on a
reduced sample of cities, for four clusters and 50 runs. The script folders
hold only the steps that lead to the figures of the check; the step numbers
match the main pipeline.

The scripts find their folder from the location of the repository, so they can
be run from anywhere inside it. Both checks use the Python environment for
robustness checks listed above.

### Rural filter (`robustness/rural_filter/`)

- **Sample:** urban centres with an urban land-cover share of zero in MODIS are
  dropped (`share_urban != 0` in `01_clean_data.R`); 10,348 cities remain.
- **Model:** the autoencoder hyperparameters were tuned again for this sample
  (`clustering_models/best_hyperparameters.txt`: 96 and 32 hidden units, L2
  regularisation 6.77e-05).
- **Figures:** `plots/fig_robust_rural_types.pdf` and
  `plots/fig_robust_rural_learn.pdf`, written by `script/12_analyse_results_8.R`.
- **Reproducibility:** on the original machine, retraining one ensemble member
  returns the stored embeddings exactly. The DEC step is not bit-identical
  between reruns: 4 of 10,348 cities receive a different cluster.

To regenerate the figures from the stored clustering results and database:

```bash
Rscript --vanilla robustness/rural_filter/script/12_analyse_results_8.R
```

The full chain:

```bash
cd robustness/rural_filter
Rscript --vanilla script/01_clean_data.R                 # sample and input data
python script/02_find_best_params.py                     # hyperparameter search
python script/03_DEC_training.py                         # train, 50 runs
python script/04_clustering_assignments_4clusters.py     # consensus typology
Rscript --vanilla script/09_clean_IPCC_regions.R         # IPCC regions
Rscript --vanilla script/10_case_selection.R             # database: city types
Rscript --vanilla script/11_data_base.R                  # database: literature
Rscript --vanilla script/12_analyse_results_8.R          # figures
```

### Appraisal (`robustness/appraisal/`)

- **Sample:** urban centres rated "drop" or "ambiguous" in a manual appraisal
  of the GHSL urban centres (`data/ghsl_appraisal/cities_review.csv`) are
  dropped, together with 13 cities with implausible population density or
  growth values; 10,641 cities remain. The appraisal tool and the scripts that
  prepare its inputs are in `script/ghsl-validation/`.
- **Model:** the autoencoder hyperparameters of the main analysis.
- **Figures:** `plots/figA3.pdf` and `plots/figA4.pdf`, written by
  `script/12_analyse_results_8.R`.

To regenerate the figures from the stored clustering results and database:

```bash
Rscript --vanilla robustness/appraisal/script/12_analyse_results_8.R
```

The full chain is the same as for the rural filter, run from
`robustness/appraisal`.
