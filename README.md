# Why a Single Correlation Misstates Effect Variance in Within-Participant Designs

Summary statistics and analysis code for *Why a Single Correlation Misstates
Effect Variance in Within-Participant Designs* (see [supplement.pdf](supplement.pdf)
for the Supplementary Materials and complete dataset bibliography).

[data/matrices.csv](data/matrices.csv) contains one row per four-condition covariance matrix:
344 matrices from 97 published studies. It gives the sample size, condition
means, SDs, correlations, comparison details, focal yes/no label, original
OpenCogData source tags and curated experimental task families.
[DATA_DICTIONARY.md](DATA_DICTIONARY.md) describes the columns.
The [task metadata mapping](data/task_metadata.csv) records classification provenance.

## Run

From this directory:

```sh
micromamba create -f environment.yml
micromamba run -n single-correlation-variance Rscript run.R
```

The script calculates the interaction and main-effect ratios, planning results
and equal-SD projections from the matrix summaries. It also runs the normal
common-correlation benchmark with 2,000 draws per matrix and seed 20261023.
Tables, figures and numerical summaries are written to `outputs/`.

`results/ace-bootstrap.csv` holds the participant-level ACE bootstrap intervals
(5,000 resamples per laboratory in Python, seed 20260904), computed from
Morey et al.'s [ACE release](https://osf.io/4dru9/) (trial data and
handedness exclusions).

The manuscript and [supplement](supplement.pdf) describe the methods and cite
all included datasets.

Code: [MIT](LICENSE-MIT); `data/` (including matrix and metadata tables), `results/` and `supplement.pdf`: [CC BY 4.0](LICENSE-CC-BY-4.0).
