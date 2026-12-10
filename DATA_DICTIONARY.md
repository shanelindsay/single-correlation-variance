# Data dictionary

## Matrix summaries

`data/matrices.csv` has one row per outcome and participant sample for a selected
2 × 2 comparison. Cell order is A1B1, A1B2, A2B1, A2B2.

| Column | Meaning |
| --- | --- |
| `matrix_id` | Unique identifier for the four-condition matrix. |
| `comparison_id` | Identifier for the extracted factorial comparison (outcomes from the same task may carry separate IDs where extracted separately). |
| `citation_key` | Source publication identifier corresponding to the author–year entry in the supplement references. |
| `source` | Source collection used in the source-family table. Zwaan and Hedge are separate sources. |
| `comparison` | Name of the selected comparison. |
| `sample` | Study sample or laboratory label. |
| `factor_a`, `factor_b` | Names of the two factors (or generic placeholders where factor names were not coded separately). |
| `a1`, `a2`, `b1`, `b2` | Source labels for the factor levels; a vertical bar joins labels pooled in a cell position. |
| `outcome`, `outcome_type` | Outcome name and the category used in the reported composition summaries. |
| `units` | Native units of the condition means and SDs (`source-defined` where units were not explicitly labelled in the source release). |
| `focal` | Focal interaction classification (`yes` or `no`). |
| `n` | Number of complete observations used to estimate the matrix. |
| `mean_a1b1`, `mean_a1b2`, `mean_a2b1`, `mean_a2b2` | Four condition means. |
| `sd_a1b1`, `sd_a1b2`, `sd_a2b1`, `sd_a2b2` | Four sample SDs, using denominator n − 1. |
| `r_12`, `r_13`, `r_14`, `r_23`, `r_24`, `r_34` | Pearson correlations between the numbered positions in the cell order. |
| `source_tags` | Original OpenCogData catalogue tags, in their source order and spelling, separated by `\|`. Empty when the source catalogue provides no tags or the matrix comes from another collection. |
| `task_family` | Curated experimental task family for the particular matrix (one label). Classified from the paradigm and extracted comparison rather than the outcome measure or study's broader research topic. |

### Task metadata provenance

[OpenCogData](https://nimh-dsst.github.io/OpenCogData/tags/) source tags were read from the public catalogue's study records at [commit `aef5a71`](https://github.com/nimh-dsst/OpenCogData/tree/aef5a7149eff8f1120e9ef6fd7b3c25f7bc8e63c/source/_posts). All 91 OpenCogData study identifiers match a catalogue record; 60 have listed tags (157 matrices) and 31 have no tags (134 matrices). The 53 matrices from the other six source collections have no OpenCogData tags. All 344 matrices have a curated family. Families describe the measured experimental paradigm: for instance, Bartsch's set-size comparisons are working memory, while Watson (2019) measures attentional capture in visual search under a working-memory manipulation. Tasks from the same study can carry distinct families where their paradigms differ. These families are descriptive groupings and preserve the source tags separately. OpenCogData catalogue metadata is attributed to the National Institute of Mental Health ([upstream MIT licence](https://github.com/nimh-dsst/OpenCogData/blob/aef5a7149eff8f1120e9ef6fd7b3c25f7bc8e63c/LICENSE)).

[`data/task_metadata.csv`](data/task_metadata.csv) records the matrix ID, source, citation key, tags, task family, evidence URL and classification rationale for every matrix. To append the same fields to a clean copy of the matrix file, run `python3 scripts/add_task_metadata.py` (Python standard library only). The script preserves original CSV cells and record order.

The interaction weights are (1, −1, −1, 1). The conventional marginal-mean
weights are (−.5, −.5, .5, .5) for A and (−.5, .5, −.5, .5) for B. Comparisons
on a common coefficient scale multiply the main-effect variances by four.
The variance ratio is reconstructed variance divided by observed contrast
variance.

In the Watson examples, the CSV orders reward high then low within each load.
To apply the signed weights in Supplement S4, order the cells low then high for reward
within each load (CSV positions 2, 1, 4, 3).

## Saved outputs

- `results/ace-bootstrap.csv`: `lab` and `n` identify the laboratory and its
  complete sample; `ratio` is the point estimate; `lower` and `upper` are the
  2.5th and 97.5th percentile bootstrap limits.
