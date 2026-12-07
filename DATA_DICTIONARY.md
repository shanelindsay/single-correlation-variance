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
