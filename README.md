# Tough Shift: The Temporal Dynamics of Police Discretion

Replication materials for:

> **Tough Shift: The Temporal Dynamics of Police Discretion**
> Marc Olson and Ian T. Adams
> https://doi.org/10.21428/cb6ab371.9edfff8f

## Repository contents

| Folder | Contents |
| --- | --- |
| `data/` | Raw data pulled directly from the Phoenix Police Department's website |
| `scripts/` | Analysis scripts, numbered `01`–`09` in run order |
| `results/` | Pre-run iteration summaries needed to regenerate the figures and tables |

## Requirements

- **R**
- Packages: `tidyverse`, `fixest`, `arrow`, and `future` / `future.apply` (for the parallelized iterations), plus their dependencies

## Reproducing the analysis

For a complete reproduction, run the scripts in numerical order, `01` → `09`.

| Script | Purpose |
| --- | --- |
| `01` | Clean the raw data into analysis-ready files |
| `02` | **Main analysis** — iterative randomization procedure (1,000 iterations) |
| `02b` | Percentage-change effects for the manuscript narrative |
| `03` | Figures and tables for the main manuscript |
| `04` | Build robustness panels (listwise deletion, worst-case bounds) |
| `05` | Robustness checks (listwise, bounds, rolling-window inference, officer activity) |
| `06` | Lagged calls-for-service analysis (1,000 iterations) |
| `07` | Officer-activity heterogeneity |
| `08` | Appendix figures |
| `09` | Appendix tables |

### A note on runtime

Script `02` randomly assigns the ambiguous citations and re-runs the full set of models **1,000 times**; this takes **~6 hours**. Script `06` works the same way.

To skip the long iterative steps, the pre-run iterations used in the manuscript are included in `results/`:

- Run **`03`** directly to reproduce the main-text figures and tables from the stored iterations.
- Run **`08`** and **`09`** directly to reproduce the appendix figures and tables.

> ⚠️ Running `02` and `06` in full will **overwrite** the stored pre-run iterations before regenerating the outputs.

## Contact

Inquiries can be directed to the corresponding author, Marc Olson (mcolson@email.sc.edu).
