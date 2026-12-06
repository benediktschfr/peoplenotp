# peoplenotp

peoplenotp reports the probability that a change is meaningful, for
individuals and for cohorts. From posterior draws (for example of a Bayesian
mixed model), it computes for each individual the probability that the change
is beyond a Minimal Important Difference (MID) in the direction of
improvement, inside the Region of Practical Equivalence (ROPE), or beyond the
MID in the direction of deterioration. It accompanies the book "People, Not
p-Values".

- `individual_certainty()`: one outcome, per individual and MID.
- `joint_certainty()`: two or more outcomes that must change together.
- `cohort_certainty()`: the expected proportion of improved, unchanged and
  deteriorated individuals in the data, with an equal-tailed credible interval
  (CrI). With `values = c(a, b)` it gives the joint proportions for several
  outcomes.
- `get_*()` extractors, `print()` and `plot()` methods, ROPE geoms, a theme,
  and `plot_ppc()` / `plot_trace()` for model checks.
- Twelve example datasets (see below).

## Installation

```r
# install.packages("pak")
pak::pak("benediktschfr/peoplenotp")
```

## Example

`better_is` is required: it says whether lower or higher values are better.

```r
library(peoplenotp)

set.seed(7312)
d <- tibble::tibble(
  id = rep(paste0("P", 1:6), each = 200),
  .draw = rep(1:200, times = 6),
  .epred = rnorm(1200, mean = rep(seq(-9, 6, length.out = 6), each = 200), sd = 3)
)

res <- individual_certainty(d, mid = c(2, 4), better_is = "lower")
res
#> # Evidence Matrix
#>
#> Evidence tier                        |  MID = 2.0 |  MID = 4.0
#> --------------------------------------------------------------
#> Definite Deterioration (>99%)        |   0 (0.0%) |   0 (0.0%)
#> Probable Deterioration (>97.5%)      |   0 (0.0%) |   0 (0.0%)
#> Undecided                            |  5 (83.3%) | 6 (100.0%)
#> Practically Equivalent (>97.5% ROPE) |   0 (0.0%) |   0 (0.0%)
#> Probable Improvement (>97.5%)        |  1 (16.7%) |   0 (0.0%)
#> Definite Improvement (>99%)          |   0 (0.0%) |   0 (0.0%)
#>
#> Note: lower is better; 6 individuals; cells are n (%).

plot(res, mid_select = 4)
```

### Several outcomes in a cohort

`cohort_certainty()` takes `values` for two or more outcomes. `mid` and
`better_is` then need one value per outcome. The proportions are those of the
individuals in the data (a finite population), not predictions for future
patients.

```r
set.seed(5120)
n_id <- 20
n_draw <- 200
two <- tibble::tibble(
  id = rep(paste0("P", 1:n_id), each = n_draw),
  .draw = rep(1:n_draw, times = n_id),
  strength = rnorm(
    n_id * n_draw,
    mean = rep(seq(0, 40, length.out = n_id), each = n_draw),
    sd = 8
  ),
  anxiety = rnorm(
    n_id * n_draw,
    mean = rep(seq(5, -30, length.out = n_id), each = n_draw),
    sd = 6
  )
)

cohort_certainty(
  two,
  values = c(strength, anxiety),
  mid = c(strength = 20, anxiety = 15),
  better_is = c(strength = "higher", anxiety = "lower")
)
#> # Cohort Certainty
#>
#> Proportion          | MID = 20.0 / 15.0
#> ---------------------------------------
#> Joint improvement   | 35.0 [25.0, 50.0]
#> Joint ROPE          | 45.0 [30.0, 55.0]
#> Joint deterioration |    0.0 [0.0, 0.0]
#> Mixed               |  20.0 [5.0, 40.0]
#>
#> Note: strength: higher is better; anxiety: lower is better; 20 individuals;
#>       200 draws; cells are median [95% CrI], in %;
#>       Mixed = neither all improved, all in ROPE, nor all deteriorated.
```

## What the output means

The probabilities are probabilities of meaningful change, given the model, the
prior and the MID. They are not the probability that the treatment caused the
change; for a single arm or a pre-post design a causal reading is not
supported. "Certainty" is used only for thresholds (for example, the number of
individuals whose probability exceeds 97.5%). See `?individual_certainty`.

Printed (console) output is ASCII and at most 80 characters wide; plot text can
contain Unicode (the arrows of the volcano plot x label). Use
`options(peoplenotp.palette = "grayscale")` for grayscale-safe plots.

## The book

| Chapters | Topic | Package parts |
|:--|:--|:--|
| 1 to 2 | From p-values to people; classical clinical significance | `thesis`, `imposter` |
| 3 to 4 | Individual posteriors, MID and ROPE, cohorts | `individual_certainty()`, `cohort_certainty()`, `get_sensitivity_grid()`, `shoulder`, `phq_9` |
| 5 to 6 | Growth over time; who benefits | `burnout`, `espresso`, `plot()` |
| 7 to 8 | Single cases; counts | `misophonia`, `man_on_fire`, `return_to_work` |
| 9 | The AND question (several outcomes) | `joint_certainty()`, `cohort_certainty(values = )`, `athletes` |
| 10 | Missing data | `cardiac_rehab` |
| 11 | Validation by simulation | all functions |
| 12 to 13 | Reporting; a complete analysis | `print()`, `plot()`, `placebo` |

## Datasets

| Dataset | Chapter | Data | Direction |
|:--|:--|:--|:--|
| `thesis` | 1 | simulated | more words are better |
| `imposter` | 2 | simulated | lower is better |
| `shoulder` | 3, 4, 12 | simulated | higher flexion is better |
| `phq_9` | 3, 4 | simulated | lower is better |
| `burnout` | 5 | simulated | lower is better |
| `espresso` | 6 | simulated | higher is better |
| `misophonia`, `man_on_fire` | 7 | simulated | lower is better |
| `return_to_work` | 8 | simulated | fewer sick days are better |
| `athletes` | 9 | simulated | strength higher, anxiety lower |
| `cardiac_rehab` | 10 | simulated | more activity is better |
| `placebo` | 13 | real (Claus et al., 2020) | BDI-II lower is better |

The simulated data are generated in `data-raw/datasets.R`; each help page
gives the seed.

Start with `?peoplenotp`; changes against earlier versions are in `NEWS.md`.
