# peoplenotp

peoplenotp reports how certain it is that a change is meaningful, for
individuals and for cohorts. From posterior draws (for example of a Bayesian
mixed model), it computes for each individual the probability that the change
is beyond a Minimal Important Difference (MID) in the direction of
improvement, inside the Region of Practical Equivalence (ROPE), or beyond the
MID in the direction of deterioration. It accompanies the book "People, Not
p-Values".

- `individual_certainty()`: one outcome, per individual and MID.
- `joint_certainty()`: two or more outcomes that must change together.
- `cohort_certainty()`: the expected share of improved, unchanged and
  deteriorated individuals, with a credible interval (CrI).
- `get_*()` extractors, `print()` and `plot()` methods, ROPE geoms, a theme,
  and `plot_ppc()` / `plot_trace()` for model checks.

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

Printed (console) output is ASCII and at most 80 characters wide; plot text can
contain Unicode (the arrows of the volcano plot x label). Use
`options(peoplenotp.palette = "grayscale")` for grayscale-safe plots.
Start with `?peoplenotp`; changes against earlier versions are in `NEWS.md`.
