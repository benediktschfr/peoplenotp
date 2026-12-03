# better_is is required in all certainty functions and geom_rops()

    Code
      individual_certainty(d, mid = 2)
    Condition
      Error in `individual_certainty()`:
      x Argument `better_is` is required in `individual_certainty()`.
      i Use "lower" when lower values mean improvement (e.g. symptom scores) and "higher" when higher values do.

# id must be explicit when data has no `id` column

    Code
      individual_certainty(d, mid = 2, better_is = "lower")
    Condition
      Error in `individual_certainty()`:
      x No `id` was supplied and `data` has no column named `id`.
      i Supply the individual identifier, e.g. `id = patient`.
      i For single-case data (one individual), use `id = NULL`.

# more than one row per individual and draw is an error

    Code
      individual_certainty(two_times, mid = 2, better_is = "lower")
    Condition
      Error in `individual_certainty()`:
      x Found 150 duplicated rows per individual and draw.
      i Example: `id` = "P1", `.draw` = 1.
      i `individual_certainty()` needs exactly one row per individual and draw (within `.by`). Reduce multiple time points to one value per draw first, or add the time variable to `.by`.

