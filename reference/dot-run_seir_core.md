# Unified mass-conserving daily SEIR core

States and flows are recorded at the end of each day. Cohorts enter at
the end of a day and accrue development starting on the following day.
Two FIFO queues use cumulative physiological development clocks, giving
amortised O(duration) runtime and O(duration) storage. H, E, I, R and S
denote healthy, latent, infectious, removed and physiologically senesced
sites. G, N, X, Q, T and M denote growth, infection, lesion expansion,
senescence, transfer and removal.

## Usage

``` r
.run_seir_core(
  duration,
  onset_idx,
  H0,
  Iprim,
  Rc,
  p_days,
  i_days,
  RRG_vals,
  RRS_vals,
  a_vals,
  Sx,
  RRLEX_vals = NULL
)
```
