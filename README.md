
<!-- README.md is generated from README.Rmd. Please edit that file -->

# PMXtte

Support functions for (repeated) time-to-event analyses in NONMEM:
summary tables, Kaplan-Meier plots, model templates and visual
predictive checks.

## Installation

``` r
# install.packages("devtools")
devtools::install_github("pharmetheus/PMXtte")
```

Or download a release (`PMXtte_x.y.z.tar.gz`, vignettes included) and
run:

``` r
install.packages("path/to/PMXtte_x.y.z.tar.gz")
```

## Example

``` r
library(PMXtte)
ggplot2::theme_set(ggplot2::theme_bw())

tte    <- filter_xth_event(RTTEdata, event = 1, time_col = "TIME")
ttesim <- filter_xth_event(RTTEsimdata, event = 1, time_col = "TIME")

ggKAP(tte, ttesim, facet_var = "TRTF", label_x = "Time (weeks)")
```

<img src="man/figures/README-example-1.png" alt="" width="100%" />

## Functions

| Step         | Functions                                                              |
|--------------|------------------------------------------------------------------------|
| Prepare data | `filter_xth_event()`, `factor_rtte()`                                  |
| Describe     | `makeSummaryTableTTE()`, `summaryCountRTTE()`, `summaryFollowUpTime()` |
| Plot         | `ggKAP()`, `ggKAParrange()`, `stat_kaplanmeier_*()`                    |
| Model        | `createTTEStart()`, `createTTESim()`                                   |
| Evaluate     | `checkTTESim()`, `ggKAP()` (VPC), `ggKMMC()`                           |

## Learn more

1.  **Quick-Start**: Kaplan-Meier plot and VPC in 4 steps.
2.  **Walkthrough**: from TTE data to model evaluation.
3.  **Deep dives**: (a) customizing `ggKAP()`, including math in
    labels; (b) repeated time-to-event.
