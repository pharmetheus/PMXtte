# TODO

## 1. Reference A. Hooker's publication for KMMC plots

Cite the original KMMC (Kaplan-Meier Mean Covariate) publication by Andrew Hooker
in `?ggKMMC` (`@references`) and in the Walkthrough vignette (section "Covariate check (KMMC)").

- Hooker AC, Karlsson MO. *The Kaplan-Meier Mean Covariate plot (KMMC): a new
  diagnostic for covariates in time-to-event models*. PAGE 17 (2008).
  <https://www.page-meeting.org/>. Check the exact reference (abstract number,
  URL) before adding it.

## 2. Fix `summaryCountRTTE(asList = TRUE, lumpCount = 3)`

Counts are not lumped when `asList = TRUE`: the function returns before
`lump_drop_columns()` is called (same for `dropCount0`). The chunk `count-lump`
of the RTTE deep-dive vignette shows the unlumped table because of this.
Add a test.
