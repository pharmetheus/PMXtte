# TODO

## 1. Reference A. Hooker's publication for KMMC plots

Cite the original KMMC (Kaplan-Meier Mean Covariate) publication by Andrew Hooker
in `?ggKMMC` (`@references`) and in the Walkthrough vignette (section "Covariate check (KMMC)").

- Hooker AC, Karlsson MO. *The Kaplan-Meier Mean Covariate plot (KMMC): a new
  diagnostic for covariates in time-to-event models*. PAGE 17 (2008).
  <https://www.page-meeting.org/>. Check the exact reference (abstract number,
  URL) before adding it.

## 2. Fix warning messages in `ggKAP()`

`ggKAP()` emits warnings with ggplot2 3.5.2, e.g. for
`ggKAP(tte, color_var = "TRTF")` and `ggKAP(tte, ttesim, facet_var = "TRTF")`:

```
The following aesthetics were dropped during statistical transformation: y.
The following aesthetics were dropped during statistical transformation: iter and y.
```

The vignettes hide them with `warning = FALSE`. Probable cause: the
`stat_kaplanmeier_*()` ggprotos return data without the `y`/`iter` columns
they received (`dropped_aes` not declared). Fix, e.g. with
`dropped_aes = c("y", "iter")` in the ggprotos, **while keeping compatibility
with R 4.2** (and the ggplot2 versions available for it). Then remove
`warning = FALSE` from the vignettes.

## 3. Fix `summaryCountRTTE(asList = TRUE, lumpCount = 3)`

Counts are not lumped when `asList = TRUE`: the function returns before
`lump_drop_columns()` is called (same for `dropCount0`). The chunk `count-lump`
of the RTTE deep-dive vignette shows the unlumped table because of this.
Add a test.
