# PMXtte (development version)

* **Breaking change**: the default time column of `filter_xth_event()` is now `time_col = "TIME"` (was `"TSFDW"`).
* `createTTEStart()` gains the `"loglogistic"` and `"lognormal"` distributions.
* `createTTEStart(intervalCensoring)` writes the likelihood of interval-censored events (TTE only), the visits being flagged by a data column, e.g. `intervalCensoring = "VISIT"`.
* `createTTESim(intervalCensoring)` simulates interval-censored events: each event is output at the first visit after it, and subjects without event are censored at their last visit.
* `createTTEStart(distribution = "weibull_exp")` now writes valid NONMEM code (`LAM*EXP(...)` instead of `LAM*EXP*(...)`).
* `createTTEStart()` now stops on an unknown `distribution`.
* New deep dive vignette on hazard distributions: hazard, cumulative hazard, survival, cumulative distribution and density functions, their shapes for the exponential, Weibull, Gompertz, log-normal and log-logistic distributions, RTTE and interval censoring.
* `plotKaplanMeier()` and `ggKMvpc()` are removed, superseded by `ggKAP()`.
* survminer and ggpubr are no longer dependencies.
* `ggKAP(facet_var)` now works with ggplot2 >= 3.5.0.
* `ggKAP()`, `stat_kaplanmeier_se()`, `stat_kaplanmeier_sim()` and `stat_kaplanmeier_pval()` no longer warn that aesthetics were dropped during statistical transformation with ggplot2 >= 3.4.0.
* `stat_kaplanmeier_pval()`, and so the p-value of `ggKAP()`, now works with survival >= 3.8 (it failed with "No groups to test"). P-values are unchanged.
* `stat_kaplanmeier_se()`, and so `ggKAP()`, no longer warns about removed rows with ggplot2 >= 3.4.0 when the survival reaches 0: the undefined end of the confidence interval is dropped before the ribbon is drawn. The plot is unchanged.
* `ggKMMC()` no longer warns about a many-to-many relationship in a join with dplyr >= 1.1.0, and now works when `id_col` is not `"ID"`.
* The documentation of the `stat_kaplanmeier*()` functions no longer links to ggplot2 help pages missing from older ggplot2 versions (R CMD check warning on R 4.2).
* `createTTESim()` now works with PMXFrem >= 2.0.0.
* `createTTESim()` now writes the simulated events to a comma-separated file with a header: `simTabFile` defaults to `vpctab<run>.csv` (was `vpctab<run>`, space-separated). `fortranOutputFormat` (default `"E13.7"`) still sets the format of each value.
* New `createTTESim(printPsn = TRUE)` prints the PsN command to run the simulation model, e.g. `execute run1vpc.mod -extra_output=vpctabrun1.csv`.
* `summaryCountRTTE(lumpCount, dropCount0)` now also apply with `asList = TRUE` (they were ignored).
* New light simulated (R)TTE data sets: `RTTEnonmemdata`, a NONMEM data set (numeric columns, reset, dose, observation and other records, a time-varying covariate, `INCLFIRST` for time to first event data), also available as a CSV file (`system.file("extdata", "RTTEnonmemdata.csv", package = "PMXtte")`); `RTTEdata`, its observation records (`EVID == 0`) with factors; and `RTTEsimdata`, the matching simulations.
* `simplettedata` and `simplettesimdata` are removed: use `RTTEdata` and `RTTEsimdata` instead (`filter_xth_event(RTTEdata, 1)` for time to first event data). The example data files in `inst/extdata` (`DAT-1a-PMX-RTTEWorkshop-PFPMX-1.csv`, `DAT-1c-RED-1a-PMX-WOWTTE-PFPMX-1.csv`, `vpcdat.rds` and `tte_data1.dat`) are removed too. All examples and tests now use `RTTEnonmemdata`, `RTTEdata` and `RTTEsimdata`.
* New vignettes: Quick-Start, Walkthrough, and deep dives on `ggKAP()` and RTTE. The `ggKAP` vignette is merged into them.

# PMXtte 1.0.0

* Bump to version 1.0.0 to be compliant with the versioning of the packages used in production.

# PMXtte 0.14.7

* Fixes technical issues of version and tag of the package.

# PMXtte 0.14.6

* `filter_xth_event()` was refactored:
  + `filter_xth_event(event = 1)` now accepts a vector of length > 1, useful to keep the time to Xth first events, in order to study times to multiple events all at once: for instance `filter_xth_event(event = c(1,2,3))` to preserve 1st, 2nd and 3rd events.
  + New `filter_xth_event(iter_col = "ITER")` to apply the logic over replicates of the data, typically simulated data for VPC.
  + The variable for "time since last event" will be created without condition on `filter_xth_event(event)`. It used to be created only if `event > 1`. 
  + It now relies on an `RTTE` variable (name can be customized with `filter_xth_event(rtte_col = "RTTE")`). If missing, will be created using `filter_xth_event(id_col = "ID", iter_col = "ITER")`, and added to the output data set. The previous behavior relied on `DV` and `EVCOUNT`, which was inefficient, and the arguments `filter_xth_event(event_col, evcount_col)` are now removed.
* `StatKaplanMeierRiskTable()` now includes 0 as a training value to calculate the values of x when the number of subjects at risk should be calculated. This fixes a bug where the number of subjects at risk was not displayed if the first record was at a time "too far" from 0, and makes the use of `ggKAP(scale_x_breaks)` and `ggKAP(scale_x_break_by)` more predictable.
* New `ggKAParrange()` to arrange a list of objects produced by `ggKAP(arrange = FALSE)`. Useful for advanced customization of the plot, i.e. size of font, axis settings, etc. This function is also used internally by `ggKAP(arrange = TRUE)`.
* `createTTESim()` now enforces "\$ADVAN=6 TOL=6", not only "\$SUB ADVAN=6", because high TOL values were associated with a higher risk of erroneous simulation tables. If `createTTESim(replaceSUB = FALSE)`, the original "\$SUB" preserved as before, but a more informative warning message is printed to the console.

# PMXtte 0.14.5

* New `checkTTESim()` to check several assumptions expected from a TTE/RTTE data set simulated using NONMEM.
* New `factor_rtte()` to create a factor variable with an appealing label (e.g. "Event #2") instead of numeric value.
* `createTTESim()` now systematically fixes (`FIXED`) the values in the `$OMEGA` in the output, either in TTE or RTTE settings, and deals with multiple `$OMEGA` records and blocks (`BLOCK(n)`) specifications.
* `makeSummaryTableTTE()` now removes any superfluous 'All'-row when grouping by two variables results in a single group.
* `summaryCountRTTE()` now displays a new column with the total number of event.
* The example documentation now uses "Treatment", not "Dose", as a stratification variable. 

# PMXtte 0.14.4

* Change the license to GPL (>= 3).

# PMXtte 0.14.3

* New `makeSummaryTableTTE(col.just = c("S", "S", "l"))` to avoid a space between the number and the percentage sign in the last column in latex. Previously, this was set up internally. Restore old behavior with`makeSummaryTableTTE(col.just = c("S", "S", "S"))`.
* The latex output of `summaryCountRTTE()` now displays an extra-heading to distinguish the number of subjects on the left-hand side, and the number of subjects with the indicated number of events on the right-hand side. This is controlled by two new arguments, `summaryCountRTTE(cgroup, n.cgroup)`. The default values of `summaryCountRTTE(nIdColNm, caption)` were adapted consequently.
* The default `footnote` argument of `makeSummaryTableTTE()`, `summaryCountRTTE()` and `summaryFollowUpTime()` were revised.
* In `stat_kaplanmeier_pval()`, a `strata` pointing to a character variable will now be coerced to a factor. This enables the calculation of the p value between the different "categories" of a character value, in particular if `ggKAP(color_var)` points to a character variable. (#37)
* `ggKMMC(sdata = NULL)` is the new default argument, enabling to use the function with observed data only.
* The legend of `ggKMMC()` do not inform the statistic used in the KMMC. Used to be "Observed mean" whatever the value of `ggKMMC(fun)`.
* New `ggKAP(scale_x_breaks = ggplot2::waiver())`, passed to `ggplot2::scale_x_continuous(breaks)` to enable more granularity in the definition of breaks on the x-axis. Default is set to respect the default behavior of ggplot2. Overrules the existing `ggKAP(scale_x_break_width)` that just defines the width of regular intervals between breaks.
* New `ggKAP(guide_legend_nrow = NULL)`, used to force the number of rows of the legend where the color categories are described. Useful when the categories are many or have long names.

# PMXtte 0.14.2

* `makeSummaryTableTTE(myID = , myDV = )` now define the column with the subject number and the column of the dependent variable. It was the intended behavior originally but the implementation was wrong. (#31)
* `summaryFollowUpTime()` now rounds the total follow-up times after calculating the event rate. It rounded follow-up time first, possible rounding to 0 years of follow-up and an event rate of Infinity. (#32)
* `summaryCountRTTE()` now correctly lumps the columns if the number of events is > 9. (#33)
* `summaryCountRTTE()` now returns correct column names if these are lumped into a "X and more" category. (#34)
* New `ggKAP(scale_y_risktable_reverse = FALSE)`. If `TRUE`, reverses the y axis of the risk table. Useful to have the first levels of a vector from the first line and not from the bottom. Default remains `FALSE` to preserve reproducibility. (#35)
* `createTTESim()` now provides a NONMEM code where the time of previous event in $DES is updated whenever a new event is simulated (using COM(1)), and where the time since last event is computed as absolute value to avoid potential negative times. This fixes a bug that was identified on several data sets where simulations crashed. New `createTTESim(timepVar = "TIMEP")` to identify the variable that corresponds to the time of previous event. 
* `createTTESim()` now provides a NONMEM code for TTE where SURX2, instead of SURX, is used to simulate a censoring event. This avoids the assumption of a definition of SURX in the legacy code, and make the simulation code more reliable.
* New `createTTESim(commentERROR = TRUE)` to comment out the original $ERROR block.
* `ggKAP(xlim = )` and `ggKAP(ylim = )` are now passed to `ggplot2::coord_cartesian()` instead of `ggplot2::scale_*_continuous()` to preserve the original underlying data set. (#23)
* New `ggKAP(pval_pos = )` to manually define the coordinate position of the p-value on the plot. (#24)
* `ggKAP(label_y_risk = )` now specifically updates the name of the y-axis of the risk table, independently of `label_color`. It was the intended behavior originally but the implementation was wrong. (#25)
* `createTTESim()` now implements the simulation file name from the base name of the model file, ignoring the entire path if provided. (#28)
* New `makeSummaryTableTTE(avnObsPercent = TRUE)` to show the proportion of events as a percentage. (#29)
* Better handling of tied times for the calculation of survival, especially if both censoring and event are observed at the same time. Internally, 0 are reorder after 1 for the same given time. Better handling incalculable survival values by explicitly keeping NA in the step function. Tested over random 100 dataset with tied times. Better handling of tied times for the calculation of the number at risk, now taking the first number of a vector if tied. Tested against `survival::survdiff()` too.


# PMXtte 0.14.0

* New `ggKAP()` function to visualize time-to-event data, either from observed or simulated data.
* New `stat_kaplanmeier()`, `stat_kaplanmeier_censor()`, `stat_kaplanmeier_median()`, `stat_kaplanmeier_pval()`, `stat_kaplanmeier_risktable()`, `stat_kaplanmeier_se()`, `stat_kaplanmeier_sim()`, low-level implementation of Kaplan-Meier curve elements.
* Start deprecating `plotKaplanMeier()` and `ggKMvpc()`.

# PMXtte 0.13.2

* Editorial changes to the documentaiton

# PMXtte 0.13.1.9000 Development version

* `summaryFollowUpTime()` arguments that inherited their documentation from `makeSummaryTable()` despite having different default values are now properly documented.
* Add `PMXFrem` as a suggested package, it is required to run `createTTESim()`.

# PMXtte 0.13.1

* Minor udpates to funciton documentation

# PMXtte 0.13.0

* makeSummaryTableTTE()
  Changed the "c" footnote:
  From:"\\textsuperscript{c}Proportion of number of event"
  To: "\\textsuperscript{c}Proportion of events"

* summaryFollowUpTime()
  Changed the footnote to
  To: \textsuperscript{a}Number of events\newline\textsuperscript{b}Total observation period
  calculated as sum of individual observation period per
  row.\newline\textsuperscript{c}Annual event rate calculated, for each row, as the number
  of events divided by total the total observation period.
  
  Changed:
  From: fTimeColNm = "\\textbf{Observation period (year)\\textsuperscript{b}}",
  To: fTimeColNm = "\\textbf{Observation period (years)\\textsuperscript{b}}",
  
  Changes to plotKaplanMeier
* Changes in legend: Survival curves -> Observed
* Changes in legend: Added Censored (default |)
* Changes in legend: Removed censor sympol from confidence intervals
* Added arguments censor.shape, censor.size and risk.table.title
* Set the default value for risk.table.title to "Number of subjects at risk"

# PMXtte 0.12.0

* Changes to `makeSummaryTable` so that a column is not printed for RTTE.
* Change default for `avnObsColNm` to `\\textbf{pEvent\\textsuperscript{c}}`
* Changed default axis labels in `plotKaplanMeier` and `ggKMvpc`.
* Changed default values of `caption`, `fTimeColNm`, `EventRateColNm`, `footnote` in `summaryFollowUpTime`.
* Changed `DOSEF` to `DOSENF` and `STUDYF` to `STUDYNF` in the documentation to a number of functions.
* Full refactoring of `ggKMMC()`. The function now calculates the covariate mean at different time points from a step function (instead of binning the observed and simulated data). This enable to deal with time-varying covariates if a data set with time varying values is provided. It can also output the results as a data.frame, and has an argument to use another statistic than the "mean" value.
* `filter_xth_event(evcount_col)` is now defaulted to `NULL`. If so, the column `EVCOUNT` will be used or re-calculated as the cumulative number of event for an individual.
* Added `createTTEStart()`, which is a function to create the starting model for a (R)TTE analysis.
* Added `createTTESim()`, which is a function to create a simulation (R)TTE model file from an existing model file.

# PMXtte 0.11.0

* Added a `NEWS.md` file to track changes to the package.
* Fixed the labeling of the simulated CI in kmmc and ggKMvpc.
