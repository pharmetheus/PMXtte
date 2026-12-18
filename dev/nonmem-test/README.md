# NONMEM validation

Validates in NONMEM the code written by `createTTEStart()` and
`createTTESim()`, for each distribution, TTE and RTTE, and exact and
interval-censored event times.

The data are simulated in R with known parameters (`expected.csv`): the
NONMEM estimates should recover them, and the NONMEM simulations should match
the data.

## Workflow

R runs locally, in `nmtest/` (package root). NONMEM runs on the server, in one
folder, here `<server>/nmtest/`. Keep all files of a run in that folder.

| Step | Where | Do | Then copy |
|---|---|---|---|
| 1 | local | `devtools::load_all()`<br>`source("dev/nonmem-test/make-nonmem-tests.R")`<br>`make_tests("nmtest")` | `<run>.mod`, `<run>.csv`, `<run>_sim.csv`<br>local `nmtest/` → `<server>/nmtest/` |
| 2 | server | Run the estimations: `execute <run>.mod` | `<run>.ext` (and `<run>.lst`)<br>`<server>/nmtest/` → local `nmtest/` |
| 3 | local | `make_sims("nmtest")` (reads the `.ext`, prints the PsN commands of step 4) | `<run>_sim.mod`<br>local `nmtest/` → `<server>/nmtest/` |
| 4 | server | Run the simulations: `execute <run>_sim.mod -extra_output=simtab_<run>.csv` | `simtab_<run>.csv`<br>`<server>/nmtest/` → local `nmtest/` |
| 5 | local | `check_sims("nmtest")` | |

* `simtab_<run>.csv` is comma-separated, with a header. NONMEM writes it in the
  PsN run subfolder (`<run>_sim.dir1/NM_run1/`): `-extra_output` copies it
  next to the model. Without it, take it from `NM_run1/`.
* `simtab_<run>.csv` is appended to: delete it before running a simulation
  again in the same folder.

## Runs

| Run | Data | True values |
|---|---|---|
| `tte_exponential` | TTE, exact times | LAM = 0.005 |
| `tte_weibull` | TTE, exact times | LAM = 0.01, GAM = 1.5 |
| `tte_weibull_exp` | TTE, exact times | LAM = 0.001, BETA = 0.5 |
| `tte_gompertz` | TTE, exact times | LAM = 0.003, GAM = 0.01 |
| `tte_loglogistic` | TTE, exact times | LAM = 0.01, GAM = 2 |
| `tte_lognormal` | TTE, exact times | MU = 4.6, SIG = 1 |
| `ic_weibull` | TTE, interval censored | LAM = 0.01, GAM = 1.5 |
| `ic_loglogistic` | TTE, interval censored | LAM = 0.01, GAM = 2 |
| `ic_lognormal` | TTE, interval censored | MU = 4.6, SIG = 1 |
| `rtte_loglogistic` | RTTE, IIV | LAM = 0.02, GAM = 2, OMEGA = 0.1 |
| `rtte_lognormal` | RTTE, IIV | MU = 3.9, SIG = 0.8, OMEGA = 0.01 |

TTE: 500 subjects; RTTE: 200 subjects; follow-up 336 days. Interval censoring:
visits every 28 days (`VISIT=1`), `EVID=2` at visits without event, `EVID=0,
DV=1` at the visit where the event is seen. Initial estimates are about 30%
off the true values.

## What to check

Estimation:

- [ ] NM-TRAN accepts all models, in particular `PCHZ` (set in `$PK`,
  redefined in `$ERROR`, `ic_*`), `PHI()` (`*_lognormal`) and
  `tte_weibull_exp`.
- [ ] Minimization and covariance step successful.
- [ ] Estimates within about 2 SE of the true values.
- [ ] No numerical problem in the log-normal runs at late times.

Simulation:

- [ ] NM-TRAN accepts all models and the runs finish.
- [ ] `check_sims()` gives no warning, simulated and observed results are
  close, and `only_visit_times` is `TRUE` for the `ic_*` runs.
