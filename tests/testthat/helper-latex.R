# Capture the LaTeX code printed by the summary table functions, one line per
# element.
#
# Hmisc < 5 starts the output of latex() with a comment line,
# "%latex.default(...)%"; Hmisc >= 5 does not. It is dropped here so that
# line numbers are the same with both, e.g. on R 4.2 (CI) and R 4.6.
capture_latex <- function(x) {
  out <- utils::capture.output(x)
  out[!startsWith(out, "%latex.default(")]
}
