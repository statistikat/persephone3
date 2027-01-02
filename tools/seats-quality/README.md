# SEATS quality regression

From the repository root with the pinned rkalos and Persephone3 installed, run
`Rscript --vanilla tools/verify-seats-quality.R`. The check needs no JVM or
network. It fits every series with seven TRAMO/SEATS and six X-13 presets.
All 1,512 WK grades and all 936 overall grades must match exactly. A separate
check allows an absolute p-value difference of 0.000002 for numerical variation
in fitting and filter evaluation. Grade thresholds have no tolerance.

## Inputs

`series.tsv` contains the 72 monthly series with successful JDemetra+ results
across the 13 presets in the Eurostat comparison. Each row gives the dataset
and geography, starting year, starting month and space-separated observations.
The 18-observation Kosovo passenger series lacks a paired reference fit and
is excluded. The common window for 58 series is January 2005 to December 2025.
Other rows retain their individual benchmark windows.

Source: Eurostat, downloaded 30 November 2026. Passenger counts use
[avia_paoc](https://ec.europa.eu/eurostat/databrowser/view/AVIA_PAOC/default/table?lang=en)
with PAS, PAS_CRD, total schedules and coverage. Unadjusted production indices use
[sts_inpr_m](https://ec.europa.eu/eurostat/databrowser/view/STS_INPR_M/default/table?lang=en)
with PRD, I21, B–D and NSA.

## Reference

`grades.tsv` records the result of JDemetra+ 3.9.0's default diagnostic
factories and overall summary, including all defined tests. The last six
columns apply only to SEATS. X-13 presets RSA2 and RSA5 correspond to the
Persephone3 names rsa2c and rsa5c.

To regenerate independently, change to this directory and place the
JDemetra+ 3.9.0 toolkit, SA, TRAMO/SEATS and X-13 API and core jars and
dependencies on the Java classpath. Run the following with a compatible JDK.

```sh
java Reference.java > candidate.tsv
diff -u grades.tsv candidate.tsv
```

These files are excluded from the R package. The native implementation has
no runtime dependency on this reference.

## Short histories

From the repository root, run `Rscript --vanilla tools/seats-quality/history.R`.
Append `--java` to run a separate [kernel check](ShortHistory.java) with
the JDemetra+ 3.9 or 3.10 jars on the classpath. Neither mode edits the
936-case grade reference.

The study fits TRAMO/SEATS RSA0 to 678 histories. It includes the
[18 published Kosovo observations](../../inst/tinytest/fixtures/kosovo-air.csv)
from the passenger dataset above, prefixes of the 72 monthly series, and
monthly and quarterly controls from `AirPassengers` and `UKgas`.
Both Java versions require three seasonal cycles even with their preliminary
check disabled. The SEATS stage enforces its own minimum. Native RSA0
requires 18 observations at either frequency. This leaves 291 paired fits,
379 native-only monthly fits, six Java-only quarterly fits and two refusals
by both engines. The check compares all paired adjusted series.

For each Eurostat prefix, add one month and measure the absolute revision of
the previous adjusted endpoint as a percentage of the mean absolute value of
the shorter input. Across 72 series, the median revision was 0.969% at
18 months and 0.392% at 36 months. Different endpoints can also reflect
different economic events. These examples illustrate why the opt-in history
review is separate from the grade. They do not establish a reliability
threshold.
