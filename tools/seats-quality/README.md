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
