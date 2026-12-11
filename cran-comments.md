## Test environment

Windows 11 x64, R 4.5.0 (UCRT), GCC 14.2.0 / Rtools45. A public-tree source
snapshot is built outside the working tree. PDF, HTML and vignette checks use
MiKTeX and the installed optional documentation tools. System-clock verification
is disabled; incoming and remote metadata checks remain enabled.

## Check results

Full and dependency-only `R CMD check --as-cran` each report 0 errors, 0 warnings
and 1 NOTE (incoming feasibility).

Expected incoming-feasibility findings are a new submission and the optional
`surveyBurden` dependency, which is pending CRAN publication. Calls that need it
are guarded and explain how to install it.

## Synthetic verification

The suite has 24 assertions, one per documented behaviour. Realistic simulation decision gates, report/run
parity, independent audit/ledger reconciliation and the one-page audit proof pass.
All flags and decisions for 500 simulated cases match the v0.4.0 baseline.
Public examples and setup/manual parity are checked locally. No private exports
are read or included. Excel import uses guarded optional `readxl`; core CSV input
continues to use required `data.table`. No new hard dependency is introduced.
