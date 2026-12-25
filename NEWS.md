# sssUtils (development version)

* Initial CRAN submission.

* feat: add env-var path helpers `sss_base()`, `sss_path()`, `sss_check_environment()`
* deprecate: `get_base_path()` (soft) → use `sss_path()` instead

* feat: support for parsing and validating inflation target months, configurable handling when CPI data for a target month is missing, and stricter validation of child-care base CPI years.
