# getACS (development)

* `use_area_xwalk()` returns an `NA` margin of error for weighted means (`extensive = FALSE`) and says so in a message pointing to `replace_acs_medians()`. Before, the `moe` column was dropped when every row was a weighted mean (2026-12-16).
* The default ACS `year` is now 2024 (was 2022) and comes from the new `acs_default_year()`, which reads the `getACS.year` option. Use `options(getACS.year = 2022)` to keep the previous default (2026-12-16).
* `acs_survey_ts()` and `get_acs_ts()` gain `by`, the number of years between the years returned or downloaded. The default (`NULL`) is the length of the survey, as before; `by = 1` gives every year, including overlapping 5-year estimates (2026-12-16).
* `get_acs_ts()` no longer hides errors. A year that can't be downloaded is still skipped with a warning, but the warning now includes the original error, and if no year can be downloaded (for example with a misspelled `geography`) `get_acs_ts()` errors instead of returning an empty data frame (2026-12-16).
* `get_acs_geographies()`, `get_acs_sample_size()`, `make_area_xwalk()`, `assess_area_xwalk()`, `join_tigris_geometry()`, and `load_decennial_vars()` report the original error, without the "Error in `map()`: In index: 1" wrapper from purrr (2026-12-16).
* Export `parse_acs_bin_bounds()` and `approx_acs_median_by()`. `parse_acs_bin_bounds()` now reads bins with decimals (".50 to .99" was `[50, 100)` and is now `[0.5, 1)`; "10.0 to 14.9 percent" had an upper bound of 15.9 and now has 15) and open-ended bins followed by more words ("1.51 or more occupants per room"). None of the medians in `acs_median_specs()` use these bins. `approx_acs_median_by()` errors if `sampling_percentage` isn't length 1 or one value for each row (2026-12-16).

* Add `assess_area_xwalk()` to recommend a Census geography (county, tract, or block group) to interpolate ACS data from for each area. It reports `exposure`, the share of each area's weight that comes from partial units (where interpolation assumes the part of a unit inside an area matches the whole unit), and recommends the coarsest geography with an exposure of at most `max_exposure` or else the finest one. With `table` and `acs_year`, geographies that are not published for the tables are not recommended (from `tidycensus::acs5_geography`) (2026-12-11).
* Add `approx_acs_median()`, `replace_acs_medians()`, `acs_median_specs()`, `get_acs_sample_size()` and `acs_sampling_percentage()` to recalculate medians and their margins of error from interpolated bin counts (income, home value, rent, year built, age), instead of averaging tract medians. An R port of the approach in [census-data-aggregator](https://github.com/datadesk/census-data-aggregator) by the Los Angeles Times Data Desk (MIT license, see `inst/COPYRIGHTS`) with bin bounds parsed from ACS column titles, `NA` for medians in open-ended bins, and optional Pareto interpolation. The `estimate_method` column records how each median was calculated, including `"open_ended_moe"` when the median is valid but a bound of its margin of error is in an open-ended bin. Bins are combined within `by` (by default `NAME` plus `geography` and `year` if present, and the groups of a grouped data frame), so stacked years are kept apart. The sampling percentage comes from `get_acs_sample_size()` (B98001 interviews over B25001 housing units for any county) and is matched on `geoid` and year; no rate is bundled (2026-12-10).
* Add `acs_universe_weights()` and a named `weight_col` for `use_area_xwalk()` (for example `c(housing = "perc_HOUSING20", population = "perc_POP20")`) to pick the interpolation weight from the universe of each table. The output gets a `weight` column. The shipped table covers the universes used in the Baltimore neighborhood profiles; other universes error until added with `universe_weights` (2026-12-10).
* `use_area_xwalk()`: `extensive` can now be a logical vector or a function of the data to combine counts and medians or averages. With the default `TRUE`, it warns if a table title starts with "Median", "Average", "Mean", "Per capita", or "Gini" (2026-12-10).
* Add `replace_acs_averages()` and `acs_average_specs()` to recalculate averages such as average household size (B25010) as a ratio of interpolated counts, with the ratio margin of error. Rows are matched on `by` (by default `NAME` plus `geography` and `year` if present, and the groups of a grouped data frame), and stacked rows that `by` can't tell apart are an error (2026-12-10).
* `cache_table` is deprecated in `get_acs_tables()`, `get_acs_geographies()`, `get_acs_geography()`, `get_acs_ts()`, and `get_decennial_ts()` and is no longer passed to tidycensus, which (>= 2.0.0) requests tables with Census API groups and warned on every call that `cache_table` was ignored. For the same reason `cache` is deprecated in `load_acs_vars()` and `load_decennial_vars()` and no longer passed to `tidycensus::load_variables()` (2026-12-10).
* `get_acs_tables()` checks `table` against the variable metadata for the year (`check_table = TRUE`) and skips tables that are missing with a warning instead of erroring; if none are left it returns an empty tibble with a warning. Subject and profile tables are checked against their own datasets. tidycensus (>= 2.0.0) no longer caches variable metadata, so the table IDs for each dataset and year are cached in the getACS cache directory (2026-12-10).
* Add `join_acs_change()` to join earlier estimates and calculate change over time, with optional margin of error and significance of the change. `year_col` must be numeric (2026-12-10).
* `make_area_xwalk()`: blocks that cross an area boundary are now split between the areas by area share (`placement = "split"`, the default, with `min_block_share`). `placement = "surface"` and `"centroid"` assign each block to the area containing its point; `"largest"` is deprecated and uses `"split"`. Coverage shares are now calculated from the blocks directly, and tract shares are rounded to 5 digits (`digits = 5`, previously 2). A tract with one weight but not another now has a weight of 0, not `NA`.
* New `min_weight_share` argument in `make_area_xwalk()` (off by default) errors if `area` is assigned less than this share of the block weight, for example `0.99` for areas that should cover all of `block_xwalk`. A lower share means area was lost (such as to invalid geometry) and every estimate would be too low (2026-12-10).
* `make_area_xwalk()` now errors if more than slivers of `area` overlap (`overlap = "error"`, `overlap_tolerance = 0.001`). Use `overlap = "warn"` or `"ignore"` to continue (each block, or each part of a split block, goes to the first area containing it, so a block is never counted twice), or `overlap = "all"` to assign blocks to every area they are in (results are valid for each area but can't be summed across areas).
* `use_area_xwalk()` returns `NA` for percentages and their margins of error where the denominator rounds to 0 at `digits`. Percentages are calculated from unrounded sums, so an area with a tiny share of a tract (such as a park) could get a percentage like 100% next to an estimate and denominator of 0 (2026-12-11).
* `use_area_xwalk()` is faster. Percentages and reliability are now calculated from the unrounded weighted sums and estimates and margins of error are rounded last. A new `moe_scale` argument sets what each tract's margin of error is multiplied by before margins of error are combined: `"weight"` (default, the tract's weight), `"sqrt_weight"` (an approximation that includes allocation error, checked against published block group estimates in Baltimore City, Philadelphia, and Richmond), or `"none"` (the full tract margin of error, the previous behavior). Rows with a zero or missing weight no longer contribute to margins of error. Weighted means (`extensive = FALSE`) leave out rows with a missing weight.
* Fix margins of error for weighted sums: zero estimates are now identified for each tract and not from the rounded total, and the margin of error is `NA`-safe when all zero-estimate margins of error are missing. Requires tidycensus (>= 2.0.0), and `moe_sum_ext()` is removed.
* `collapse_acs_variables()` now calculates percent estimates and margins of error from the collapsed estimates and denominator with the ACS handbook formula for proportions, instead of summing percents. Percents and reliability use the unrounded collapsed sums, and estimates and margins of error are rounded last. A missing margin of error no longer makes the collapsed margin of error `NA` when `na.rm = TRUE`. `extensive = FALSE` is now an error, and `reliability = TRUE` now works without percent columns.
* `join_acs_percent()` returns a percent margin of error of 0 (not the ratio formula value) when the proportion formula gives exactly 0.
* Document the margin of error methods and cite the ACS General Handbook and Worked Examples.
* Require ggplot2 (>= 4.0.0). `geom_acs_errorbarh()` and `aes_errorbarh()` are deprecated; use `geom_acs_errorbar(orientation = "y")`. `geom_acs_errorbar()` now follows the ggplot2 orientation convention (`"y"` is horizontal, the default) and uses `geom_errorbar()` internally. (2026-12-09)
* Error bars from `geom_acs_errorbar()`, `geom_acs_col()` and `aes_errorbar*()` are now limited to 0 (and 1 if `perc = TRUE`) by default. Use the new `limits` argument to change this. (2026-12-09)
* Add `plot_acs_col()` function. (2026-12-09) Bars and error bars always use the same column (`value_col`/`moe_col`, set `x` only to match), panels with more than one bar per category are dodged (and stacking them is an error), inputs are checked when the plot is created, the fill legend is kept when `fill` isn't `y`, the source caption uses the `table_id` and `year` columns of `data` (no more default year of 2022; `table = FALSE` for no caption), and plots get default alt text (2026-12-11).
* `geom_acs_col()`: error bars now use a position matching the bars (`"dodge"` or `position_dodge()` dodges them too) and positions they can't match (such as `"fill"`) are an error. `x` defaults to `NULL` (the value column) and any other column is an error because the error bars would not match (2026-12-11).
* `geom_acs_col()`: `orientation = "y"` (default) now draws horizontal bars as in ggplot2 (previously `"y"` drew vertical bars); arguments `errorbar_value` and `scale_value` are deprecated in favor of `errorbar` and `scale`; `errorbar_params` is merged with defaults; bars default to `color = NA, alpha = 0.85`. (2026-12-09)
* Add `{tibble}` to Imports and add development version of `{tigris}` to Remotes (at least until [this PR](https://github.com/walkerke/tigris/pull/173) is merged).
* Add `join_acs_percent_parent()` function.
* Export `join_acs_denominator()` function.
* Add `assign_acs_reliability()` function (2024-06-09).
* Add `na_zero` argument to return `NA` as the MOE when all MOE values are 0 and collapsing groups with `collapse_acs_variables()`.
* Clean-up documentation by filling in missing arguments (2024-09-17).
* Add `load_decennial_vars()` `label_decennial_data()` functions (2024-09-17).
* Add `collapse` argument to `labs_acs_survey()` (2025-02-10).

# getACS 0.1.1.9003

* Set 2022 to the default year (instead of 2021) following [release of 2018-2022 5-year ACS data](https://www.census.gov/programs-surveys/acs/news/data-releases/2022/release-schedule.html) in December 2023.
* Add `collapse_acs_variables()` helper function.
* Add `gt_acs_compare()` function.
* Add `load_acs_vars()` function as wrapper for `tidycensus::load_variables()`.
* Add `jam_values` reference data.
* Add `get_decennial_ts()` function.
* Add experimental functions `geom_acs_errorbarh()` and `geom_acs_errorbarv()`
* Add `extensive` parameter to `use_area_xwalk()` to support calculation of weighted mean estimates.
* Fix errors due to invalid geometry in `make_block_xwalk()` and `make_area_xwalk()` functions.
* Improve handling of named `variables` parameter by `get_acs_tables()`

# getACS 0.1.1

* Add working versions of the `make_block_xwalk()`, `make_area_xwalk()`, and `use_area_xwalk()` functions.
* Add `tigerweb_geo_index` and `race_iteration` reference data.
* Add vignettes.

# getACS 0.1.0

* Initial release. Package name subject to change.
