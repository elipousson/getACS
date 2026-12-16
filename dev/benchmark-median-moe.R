# Benchmark: margins of error of bin-interpolated medians against published
# tract margins of error, under three sampling percentages.
#
# Follows baltimorecensus dev/validate-median-moe.R, which checked Baltimore
# City only, and adds Philadelphia and Richmond (the places used for the
# `moe_scale` benchmark in baltimorecensus dev/benchmark-scale-moe-county.R)
# and Baltimore County as a suburban county. Baltimore City is repeated as a
# control.
#
# For each tract, approx_acs_median_by() approximates the median from the bins
# of the table with a design factor of 1 and the sampling percentage of the
# county:
# - nominal_12.5: 12.5 percent (the Data Desk value for the 5-year ACS)
# - county_initial: initial addresses selected / housing units (B98001_001 /
#   B25001_001)
# - county_interviews: final interviews / housing units (B98001_002 /
#   B25001_001), the default of acs_sampling_percentage()
#
# A ratio of approximate to published MOE near 1 supports the rate.
#
# Run from the package root (needs a Census API key):
#   Rscript dev/benchmark-median-moe.R
# Writes dev/benchmark-median-moe.csv (summary by place, year, median, and
# sampling percentage).

devtools::load_all(quiet = TRUE)
suppressPackageStartupMessages(library(dplyr))

places <- tibble::tribble(
  ~place,              ~state, ~county,
  "Baltimore city, MD", "24",   "510",
  "Philadelphia, PA",   "42",   "101",
  "Richmond city, VA",  "51",   "760",
  "Baltimore County, MD", "24", "005"
)
years <- c(2015, 2019, 2022, 2024)

specs <- tibble::tribble(
  ~median_var,  ~bin_table, ~ids,            ~label,
  "B19013_001", "B19001",   2:17,            "Household income",
  "B25077_001", "B25075",   2:27,            "Home value",
  "B01002_001", "B01001",   c(3:25, 27:49),  "Median age, total"
)

download_tract_tables <- function(state, county, year) {
  get_acs_tables(
    geography = "tract",
    table = c(specs$bin_table, sub("_.*", "", specs$median_var)),
    state = state,
    county = county,
    year = year,
    quiet = TRUE
  )
}

sampling_rates <- function(state, county, year) {
  size <- get_acs_sample_size(state = state, county = county, year = year)
  c(
    nominal_12.5 = 12.5,
    county_initial = size$pct_initial,
    county_interviews = size$pct_interviews
  )
}

compare_place_year <- function(place, state, county, year) {
  message("Benchmarking ", place, " ", year)
  data <- download_tract_tables(state, county, year)
  rates <- sampling_rates(state, county, year)

  purrr::map(seq_len(nrow(specs)), \(i) {
    spec <- specs[i, ]
    bin_vars <- sprintf("%s_%03d", spec$bin_table, spec$ids[[1]])

    # B01001 has male and female bins with the same bounds: sum them
    bins <- data |>
      filter(variable %in% bin_vars) |>
      (\(d) bind_cols(d, parse_acs_bin_bounds(d$column_title)))() |>
      summarise(
        estimate = sum(estimate),
        .by = c(GEOID, lower, upper)
      )

    published <- data |>
      filter(variable == spec$median_var) |>
      select(GEOID, published = estimate, published_moe = moe)

    purrr::imap(rates, \(rate, rate_name) {
      approx_acs_median_by(
        bins,
        .by = "GEOID",
        sampling_percentage = rate
      ) |>
        mutate(sampling = rate_name, rate = rate)
    }) |>
      bind_rows() |>
      inner_join(published, by = "GEOID") |>
      mutate(
        place = place,
        year = year,
        label = spec$label
      )
  }) |>
    bind_rows()
}

comparison <- purrr::pmap(
  tidyr::crossing(places, year = years),
  compare_place_year
) |>
  bind_rows() |>
  filter(
    !is.na(estimate),
    !is.na(moe),
    !is.na(published_moe),
    published_moe > 0
  ) |>
  mutate(moe_ratio = moe / published_moe)

summary <- comparison |>
  summarise(
    rate = first(rate),
    n_tracts = n(),
    p10 = quantile(moe_ratio, 0.1),
    median_ratio = median(moe_ratio),
    p90 = quantile(moe_ratio, 0.9),
    corr_log = cor(log(moe), log(published_moe)),
    .by = c(place, year, label, sampling)
  ) |>
  mutate(across(c(rate, p10, median_ratio, p90, corr_log), \(x) round(x, 2))) |>
  arrange(label, sampling, place, year)

print(summary, n = Inf, width = Inf)

readr::write_csv(summary, "dev/benchmark-median-moe.csv")
