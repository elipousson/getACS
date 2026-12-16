# get_acs_geographies() reports errors from the caller

    Code
      get_acs_geographies(geography = "block", variables = "B01003_001", quiet = TRUE)
    Condition
      Error:
      ! `geography` can't be "block" when downloading ACS data.

# get_acs_ts() skips unavailable years and errors when all fail

    Code
      data <- get_acs_ts("state", variables = "B01003_001", year = c(2022, 2017),
      quiet = TRUE)
    Condition
      Warning:
      Data unavailable for year 2017.
      Caused by error in `get_acs_geographies()`:
      ! API endpoint not found.

---

    Code
      get_acs_ts("statez", variables = "B01003_001", year = c(2022, 2017), quiet = TRUE)
    Condition
      Error:
      ! Can't download ACS data for any year: 2022 and 2017.
      Caused by error in `get_acs_geographies()`:
      ! Unknown geography.

# wrappers error on output values other than tidy

    Code
      get_acs_tables("state", variables = "B01003_001", output = "wide")
    Condition
      Error:
      ! `output` must be "tidy", not "wide".
      i Use `pivot_acs_wider()` to reshape the returned data.
    Code
      get_acs_geographies("state", variables = "B01003_001", output = "wide")
    Condition
      Error:
      ! `output` must be "tidy", not "wide".
      i Use `pivot_acs_wider()` to reshape the returned data.
    Code
      get_acs_ts("state", variables = "B01003_001", output = "wide")
    Condition
      Error:
      ! `output` must be "tidy", not "wide".
      i Use `pivot_acs_wider()` to reshape the returned data.
    Code
      get_acs_sample_size("state", state = "MD", year = 2022, output = "wide")
    Condition
      Error in `get_acs_sample_size()`:
      ! `output` must be "tidy", not "wide".
      i Use `pivot_acs_wider()` to reshape the returned data.

