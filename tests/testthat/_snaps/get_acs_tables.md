# get_acs_geographies() reports errors from the caller

    Code
      get_acs_geographies(geography = "block", variables = "B01003_001", quiet = TRUE)
    Condition
      Error in `map()`:
      i In index: 1.
      Caused by error:
      ! `geography` can't be "block" when downloading ACS data.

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

