# get_decennial_ts() reports geography errors from the caller

    Code
      get_decennial_ts(geography = c("county", "state"), variables = "P1_001N")
    Condition
      Error:
      ! `geography` must be a single string, not a character vector.

# get_decennial_ts() errors on output values other than tidy

    Code
      get_decennial_ts("state", variables = "P1_001N", output = "wide")
    Condition
      Error:
      ! `output` must be "tidy", not "wide".
      i Use `pivot_acs_wider()` to reshape the returned data.

