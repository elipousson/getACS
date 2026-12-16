# load_decennial_vars() warns for failed years and errors if all fail

    Code
      vars <- load_decennial_vars(c(2020, 2010), dataset = "pl")
    Condition
      Warning:
      Can't load Decennial Census variables for 2010.
      Caused by error in `tidycensus::load_variables()`:
      ! API endpoint not found.

---

    Code
      load_decennial_vars(2010, dataset = "pl", quiet = TRUE)
    Condition
      Error in `load_decennial_vars()`:
      ! Can't load Decennial Census variables for any year: 2010.
      Caused by error in `tidycensus::load_variables()`:
      ! API endpoint not found.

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

