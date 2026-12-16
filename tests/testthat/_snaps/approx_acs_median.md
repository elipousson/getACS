# approx_acs_median_by checks the length of sampling_percentage

    Code
      approx_acs_median_by(bins, .by = "NAME", sampling_percentage = c(10, 12.5))
    Condition
      Error:
      ! `sampling_percentage` must have length 1 or 6 (one value for each row of `data`), not 2.

# get_acs_sample_size() checks every year before downloading

    Code
      get_acs_sample_size(state = "MD", year = c(2022, 2022.5))
    Condition
      Error in `get_acs_sample_size()`:
      ! `year` must be one or more whole numbers.
    Code
      get_acs_sample_size(state = "MD", year = c(2022, NA))
    Condition
      Error in `get_acs_sample_size()`:
      ! `year` must be one or more whole numbers.
    Code
      get_acs_sample_size(state = "MD", year = "2022")
    Condition
      Error in `get_acs_sample_size()`:
      ! `year` must be one or more whole numbers.

