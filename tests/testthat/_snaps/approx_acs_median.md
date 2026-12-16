# approx_acs_median_by checks the length of sampling_percentage

    Code
      approx_acs_median_by(bins, .by = "NAME", sampling_percentage = c(10, 12.5))
    Condition
      Error:
      ! `sampling_percentage` must have length 1 or 6 (one value for each row of `data`), not 2.

