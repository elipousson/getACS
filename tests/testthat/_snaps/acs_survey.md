# acs_default_year() uses the getACS.year option

    Code
      acs_default_year()
    Condition
      Error:
      ! `getOption("getACS.year")` must be a whole number, not the string "2022".

# acs_survey_ts() steps back by the survey length or `by`

    Code
      acs_survey_ts("acs5", 2024, by = 0)
    Condition
      Error:
      ! `by` must be a whole number larger than or equal to 1 or `NULL`, not the number 0.

