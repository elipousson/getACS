test_that("parse_acs_bin_bounds handles closed, open-top, and open-bottom bins", {
  b <- parse_acs_bin_bounds(c(
    "Less than $10,000", "$10,000 to $14,999", "$200,000 or more",
    "Under 5 years", "20 years", "85 years and over",
    "Built 1939 or earlier", "Built 2014 or later", "Built 2000 to 2009",
    "Total:", "With cash rent:", "No cash rent"
  ))

  expect_equal(
    b$lower,
    c(0, 10000, 200000, 0, 20, 85, -Inf, 2014, 2000, NA, NA, NA)
  )
  expect_equal(
    b$upper,
    c(10000, 15000, NA, 5, 21, NA, 1940, NA, 2010, NA, NA, NA)
  )
})

test_that("parse_acs_bin_bounds steps closed bounds at the precision of the bin", {
  # C17002 (ratio of income to poverty level), B25070 (gross rent as a
  # percentage of household income), B25014 (occupants per room)
  b <- parse_acs_bin_bounds(c(
    "Under .50", ".50 to .99", "1.00 to 1.24", "2.00 and over",
    "Less than 10.0 percent", "10.0 to 14.9 percent", "50.0 percent or more",
    "0.50 or less occupants per room", "1.01 to 1.50 occupants per room",
    "2.01 or more occupants per room", "Moved in 1989 or earlier",
    "90 or more minutes"
  ))

  expect_equal(
    b$lower,
    c(0, 0.5, 1, 2, 0, 10, 50, -Inf, 1.01, 2.01, -Inf, 90)
  )
  expect_equal(
    b$upper,
    c(0.5, 1, 1.25, NA, 10, 15, NA, 0.51, 1.51, NA, 1990, NA)
  )
})

test_that("approx_acs_median_by checks the length of sampling_percentage", {
  bins <- data.frame(
    NAME = rep(c("a", "b"), each = 3),
    estimate = c(10, 20, 10, 5, 5, 30),
    lower = c(0, 10, 20),
    upper = c(10, 20, 30)
  )

  res <- approx_acs_median_by(bins, .by = "NAME", sampling_percentage = 12.5)
  expect_equal(res$NAME, c("a", "b"))
  expect_equal(res$estimate[[1]], 15)

  rates <- approx_acs_median_by(
    bins,
    .by = "NAME",
    sampling_percentage = rep(c(12.5, NA), each = 3)
  )
  expect_false(is.na(rates$moe[[1]]))
  expect_true(is.na(rates$moe[[2]]))

  expect_snapshot(
    approx_acs_median_by(bins, .by = "NAME", sampling_percentage = c(10, 12.5)),
    error = TRUE
  )
})

test_that("approx_acs_median interpolates linearly and gives the datadesk SE", {
  res <- approx_acs_median(
    c(10, 20, 10), c(0, 10, 20), c(10, 20, 30),
    sampling_percentage = 12.5
  )

  expect_equal(res$estimate, 15)
  # SE_p = sqrt(87.5 / (40 * 12.5) * 50^2) / 100; bounds at 0.5 +/- SE_p
  expect_equal(res$se, 4.1833, tolerance = 1e-4)
  expect_equal(res$moe, qnorm(0.95) * res$se)
  expect_false(res$open_ended)
  expect_false(res$moe_open_ended)

  # No sampling percentage, no MOE
  expect_true(is.na(approx_acs_median(c(10, 20, 10), c(0, 10, 20), c(10, 20, 30))$moe))
})

test_that("approx_acs_median sorts bins and supports other confidence levels", {
  a <- approx_acs_median(c(10, 20, 10), c(0, 10, 20), c(10, 20, 30), 12.5)
  shuffled <- approx_acs_median(c(10, 10, 20), c(20, 0, 10), c(30, 10, 20), 12.5)
  expect_equal(shuffled, a)

  at_95 <- approx_acs_median(c(10, 20, 10), c(0, 10, 20), c(10, 20, 30), 12.5, level = 95)
  expect_equal(at_95$moe, qnorm(0.975) * a$se)
})

test_that("approx_acs_median is NA when the median is in an open-ended bin", {
  top <- approx_acs_median(c(1, 1, 10), c(0, 10, 20), c(10, 20, NA), 12.5)
  expect_true(is.na(top$estimate))
  expect_true(top$open_ended)

  bottom <- approx_acs_median(c(10, 1, 1), c(-Inf, 10, 20), c(10, 20, 30))
  expect_true(is.na(bottom$estimate))
  expect_true(bottom$open_ended)
})

test_that("a MOE bound in an open-ended bin keeps the median but drops the MOE", {
  res <- approx_acs_median(
    n = c(1, 1, 50, 48),
    lower = c(0, 10, 20, 30),
    upper = c(10, 20, 30, NA),
    sampling_percentage = 5
  )

  expect_equal(res$estimate, 29.6)
  expect_true(is.na(res$moe))
  expect_false(res$open_ended)
  expect_true(res$moe_open_ended)
})

test_that("approx_acs_median is NA without error for empty or missing counts", {
  expect_true(is.na(approx_acs_median(c(0, 0), c(0, 10), c(10, 20))$estimate))
  expect_true(is.na(approx_acs_median(c(1, NA), c(0, 10), c(10, 20))$estimate))
})

test_that("pareto interpolation differs from linear within a bin", {
  n <- c(100, 100, 100)
  lower <- c(10, 20, 40)
  upper <- c(20, 40, 80)

  linear <- approx_acs_median(n, lower, upper)$estimate
  pareto <- approx_acs_median(n, lower, upper, method = "pareto")$estimate

  expect_equal(linear, 30)
  expect_lt(pareto, linear)
  expect_gt(pareto, 20)
})

test_that("acs_sampling_percentage matches on geoid and year", {
  sample_size <- data.frame(
    geoid = c("24510", "24005", "24510"),
    year = c(2022, 2022, 2021),
    pct_interviews = c(5.8, 7.1, 6.0),
    pct_initial = c(13.6, 12.0, 13.0)
  )

  expect_equal(
    acs_sampling_percentage(2022, geoid = "24005", sample_size = sample_size),
    7.1
  )
  expect_equal(
    acs_sampling_percentage(2021:2022, geoid = "24510", sample_size = sample_size),
    c(6.0, 5.8)
  )
  expect_equal(
    acs_sampling_percentage(
      2022,
      geoid = "24510",
      sample_size = sample_size,
      type = "initial"
    ),
    13.6
  )
  # No row for the place: NA, never another county's rate
  expect_true(is.na(
    acs_sampling_percentage(2022, geoid = "06037", sample_size = sample_size)
  ))
  expect_error(
    acs_sampling_percentage(2022, sample_size = sample_size),
    "geoid.*required"
  )
})

test_that("get_acs_sample_size calculates rates from B98001 and B25001", {
  # Published 2022 ACS 5-year values for Baltimore city
  local_mocked_bindings(
    get_acs = function(geography, variables, ...) {
      tibble::tibble(
        GEOID = "24510",
        NAME = "Baltimore city, Maryland",
        variable = names(variables),
        estimate = c(40062, 17028, 293555),
        moe = NA_real_
      )
    },
    .package = "tidycensus"
  )

  out <- get_acs_sample_size(state = "24", county = "510", year = 2022)

  expect_equal(out$geoid, "24510")
  expect_equal(out$year, 2022)
  expect_equal(out$pct_interviews, 17028 / 293555 * 100)
  expect_equal(out$pct_initial, 40062 / 293555 * 100)
  expect_equal(
    acs_sampling_percentage(2022, geoid = "24510", sample_size = out),
    5.80061657951661
  )
})

income_bins <- function(counts, name) {
  data.frame(
    NAME = name,
    variable = sprintf("B19001_%03d", 2:4),
    estimate = counts,
    moe = 1,
    column_title = c("Less than $10,000", "$10,000 to $14,999", "$15,000 or more"),
    simple_table_title = "Household Income"
  )
}

interp <- rbind(
  income_bins(c(1000, 2000, 1000), "a"),
  income_bins(c(100, 100, 3000), "b"),
  data.frame(
    NAME = c("a", "b"), variable = "B19013_001", estimate = c(111, 222),
    moe = NA_real_, column_title = "Median Household Income",
    simple_table_title = "Median Household Income"
  ),
  data.frame(
    NAME = c("a", "b"), variable = "B25031_001", estimate = c(5, 6),
    moe = NA_real_, column_title = "Median Gross Rent by Bedrooms",
    simple_table_title = "Median Gross Rent by Bedrooms"
  )
)
sample_size <- data.frame(geoid = "24510", year = 2024, pct_interviews = 5)

test_that("replace_acs_medians recomputes medians and flags the method", {
  out <- replace_acs_medians(interp, year = 2024, geoid = "24510", sample_size = sample_size)
  inc <- out[out$variable == "B19013_001", ]

  expect_equal(inc$estimate[inc$NAME == "a"], 12500)
  expect_equal(inc$estimate_method[inc$NAME == "a"], "bin_interpolation")
  expect_false(is.na(inc$moe[inc$NAME == "a"]))

  # Median in the open-ended bin: no estimate (the open bin must not be dropped)
  expect_true(is.na(inc$estimate[inc$NAME == "b"]))
  expect_equal(inc$estimate_method[inc$NAME == "b"], "open_ended_bin")

  # No bin table: weighted mean kept and flagged
  rent <- out[out$variable == "B25031_001", ]
  expect_equal(rent$estimate, c(5, 6))
  expect_equal(rent$estimate_method, rep("weighted_mean", 2))

  # Non-median rows untouched
  expect_true(all(is.na(out$estimate_method[out$variable == "B19001_002"])))
  expect_equal(
    out$estimate[out$variable == "B19001_002"],
    interp$estimate[interp$variable == "B19001_002"]
  )
})

test_that("replace_acs_medians keeps an existing estimate_method column", {
  data <- interp
  data$estimate_method <- "ratio"

  out <- replace_acs_medians(data, year = 2024, geoid = "24510", sample_size = sample_size)

  expect_equal(out$estimate_method[out$variable == "B19001_002"], rep("ratio", 2))
  expect_equal(out$estimate_method[out$variable == "B25031_001"], rep("weighted_mean", 2))
})

test_that("replace_acs_medians warns and drops the MOE without a sample size", {
  expect_warning(
    out <- replace_acs_medians(
      interp,
      year = 1999,
      geoid = "24510",
      sample_size = sample_size
    ),
    "1999"
  )
  expect_equal(out$estimate[out$variable == "B19013_001" & out$NAME == "a"], 12500)
  expect_true(is.na(out$moe[out$variable == "B19013_001" & out$NAME == "a"]))
})

test_that("replace_acs_medians adds male and female bins for total age", {
  age <- data.frame(
    NAME = "a",
    variable = c("B01001_003", "B01001_004", "B01001_027", "B01001_028", "B01002_001"),
    estimate = c(10, 10, 10, 10, 99),
    moe = NA_real_,
    column_title = c("Under 5 years", "5 to 9 years", "Under 5 years", "5 to 9 years", "Median Age"),
    simple_table_title = c(rep("Sex by Age", 4), "Median Age by Sex")
  )

  out <- replace_acs_medians(age, year = 2024, geoid = "24510", sample_size = sample_size)

  expect_equal(out$estimate[out$variable == "B01002_001"], 5)
})

test_that("B25031 bedroom medians use the matching B25068 bedroom group", {
  rent_titles <- c(
    "Less than $300", "$300 to $499", "$500 to $749", "$750 to $999",
    "$1,000 to $1,499", "$1,500 or more"
  )
  mk <- function(lines, counts) {
    data.frame(
      NAME = "a", variable = sprintf("B25068_%03d", lines), estimate = counts,
      moe = 1, column_title = rent_titles,
      simple_table_title = "Bedrooms by Gross Rent"
    )
  }
  data <- rbind(
    mk(4:9, c(0, 1000, 3000, 0, 0, 0)),
    mk(13:18, c(0, 0, 0, 1000, 3000, 0)),
    data.frame(
      NAME = "a", variable = c("B25031_002", "B25031_003", "B25031_005"),
      estimate = -1, moe = NA_real_, column_title = "x",
      simple_table_title = "Median Gross Rent by Bedrooms"
    )
  )

  out <- replace_acs_medians(data, year = 2024, geoid = "24510", sample_size = sample_size)
  get <- function(v) out[out$variable == v, ]

  expect_equal(get("B25031_002")$estimate, round(500 + 1000 / 3000 * 250, 2))
  expect_equal(get("B25031_003")$estimate, round(1000 + 1000 / 3000 * 500, 2))
  expect_equal(get("B25031_002")$estimate_method, "bin_interpolation")
  expect_equal(get("B25031_005")$estimate_method, "weighted_mean")
})

test_that("acs_median_specs lists median variables with bin tables", {
  specs <- acs_median_specs()

  expect_named(specs, c("median_var", "bin_table", "ids"))
  expect_true("B19013_001" %in% specs$median_var)
})

test_that("replace_acs_medians warns without a sample size", {
  expect_warning(
    out <- replace_acs_medians(interp, year = 2024),
    "get_acs_sample_size"
  )
  expect_equal(out$estimate[out$variable == "B19013_001" & out$NAME == "a"], 12500)
  expect_true(is.na(out$moe[out$variable == "B19013_001" & out$NAME == "a"]))
})

test_that("replace_acs_medians labels medians whose MOE is open-ended", {
  data <- data.frame(
    NAME = "a",
    variable = c("B19013_001", sprintf("B19001_%03d", 2:5)),
    estimate = c(NA, 1, 1, 50, 48),
    moe = NA_real_,
    column_title = c(
      "Median", "Less than $10,000", "$10,000 to $14,999",
      "$15,000 to $19,999", "$20,000 or more"
    )
  )

  out <- replace_acs_medians(data, sampling_percentage = 5)

  expect_equal(out$estimate[1], 19800)
  expect_true(is.na(out$moe[1]))
  expect_equal(out$estimate_method[1], "open_ended_moe")
})

stacked_years <- function() {
  titles <- c("Median", "Less than $10,000", "$10,000 to $14,999", "$15,000 to $19,999")

  data.frame(
    NAME = "a",
    year = rep(c(2017, 2022), each = 4),
    variable = rep(c("B19013_001", sprintf("B19001_%03d", 2:4)), 2),
    estimate = c(NA, 100, 0, 0, NA, 0, 0, 100),
    moe = NA_real_,
    column_title = rep(titles, 2)
  )
}

test_that("replace_acs_medians keeps stacked years apart", {
  sample_size <- data.frame(
    geoid = "24510",
    year = c(2017, 2022),
    pct_interviews = c(6, 5)
  )

  out <- replace_acs_medians(
    stacked_years(),
    geoid = "24510",
    sample_size = sample_size
  )
  med <- out[out$variable == "B19013_001", ]

  expect_equal(med$estimate[med$year == 2017], 5000)
  expect_equal(med$estimate[med$year == 2022], 17500)
  expect_equal(med$estimate_method, rep("bin_interpolation", 2))
  # Each year uses its own sampling percentage
  expect_false(med$moe[1] == med$moe[2])
})

test_that("replace_acs_medians errors if by can't tell stacked rows apart", {
  data <- stacked_years()
  data$vintage <- data$year
  data$year <- NULL

  expect_error(
    replace_acs_medians(data, sampling_percentage = 5),
    "must identify each row"
  )

  out <- replace_acs_medians(
    data,
    by = c("NAME", "vintage"),
    sampling_percentage = 5
  )
  expect_equal(out$estimate[out$variable == "B19013_001"], c(5000, 17500))
})

test_that("replace_acs_medians uses and keeps the groups of grouped data", {
  data <- stacked_years()
  data$vintage <- data$year
  data$year <- NULL

  out <- replace_acs_medians(
    dplyr::group_by(data, vintage),
    sampling_percentage = 5
  )

  expect_equal(dplyr::group_vars(out), "vintage")
  expect_equal(out$estimate[out$variable == "B19013_001"], c(5000, 17500))
})

test_that("get_acs_sample_size() checks every year before downloading", {
  local_mocked_bindings(
    get_acs = function(...) stop("Should not download."),
    .package = "tidycensus"
  )

  expect_snapshot(error = TRUE, {
    get_acs_sample_size(state = "MD", year = c(2022, 2022.5))
    get_acs_sample_size(state = "MD", year = c(2022, NA))
    get_acs_sample_size(state = "MD", year = "2022")
  })
})
