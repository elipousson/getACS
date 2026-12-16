test_that("join_acs_denominator() only flags denominators that are missing", {
  data <- data.frame(
    GEOID = "24510",
    column_id = c("B25003001", "B25003002", "B25003003"),
    column_title = c("Total:", "Owner occupied", "Renter occupied"),
    denominator_column_id = "B25003001",
    estimate = c(100, 40, 60),
    moe = c(5, 4, 4)
  )

  # Complete data (and no indent column): no message
  expect_no_message(out <- join_acs_denominator(data))
  expect_equal(out$denominator_estimate, c(100, 100, 100))

  expect_snapshot(
    out <- join_acs_denominator(data[-1, ])
  )
  expect_true(all(is.na(out$denominator_estimate)))
})
