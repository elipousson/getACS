# Regenerate the fixtures used by `test-xwalk.R`. Needs network access and a
# Census API key. Run from the package root:
#   Rscript tests/testthat/fixtures/make-xwalk-fixtures.R
# Then review the snapshot change in `tests/testthat/_snaps/xwalk.md`.
devtools::load_all(quiet = TRUE)

block_xwalk <- make_block_xwalk(state = "MD", county = "Kent County")

acs_data <- get_acs_tables(
  geography = "tract",
  state = "MD",
  county = "Kent County",
  table = "B02001",
  year = 2022
)

saveRDS(block_xwalk, "tests/testthat/fixtures/xwalk-block_xwalk.rds", compress = "xz")
saveRDS(acs_data, "tests/testthat/fixtures/xwalk-acs_data.rds", compress = "xz")
