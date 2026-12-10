# Synthetic geometry for offline xwalk tests
square <- function(x0, y0 = 0, size = 2) {
  sf::st_polygon(list(rbind(
    c(x0, y0),
    c(x0 + size, y0),
    c(x0 + size, y0 + size),
    c(x0, y0 + size),
    c(x0, y0)
  )))
}

make_areas <- function(x0, nm = c("a", "b")) {
  sf::st_sf(
    NAME = nm,
    geometry = sf::st_sfc(lapply(x0, square), crs = 2804)
  )
}

make_blocks <- function() {
  sf::st_sf(
    GEOID = "24510000100",
    TRACTCE20 = "000100",
    HOUSING20 = c(10, 20, 30, 40),
    geometry = sf::st_sfc(
      lapply(c(0, 1, 2, 3), \(x) square(x, size = 1)),
      crs = 2804
    )
  )
}
