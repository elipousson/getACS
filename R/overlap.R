#' Dissolve features that share a name into a single feature
#'
#' Some layers repeat the same feature several times with identical geometry.
#' Features with the same name are treated as one area so duplicates are never
#' counted as overlapping each other.
#'
#' @param area A sf object.
#' @param name_col Name of the column identifying each area.
#' @returns A sf object with one row per unique `name_col` value and no other
#'   attributes.
#' @noRd
dissolve_area_by_name <- function(area, name_col = "NAME") {
  area <- sf::st_make_valid(area)
  geometry <- sf::st_geometry(area)
  area_names <- as.character(area[[name_col]])
  idx <- split(
    seq_along(area_names),
    factor(area_names, levels = unique(area_names))
  )

  geometry <- lapply(idx, function(i) {
    if (length(i) == 1) {
      return(geometry[i])
    }
    sf::st_union(geometry[i])
  })

  out <- sf::st_sf(
    set_names(list(names(idx)), name_col),
    geometry = do.call(c, unname(geometry)),
    crs = sf::st_crs(area)
  )

  sf::st_make_valid(out)
}

#' Measure overlap between the features of a single geography
#'
#' Features with the same name are dissolved first (see
#' `dissolve_area_by_name()`). The remaining features are intersected and the
#' share of the total area covered by more than one feature is reported. The
#' share is not rounded so it can be compared to a tolerance.
#'
#' @inheritParams dissolve_area_by_name
#' @returns A list with `n_features`, `n_names`, `overlap_share`,
#'   `overlap_area`, `max_overlaps`, and `largest_overlap`: the names of the
#'   areas in the largest single overlapping piece (`NULL` if none).
#' @noRd
measure_area_overlap <- function(area, name_col = "NAME") {
  n_features <- nrow(area)
  area <- dissolve_area_by_name(area, name_col = name_col)

  if (nrow(area) < 2) {
    return(
      list(
        n_features = n_features,
        n_names = nrow(area),
        overlap_share = 0,
        overlap_area = 0,
        max_overlaps = 1L,
        largest_overlap = NULL
      )
    )
  }

  pieces <- suppressWarnings(sf::st_intersection(area[name_col]))

  piece_area <- as.numeric(sf::st_area(pieces))
  is_overlap <- pieces[["n.overlaps"]] > 1

  largest_overlap <- NULL

  if (any(is_overlap)) {
    largest <- which(is_overlap)[which.max(piece_area[is_overlap])]
    largest_overlap <- area[[name_col]][pieces[["origins"]][[largest]]]
  }

  list(
    n_features = n_features,
    n_names = nrow(area),
    overlap_share = sum(piece_area[is_overlap]) / sum(piece_area),
    overlap_area = sum(piece_area[is_overlap]),
    max_overlaps = max(pieces[["n.overlaps"]]),
    largest_overlap = largest_overlap
  )
}

#' Check that the features of an area do not overlap more than slivers
#'
#' [make_area_xwalk()] assigns each block to a single area, so overlapping
#' areas silently understate every area involved.
#'
#' @inheritParams measure_area_overlap
#' @param overlap One of "error", "warn", "ignore", or "all". "all" measures
#'   overlap without an error or a warning.
#' @param overlap_tolerance Share of the total area (0 to 1) that may be covered
#'   by more than one area before `overlap` applies. Smaller overlaps are
#'   treated as boundary slivers.
#' @returns Invisibly, the result of `measure_area_overlap()`.
#' @noRd
check_area_overlap <- function(
  area,
  name_col = "NAME",
  overlap = c("error", "warn", "ignore", "all"),
  overlap_tolerance = 0.001,
  call = caller_env()
) {
  overlap <- arg_match(overlap, error_call = call)
  check_number_decimal(overlap_tolerance, min = 0, max = 1, call = call)

  if (overlap == "ignore") {
    return(invisible(NULL))
  }

  result <- measure_area_overlap(area, name_col = name_col)

  if (overlap == "all" || result[["overlap_share"]] <= overlap_tolerance) {
    return(invisible(result))
  }

  msg <- c(
    "{.arg area} has overlapping features.",
    "x" = "{signif(result$overlap_share * 100, 2)}% of the total area is
      covered by more than one feature (tolerance:
      {signif(overlap_tolerance * 100, 2)}%).",
    "i" = "Largest overlap: {.val {result$largest_overlap}}.",
    "i" = "Each block (or part of a block) is assigned to the first area
      containing it, so the estimates for later overlapping areas will be too
      low.",
    "i" = "Fix the geometry, set {.arg overlap_tolerance} higher, use
      {.code overlap = \"ignore\"} to proceed, or use
      {.code overlap = \"all\"} to count shared blocks in every area."
  )

  if (overlap == "error") {
    cli_abort(msg, call = call)
  }

  cli::cli_warn(msg, call = call)

  invisible(result)
}
