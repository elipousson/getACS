# Slow, per-group reference implementations used to check the vectorized
# summaries in R/xwalk.R. These follow the definitions directly: one group at a
# time, using tidycensus::moe_sum() for margins of error.

reference_weighted_sum <- function(
  data,
  weight_col = "perc_HOUSING20",
  moe_scale = "weight",
  digits = 2
) {
  groups <- unique(data[c("NAME", "variable")])

  rows <- lapply(seq_len(nrow(groups)), function(i) {
    d <- data[
      data$NAME == groups$NAME[[i]] & data$variable == groups$variable[[i]],
    ]
    weight <- d[[weight_col]]
    weighted <- d$estimate * weight
    has_weight <- !is.na(weight) & weight > 0
    moe <- d$moe
    moe <- switch(
      moe_scale,
      weight = moe * weight,
      sqrt_weight = moe * sqrt(weight),
      none = moe
    )
    moe[!has_weight] <- NA_real_

    estimate <- if (all(is.na(d$estimate))) {
      NA_real_
    } else {
      sum(weighted, na.rm = TRUE)
    }

    moe_sum <- if (all(is.na(moe))) {
      NA_real_
    } else {
      tidycensus::moe_sum(moe, estimate = weighted, na.rm = TRUE)
    }

    data.frame(
      NAME = groups$NAME[[i]],
      variable = groups$variable[[i]],
      estimate = if (is.null(digits)) estimate else round(estimate, digits),
      moe = if (is.null(digits)) moe_sum else round(moe_sum, digits)
    )
  })

  do.call(rbind, rows)
}

reference_weighted_mean <- function(
  data,
  weight_col = "perc_HOUSING20",
  digits = 2
) {
  groups <- unique(data[c("NAME", "variable")])

  rows <- lapply(seq_len(nrow(groups)), function(i) {
    d <- data[
      data$NAME == groups$NAME[[i]] & data$variable == groups$variable[[i]],
    ]
    keep <- !is.na(d$estimate) & !is.na(d[[weight_col]])
    estimate <- if (!any(keep) || sum(d[[weight_col]][keep]) == 0) {
      NA_real_
    } else {
      stats::weighted.mean(d$estimate[keep], d[[weight_col]][keep])
    }

    data.frame(
      NAME = groups$NAME[[i]],
      variable = groups$variable[[i]],
      estimate = if (is.null(digits)) estimate else round(estimate, digits)
    )
  })

  do.call(rbind, rows)
}

# Random tract-level data with zeros, missing values, and zero/missing weights
random_area_data <- function(n_area = 15, n_tract = 6, n_variable = 4, seed = 1) {
  set.seed(seed)
  data <- expand.grid(
    NAME = paste0("area", seq_len(n_area)),
    tract = seq_len(n_tract),
    variable = paste0("v", seq_len(n_variable)),
    stringsAsFactors = FALSE
  )
  n <- nrow(data)
  data$estimate <- sample(c(0, 0, 1:200), n, replace = TRUE)
  data$moe <- sample(c(1:60, NA), n, replace = TRUE)
  data$perc_HOUSING20 <- sample(
    c(0, NA, runif(10), 1, 1),
    n,
    replace = TRUE
  )
  data$estimate[sample(n, 15)] <- NA
  # Some groups with no estimates or no MOEs at all
  data$estimate[data$NAME == "area1" & data$variable == "v1"] <- NA
  data$moe[data$NAME == "area2" & data$variable == "v2"] <- NA
  # Shuffle so groups are not contiguous
  data[sample(n), ]
}
