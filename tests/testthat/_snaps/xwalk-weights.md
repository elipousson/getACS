# use_area_xwalk() weights race-iteration tables by their base universe

    Code
      out <- suppressMessages(use_area_xwalk(race_data, weight_xwalk, name_col = "name",
        perc = FALSE, digits = 2, weight_col = weights, universe_weights = only_population),
      classes = "cliMessage")
    Message
      A race-iteration universe has no weight in `universe_weights`, so the weight is "housing" for a universe about householders or housing units and "population" for others:
      * "Households with a householder who is Black or African American alone"

