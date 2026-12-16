# check_block_geometry() repairs only invalid blocks or warns

    Code
      unrepaired <- check_block_geometry(blocks, make_valid = FALSE)
    Condition
      Warning:
      `block_xwalk` has 1 invalid block geometry.
      i Their weights can be too low or too high. Set `make_valid = TRUE` or repair them with `sf::st_make_valid()` first.

