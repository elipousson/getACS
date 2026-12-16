# multiplication works

    Code
      edu_collapse_data
    Output
      # A tibble: 5 x 26
        NAME      geography label variable estimate   moe perc_estimate perc_moe GEOID
        <chr>     <chr>     <fct> <list>      <dbl> <dbl>         <dbl>    <dbl> <lis>
      1 Baltimor~ county    Total <chr>      401549  100           1       NA    <chr>
      2 Baltimor~ county    5th ~ <chr>        1564  385.          0       NA    <chr>
      3 Baltimor~ county    6th ~ <chr>        6701  816.          0.02    NA    <chr>
      4 Baltimor~ county    9th ~ <chr>       23783 1475.          0.06    NA    <chr>
      5 Baltimor~ county    Other <chr>      369501 5276.          0.92     0.01 <chr>
      # i 17 more variables: column_id <list>, table_id <list>, county <list>,
      #   state <list>, table_title <list>, simple_table_title <list>,
      #   subject_area <list>, universe <list>, denominator_column_id <list>,
      #   topics <list>, line_number <list>, column_title <list>, indent <list>,
      #   parent_column_id <list>, denominator_estimate <list>,
      #   denominator_moe <list>, denominator_column_title <list>

