# multiplication works

    Code
      edu_collapse_data
    Output
      # A tibble: 5 x 26
        NAME      label variable estimate   moe perc_estimate perc_moe GEOID column_id
        <chr>     <fct> <list>      <dbl> <dbl>         <dbl>    <dbl> <lis> <list>   
      1 Baltimor~ Total <chr>      401549  100           1       NA    <chr> <chr [1]>
      2 Baltimor~ 5th ~ <chr>        1564  385.          0       NA    <chr> <chr [5]>
      3 Baltimor~ 6th ~ <chr>        6701  816.          0.02    NA    <chr> <chr [3]>
      4 Baltimor~ 9th ~ <chr>       23783 1475.          0.06    NA    <chr> <chr [3]>
      5 Baltimor~ Other <chr>      369501 5276.          0.92     0.01 <chr> <chr>    
      # i 17 more variables: table_id <list>, geography <list>, county <list>,
      #   state <list>, table_title <list>, simple_table_title <list>,
      #   subject_area <list>, universe <list>, denominator_column_id <list>,
      #   topics <list>, line_number <list>, column_title <list>, indent <list>,
      #   parent_column_id <list>, denominator_estimate <list>,
      #   denominator_moe <list>, denominator_column_title <list>

