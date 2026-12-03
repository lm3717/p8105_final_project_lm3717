Unemployment
================
Yiman Rui
2026-12-01

``` r
library(tidyverse)
library(lubridate)
```

``` r
unemployment_df =
  read_tsv(
    "data/unemployment.csv",
    locale = locale(encoding = "UTF-16LE"),
    col_types = cols(.default = col_character())
  ) |>
  janitor::clean_names() |>
  mutate(
    year = as.integer(year),
    month_num = match(month, month.name),
    date = make_date(year, month_num, 1),
    across(
      c(employed, unemployed, labor_force,
        unemployment_rate),
      parse_number
    ),
    administration = if_else(
      year >= 2026,
      "Mamdani", "Pre-Mamdani"
    ),
    month = factor(month, levels = month.name)
  ) |>
  select(-area_name, -adjusted) |>
  arrange(date)

unemployment_df
```

    ## # A tibble: 21 × 9
    ##     year month     employed unemployed labor_force unemployment_rate month_num
    ##    <int> <fct>        <dbl>      <dbl>       <dbl>             <dbl>     <int>
    ##  1  2025 January    4148000     209800     4357800               4.8         1
    ##  2  2025 February   4192200     204800     4397000               4.7         2
    ##  3  2025 March      4198000     206900     4404900               4.7         3
    ##  4  2025 April      4181400     203400     4384800               4.6         4
    ##  5  2025 May        4138100     203200     4341300               4.7         5
    ##  6  2025 June       4154200     226100     4380300               5.2         6
    ##  7  2025 July       4155900     261500     4417400               5.9         7
    ##  8  2025 August     4161100     266500     4427600               6           8
    ##  9  2025 September  4152900     260800     4413700               5.9         9
    ## 10  2025 November   4190900     250600     4441500               5.6        11
    ## # ℹ 11 more rows
    ## # ℹ 2 more variables: date <date>, administration <chr>
