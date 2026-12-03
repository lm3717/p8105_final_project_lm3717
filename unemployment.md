Unemployment
================
Yiman Rui
2026-12-01

``` r
library(tidyverse)
```

    ## Warning: package 'tibble' was built under R version 4.5.2

    ## Warning: package 'dplyr' was built under R version 4.5.2

    ## ── Attaching core tidyverse packages ──────────────────────── tidyverse 2.0.0 ──
    ## ✔ dplyr     1.2.1     ✔ readr     2.1.5
    ## ✔ forcats   1.0.1     ✔ stringr   1.6.0
    ## ✔ ggplot2   4.0.0     ✔ tibble    3.3.1
    ## ✔ lubridate 1.9.4     ✔ tidyr     1.3.1
    ## ✔ purrr     1.1.0     
    ## ── Conflicts ────────────────────────────────────────── tidyverse_conflicts() ──
    ## ✖ dplyr::filter() masks stats::filter()
    ## ✖ dplyr::lag()    masks stats::lag()
    ## ℹ Use the conflicted package (<http://conflicted.r-lib.org/>) to force all conflicts to become errors

``` r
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

Compare df

``` r
unemployment_compare_df =
  unemployment_df |>
  filter(month_num <= 9)
```

EDA

``` r
unemployment_df |>
  complete(date = seq(
    min(date), max(date), by = "month"
  )) |>
  ggplot(aes(x = date, y = unemployment_rate)) +
  geom_line(color = "steelblue", linewidth = 0.8) +
  geom_point(color = "steelblue", size = 2) +
  geom_vline(
    xintercept = as.Date("2026-01-01"),
    linetype = "dashed",
    color = "firebrick"
  ) +
  scale_x_date(
    date_breaks = "2 months",
    date_labels = "%b %Y"
  ) +
  labs(
    title = "Monthly Unemployment Rate in NYC",
    subtitle = "Dashed line indicates the start of Mamdani's administration",
    x = "Date",
    y = "Unemployment rate (%)",
    caption = "Data are not seasonally adjusted"
  ) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1)
  )
```

    ## Warning: Removed 1 row containing missing values or values outside the scale range
    ## (`geom_point()`).

![](unemployment_files/figure-gfm/unnamed-chunk-4-1.png)<!-- -->

Monthly Unemployment

``` r
unemployment_df |>
  ggplot(
    aes(
      x = month,
      y = unemployment_rate,
      color = factor(year),
      group = year
    )
  ) +
  geom_line(linewidth = 1) +
  geom_point(size = 2.5) +
  scale_color_manual(
    values = c("2025" = "gray50",
               "2026" = "steelblue")
  ) +
  labs(
    title = "Comparison of Monthly Unemployment Rates",
    subtitle = "NYC unemployment before and during Mamdani's administration",
    x = "Month",
    y = "Unemployment rate (%)",
    color = "Year"
  ) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1)
  )
```

![](unemployment_files/figure-gfm/unnamed-chunk-5-1.png)<!-- -->
Compared with 2025, unemployment rates were higher during the first five
months of 2026. However, unemployment rates were lower from July through
September 2026, suggesting that labor market conditions improved
relative to the previous year during the summer months.The results
indicate a mixed pattern rather than a consistent reduction in
unemployment throughout Mamdani’s administration.

Year over year change

``` r
unemployment_change_df =
  unemployment_compare_df |>
  select(year, month, unemployment_rate) |>
  pivot_wider(
    names_from = year,
    values_from = unemployment_rate,
    names_prefix = "year_"
  ) |>
  mutate(
    rate_change = year_2026 - year_2025,
    relative_change =
      100 * rate_change / year_2025,
    improvement = case_when(
      rate_change < 0 ~ "Improved",
      rate_change > 0 ~ "Worsened",
      TRUE ~ "No change"
    )
  ) |>
  arrange(month)

unemployment_change_df |>
  knitr::kable(digits = 2)
```

| month     | year_2025 | year_2026 | rate_change | relative_change | improvement |
|:----------|----------:|----------:|------------:|----------------:|:------------|
| January   |       4.8 |       5.5 |         0.7 |           14.58 | Worsened    |
| February  |       4.7 |       6.0 |         1.3 |           27.66 | Worsened    |
| March     |       4.7 |       4.9 |         0.2 |            4.26 | Worsened    |
| April     |       4.6 |       4.8 |         0.2 |            4.35 | Worsened    |
| May       |       4.7 |       4.8 |         0.1 |            2.13 | Worsened    |
| June      |       5.2 |       5.2 |         0.0 |            0.00 | No change   |
| July      |       5.9 |       4.5 |        -1.4 |          -23.73 | Improved    |
| August    |       6.0 |       5.3 |        -0.7 |          -11.67 | Improved    |
| September |       5.9 |       5.2 |        -0.7 |          -11.86 | Improved    |

Visualization of change

``` r
unemployment_change_df |>
  ggplot(
    aes(x = month, y = rate_change,
        fill = improvement)
  ) +
  geom_col() +
  geom_hline(yintercept = 0) +
  scale_fill_manual(
    values = c(
      "Improved" = "steelblue",
      "Worsened" = "indianred",
      "No change" = "gray70"
    )
  ) +
  labs(
    title = "Year-over-Year Change in NYC Unemployment",
    subtitle = "2026 unemployment rate minus 2025 unemployment rate",
    x = "Month",
    y = "Change in unemployment rate (percentage points)",
    fill = "Labor market condition"
  )
```

![](unemployment_files/figure-gfm/unnamed-chunk-7-1.png)<!-- -->

The largest increase in unemployment occurred in February, when the
unemployment rate was 1.3 percentage points higher than in February
2025. In contrast, July showed the greatest improvement, with
unemployment decreasing by 1.4 percentage points relative to July 2025.
August and September also showed reductions of 0.7 percentage points.
