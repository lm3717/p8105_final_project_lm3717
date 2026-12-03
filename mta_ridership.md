MTA Ridership
================

``` r
library(tidyverse)
```

## Daily ridership counts data

A broad dataset showing daily bus and subway ridership across both
years. Subway ridership is consistently higher than bus ridership.

- Cleaning names
- Cutting it down to only bus and subway modes of transportation
- Filtering to January through November 15th 2025 and 2026

``` r
citywide_df = 
  read_csv("data/MTA_Daily_Ridership_and_Traffic.csv") |>
  janitor::clean_names() |>
  mutate(
    date  = mdy(date),
    count = parse_number(as.character(count))
  ) |>
  filter(
    mode %in% c("Bus", "Subway"),
    year(date) %in% c(2025, 2026),
    format(date, "%m-%d") <= "11-15"
  )
```

    ## Rows: 18547 Columns: 3
    ## ── Column specification ────────────────────────────────────────────────────────
    ## Delimiter: ","
    ## chr (2): Date, Mode
    ## num (1): Count
    ## 
    ## ℹ Use `spec()` to retrieve the full column specification for this data.
    ## ℹ Specify the column types or set `show_col_types = FALSE` to quiet this message.

``` r
citywide_df |>
  ggplot(aes(x = date, y = count / 1000000, color = mode)) +
  geom_line() +
  facet_wrap(~ year(date), ncol = 1, scales = "free_x") +
  labs(x = "Date", y = "Daily ridership (millions)", color = "Mode")
```

![](mta_ridership_files/figure-gfm/unnamed-chunk-3-1.png)<!-- -->

## Subway ridership by borough data

A larger dataset delving deeper into subway usage. Hourly ridership is
summed into daily totals for each borough, then averaged by month so
2025 and 2026 can be compared side by side.

- Pulled from NY Open Data using a URL
- Adding hourly ridership into daily totals by borough
- Filtering to January through November 15th 2025 and 2026

``` r
url_mta = paste0(
  "https://data.ny.gov/resource/5wq4-mkjj.csv?",
  "$select=date_trunc_ymd(transit_timestamp) AS date, borough, sum(ridership) AS ridership",
  "&$where=(transit_timestamp between '2025-01-01T00:00:00' and '2025-11-15T23:59:59')",
  " or (transit_timestamp between '2026-01-01T00:00:00' and '2026-11-15T23:59:59')",
  "&$group=date, borough",
  "&$order=date, borough",
  "&$limit=50000"
) |>
  URLencode()

subway_boro_df = read_csv(url_mta)
```

    ## Rows: 3190 Columns: 3
    ## ── Column specification ────────────────────────────────────────────────────────
    ## Delimiter: ","
    ## chr  (1): borough
    ## dbl  (1): ridership
    ## dttm (1): date
    ## 
    ## ℹ Use `spec()` to retrieve the full column specification for this data.
    ## ℹ Specify the column types or set `show_col_types = FALSE` to quiet this message.

``` r
subway_boro_df |>
  mutate(
    year  = factor(year(date)),
    month = month(date, label = TRUE)
  ) |>
  group_by(borough, year, month) |>
  summarize(ridership = mean(ridership), .groups = "drop") |>
  ggplot(aes(x = month, y = ridership / 1000, color = year, group = year)) +
  geom_line() +
  facet_wrap(~ borough, scales = "free_y", ncol = 2) +
  labs(x = "Month", y = "Average daily ridership (thousands)", color = "Year") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
```

![](mta_ridership_files/figure-gfm/unnamed-chunk-5-1.png)<!-- -->
