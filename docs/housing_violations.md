housing_violations
================
2026-11-15

Importing the Necessary Libraries

``` r
library(tidyverse)
#Data from Jan 1st-Nov 15th 2026
housing_data_2026 = 
  read_csv(
    "data/Housing_Maintenance_code_Violations_2026.csv",
    na = c("NA", ".", ""),
    show_col_types = FALSE
  ) |> 
  janitor::clean_names() 

#Data from Jan 1st-Nov 15th 2025
housing_data_2025 = 
  read_csv(
    "data/Housing_Maintenance_Code_Violations_2025.csv",
    na = c("NA", ".", ""),
    show_col_types = FALSE
  ) |> 
  janitor::clean_names() 
```

Starting with some simple analysis, we can take a look at the raw number
of violations per day in 2025 compared to 2026. We count a violation as
the day its inspected, and we can confirm that there are 0 data entries
with missing inspection dates. Additionally there are 0 missing approved
dates, so all inspections in this dataset are followed by an approval.

``` r
violation_count = 
  bind_rows(housing_data_2025, housing_data_2026) |> 
  mutate(
    inspection_date = mdy(inspection_date),
    inspection_year = year(inspection_date),
    inspection_month = month(inspection_date),
    inspection_day = day(inspection_date)
  ) |> 
  filter(!is.na(inspection_date)) |> 
  group_by(inspection_year, inspection_month, inspection_day) |> 
  summarize(
    daily_count = n(),
    .groups = "drop"
  )
```

Now we can plot the difference between years per day.

``` r
violation_count |> 
  group_by(inspection_month, inspection_year) |> 
  summarize(
    monthly_count = sum(daily_count),
    .groups = "drop"
  ) |> 
  mutate(
    inspection_month = month(inspection_month, label = TRUE, abbr = TRUE),
    inspection_year = factor(inspection_year)
  ) |> 
  ggplot(aes(x = inspection_month, y = monthly_count, fill = inspection_year)) +
  geom_col(position = "dodge") +
  labs(
    title = "Monthly Housing Violations: 2025 vs. 2026",
    x = "Month",
    y = "Total Violations",
    fill = "Year"
  ) +
  theme_minimal()
```

![](housing_violations_files/figure-gfm/unnamed-chunk-3-1.png)<!-- -->

As we can see in this initial plot, the average monthly number of
violations between 2025 and 2026 is similar, with both peaking in
May/June and relatively consistent numbers for the other months. Note,
November monthly count for both years is low because we only counted
half of the month. Since it seems like the most change happens during
the late spring and early summer months, we can zoom in on the daily
count distribution for those months.

``` r
violation_count |> 
  filter(inspection_month %in% c(5,6)) |> 
  mutate(
    calendar_date = make_date(2000, inspection_month, inspection_day),
    inspection_year = factor(inspection_year)
  ) |> 
  ggplot(aes(x = calendar_date, y = daily_count, fill = inspection_year)) +
  geom_col(position = "dodge") +
  labs(
    title = "Monthly Housing Violations: 2025 vs. 2026",
    x = "Day",
    y = "Daily Violations",
    fill = "Year"
  ) +
  theme_minimal()
```

![](housing_violations_files/figure-gfm/unnamed-chunk-4-1.png)<!-- -->

Looking at the plot above, we can see peaks for 2025 between June 4th
and June 13th, and for 2026, the peak is between May 1st to May 9th.
After conducting some literature review and web surfing, I was able to
find that that the NYC heat season runs through May 31st, so when the
season comes to an end, the Housing Preservation and Development
violation records often close out backlogged spring inspections, which
would explain some of the increase during those periods. Ignoring those
two peaks, the violation counts are remarkably similar between the two
years, with 2026 having slightly increased numbers during this period.
From this plot alone, there is insufficient evidence that Mandani’s
changes to rent stabilization and housing increased or decreased the
number of housing violations in NYC as a whole.

Instead of looking at NYC as a whole, we can break down the violations
between different boroughs, given that Mandani’s policies had a variety
of impact on different areas. To do this, we re-create our violation
count dataset, but include a grouping by borough.

``` r
violation_count_borough = 
  bind_rows(housing_data_2025, housing_data_2026) |> 
  mutate(
    inspection_date = mdy(inspection_date),
    inspection_year = year(inspection_date),
    inspection_month = month(inspection_date),
    inspection_day = day(inspection_date)
  ) |> 
  filter(!is.na(inspection_date), !is.na(borough)) |> 
  group_by(inspection_year, inspection_month, inspection_day, borough) |> 
  summarize(
    daily_count = n(),
    .groups = "drop"
  )

violation_count_borough |> 
  group_by(inspection_month, inspection_year, borough) |> 
  summarize(
    monthly_count = sum(daily_count),
    .groups = "drop"
  ) |> 
  mutate(
    inspection_month = month(inspection_month, label = TRUE, abbr = TRUE),
    inspection_year = factor(inspection_year)
  ) |> 
  ggplot(aes(x = inspection_month, y = monthly_count, fill = inspection_year)) +
  geom_col(position = "dodge") +
  facet_wrap(~ borough, ncol = 2) +
  labs(
    title = "Monthly Housing Violations: 2025 vs. 2026",
    x = "Month",
    y = "Total Violations",
    fill = "Year"
  ) +
  theme_minimal()
```

![](housing_violations_files/figure-gfm/unnamed-chunk-5-1.png)<!-- -->

We can also show in a table the different total counts per borough per
year.

``` r
violation_count_borough |> 
  group_by(inspection_year, borough) |> 
  summarize(
    yearly_count = sum(daily_count),
    .groups = "drop"
  ) |> 
  pivot_wider(
    names_from = inspection_year,
    values_from = yearly_count,
    names_prefix = "years_"
  ) |> 
  mutate(
    change = (years_2026 - years_2025) / years_2026
  ) |> 
  knitr::kable(digits = 3)
```

| borough       | years_2025 | years_2026 | change |
|:--------------|-----------:|-----------:|-------:|
| BRONX         |     275993 |     274668 | -0.005 |
| BROOKLYN      |     244683 |     257026 |  0.048 |
| MANHATTAN     |     124950 |     135376 |  0.077 |
| QUEENS        |      93418 |      95855 |  0.025 |
| STATEN ISLAND |      13777 |      15866 |  0.132 |

From the table, we can see that most of the boroughs, when measuring by
total violations counted yearly, are minimally impacted between last
year and when Mamdani took office. You could argue that the Mamdani’s
era has increased the number of violations, but believe that the
potential variance and confounders that are related to housing
violations, given the magnitude of change, does not allow us to make
concrete associations.
