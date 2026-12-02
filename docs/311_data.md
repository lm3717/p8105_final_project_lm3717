311
================
2026-11-19

Importing the Necessary Libraries

``` r
library(tidyverse)

url_311 = paste0(
  "https://data.cityofnewyork.us/resource/erm2-nwe9.csv",
  "?$where=created_date%20between%20",
  "'2025-01-01T00:00:00'%20and%20",
  "'2026-12-31T23:59:59'",
  "&$limit=1000"
)

complaints_df = read_csv(url_311)
```

    ## Rows: 1000 Columns: 44
    ## ── Column specification ───────────────────────────────────────────────────────────────────
    ## Delimiter: ","
    ## chr  (33): agency, agency_name, complaint_type, descriptor, descriptor_2, lo...
    ## dbl   (7): unique_key, incident_zip, bbl, x_coordinate_state_plane, y_coordi...
    ## lgl   (1): due_date
    ## dttm  (3): created_date, closed_date, resolution_action_updated_date
    ## 
    ## ℹ Use `spec()` to retrieve the full column specification for this data.
    ## ℹ Specify the column types or set `show_col_types = FALSE` to quiet this message.

``` r
glimpse(complaints_df)
```

    ## Rows: 1,000
    ## Columns: 44
    ## $ unique_key                     <dbl> 71300594, 71295943, 71293674, 71293673,…
    ## $ created_date                   <dttm> 2026-11-30 02:12:45, 2026-11-30 02:11:…
    ## $ closed_date                    <dttm> 2026-11-30 02:12:45, 2026-11-30 02:11:…
    ## $ agency                         <chr> "DOT", "DOT", "DOT", "DOT", "DOT", "DOT…
    ## $ agency_name                    <chr> "Department of Transportation", "Depart…
    ## $ complaint_type                 <chr> "Street Condition", "Street Condition",…
    ## $ descriptor                     <chr> "Pothole", "Pothole", "Pothole", "Potho…
    ## $ descriptor_2                   <chr> NA, NA, NA, NA, NA, NA, NA, NA, NA, NA,…
    ## $ location_type                  <chr> NA, NA, NA, NA, NA, NA, NA, NA, NA, NA,…
    ## $ incident_zip                   <dbl> 11422, 11385, 11385, 11417, 11417, 1141…
    ## $ incident_address               <chr> "133 AVENUE", "MYRTLE AVENUE", "MYRTLE …
    ## $ street_name                    <chr> "133 AVENUE", "MYRTLE AVENUE", "MYRTLE …
    ## $ cross_street_1                 <chr> "233 STREET", "FOREST PARK DRIVE", "FOR…
    ## $ cross_street_2                 <chr> "234 STREET", "WOODHAVEN BOULEVARD", "W…
    ## $ intersection_street_1          <chr> NA, NA, NA, NA, NA, NA, NA, NA, "ROCKAW…
    ## $ intersection_street_2          <chr> NA, NA, NA, NA, NA, NA, NA, NA, "106 ST…
    ## $ address_type                   <chr> "BLOCKFACE", "BLOCKFACE", "BLOCKFACE", …
    ## $ city                           <chr> "QUEENS", "QUEENS", "QUEENS", "QUEENS",…
    ## $ landmark                       <chr> NA, NA, NA, NA, NA, NA, NA, NA, NA, NA,…
    ## $ facility_type                  <chr> "N/A", "N/A", "N/A", "N/A", "N/A", "N/A…
    ## $ status                         <chr> "Closed", "Closed", "Open", "Open", "Cl…
    ## $ due_date                       <lgl> NA, NA, NA, NA, NA, NA, NA, NA, NA, NA,…
    ## $ resolution_description         <chr> "The Department of Transportation deter…
    ## $ resolution_action_updated_date <dttm> 2026-11-30 02:12:45, 2026-11-30 02:11:…
    ## $ community_board                <chr> "13 QUEENS", "06 QUEENS", "06 QUEENS", …
    ## $ council_district               <chr> NA, NA, NA, NA, NA, NA, NA, NA, "28", N…
    ## $ police_precinct                <chr> "Unspecified", "Precinct 104", "Precinc…
    ## $ bbl                            <dbl> NA, NA, NA, NA, NA, NA, NA, NA, NA, NA,…
    ## $ borough                        <chr> "QUEENS", "QUEENS", "QUEENS", "QUEENS",…
    ## $ x_coordinate_state_plane       <dbl> NA, NA, NA, NA, NA, NA, NA, NA, 1030481…
    ## $ y_coordinate_state_plane       <dbl> NA, NA, NA, NA, NA, NA, NA, NA, 186573,…
    ## $ open_data_channel_type         <chr> "UNKNOWN", "UNKNOWN", "UNKNOWN", "UNKNO…
    ## $ park_facility_name             <chr> "Unspecified", "Unspecified", "Unspecif…
    ## $ park_borough                   <chr> "QUEENS", "QUEENS", "QUEENS", "QUEENS",…
    ## $ vehicle_type                   <chr> NA, NA, NA, NA, NA, NA, NA, NA, NA, NA,…
    ## $ taxi_company_borough           <chr> NA, NA, NA, NA, NA, NA, NA, NA, NA, NA,…
    ## $ taxi_pick_up_location          <chr> NA, NA, NA, NA, NA, NA, NA, NA, NA, NA,…
    ## $ bridge_highway_name            <chr> NA, NA, NA, NA, NA, NA, NA, NA, NA, NA,…
    ## $ bridge_highway_direction       <chr> NA, NA, NA, NA, NA, NA, NA, NA, NA, NA,…
    ## $ road_ramp                      <chr> NA, NA, NA, NA, NA, NA, NA, NA, NA, NA,…
    ## $ bridge_highway_segment         <chr> NA, NA, NA, NA, NA, NA, NA, NA, NA, NA,…
    ## $ latitude                       <dbl> NA, NA, NA, NA, NA, NA, NA, NA, 40.6786…
    ## $ longitude                      <dbl> NA, NA, NA, NA, NA, NA, NA, NA, -73.833…
    ## $ location                       <chr> NA, NA, NA, NA, NA, NA, NA, NA, "POINT …

We will just use some relevant categories related to quality of life

``` r
quality_of_life_df = complaints_df |>
  filter(
    complaint_type %in% c(
      "Noise - Residential",
      "Noise - Street/Sidewalk",
      "Noise - Vehicle",
      "Noise",
      "Lead",
      "Indoor Air Quality",
      "Air Quality",
      "Water Maintenance",
      "Dirty Condition",
      "Rodent",
      "Illegal Dumping",
      "Street Condition",
      "Sidewalk Condition"
    )
  )

nrow(quality_of_life_df)
```

    ## [1] 440

Now to get monthly summaries

``` r
library(httr2)

get_311_data = function(start_date = "2025-01-01",
                        end_date = "2026-11-25") {

  complaint_types = c(
    "Noise - Residential",
    "Noise - Street/Sidewalk",
    "Noise - Vehicle",
    "Noise",
    "Lead",
    "Indoor Air Quality",
    "Air Quality",
    "Water Maintenance",
    "Dirty Condition",
    "Rodent",
    "Illegal Dumping",
    "Street Condition",
    "Sidewalk Condition"
  )

  types_sql = paste0(
    "'", complaint_types, "'",
    collapse = ", "
  )

  request("https://data.cityofnewyork.us/resource/erm2-nwe9.json") |>
    req_url_query(
      `$select` = paste(
        "date_trunc_ym(created_date) AS month,",
        "borough, complaint_type, count(*) AS n"
      ),
      `$where` = paste0(
        "created_date >= '", start_date, "'",
        " AND created_date < '", end_date, "'",
        " AND complaint_type IN (", types_sql, ")"
      ),
      `$group` = "month, borough, complaint_type",
      `$order` = "month, borough, complaint_type",
      `$limit` = 50000
    ) |>
    req_perform() |>
    resp_body_json(simplifyVector = TRUE) |>
    as_tibble() |>
    mutate(
      month = as.Date(month),
      n = as.integer(n)
    )
}
```

``` r
quality_of_life_summary = get_311_data() 

quality_of_life_clean = quality_of_life_summary |>
  filter(borough != "Unspecified")

glimpse(quality_of_life_clean)
```

    ## Rows: 1,494
    ## Columns: 4
    ## $ month          <date> 2025-01-01, 2025-01-01, 2025-01-01, 2025-01-01, 2025-0…
    ## $ borough        <chr> "BRONX", "BRONX", "BRONX", "BRONX", "BRONX", "BRONX", "…
    ## $ complaint_type <chr> "Air Quality", "Dirty Condition", "Illegal Dumping", "I…
    ## $ n              <int> 38, 639, 476, 127, 102, 368, 52688, 464, 240, 351, 177,…

This data contains 6(?) boroughs, 13 complaint types, and 1946533 total
complaints. 560 unspecified boroughs were removed.

# A tibble: 6 × 2

borough total_complaints <chr> <int> 1 BROOKLYN 533146 2 BRONX 507389 3
QUEENS 435433 4 MANHATTAN 400036 5 STATEN ISLAND 69969 6 Unspecified 560

Saving this CSV to github

``` r
dir.create("data", showWarnings = FALSE)

write_csv(
  quality_of_life_clean,
  "data/nyc_311_quality_of_life_2025_2026.csv"
)
```
