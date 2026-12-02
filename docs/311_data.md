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
    ## chr  (32): agency, agency_name, complaint_type, descriptor, descriptor_2, lo...
    ## dbl   (7): unique_key, incident_zip, bbl, x_coordinate_state_plane, y_coordi...
    ## lgl   (2): due_date, taxi_company_borough
    ## dttm  (3): created_date, closed_date, resolution_action_updated_date
    ## 
    ## ℹ Use `spec()` to retrieve the full column specification for this data.
    ## ℹ Specify the column types or set `show_col_types = FALSE` to quiet this message.

``` r
glimpse(complaints_df)
```

    ## Rows: 1,000
    ## Columns: 44
    ## $ unique_key                     <dbl> 71314476, 71304476, 71309836, 71304519,…
    ## $ created_date                   <dttm> 2026-12-01 03:01:01, 2026-12-01 02:06:…
    ## $ closed_date                    <dttm> NA, NA, NA, NA, NA, NA, NA, 2026-12-01…
    ## $ agency                         <chr> "DOT", "NYPD", "NYPD", "NYPD", "NYPD", …
    ## $ agency_name                    <chr> "Department of Transportation", "New Yo…
    ## $ complaint_type                 <chr> "Street Condition", "Noise - Residentia…
    ## $ descriptor                     <chr> "Pothole", "Loud Television", "Blocked …
    ## $ descriptor_2                   <chr> NA, NA, NA, NA, NA, NA, "N/A", NA, NA, …
    ## $ location_type                  <chr> NA, "Residential Building/House", "Stre…
    ## $ incident_zip                   <dbl> 10023, NA, 11214, 10035, 11368, 11201, …
    ## $ incident_address               <chr> NA, NA, "8670 26 AVENUE", "401 EAST 118…
    ## $ street_name                    <chr> NA, NA, "26 AVENUE", "EAST 118 STREET",…
    ## $ cross_street_1                 <chr> NA, NA, "STILLWELL AVENUE", "1 AVENUE",…
    ## $ cross_street_2                 <chr> NA, NA, "BENSON AVENUE", "PLEASANT AVEN…
    ## $ intersection_street_1          <chr> "BROADWAY", NA, "STILLWELL AVENUE", "1 …
    ## $ intersection_street_2          <chr> "WEST 65 STREET", NA, "BENSON AVENUE", …
    ## $ address_type                   <chr> "INTERSECTION", NA, "ADDRESS", "ADDRESS…
    ## $ city                           <chr> "MANHATTAN", NA, "BROOKLYN", "NEW YORK"…
    ## $ landmark                       <chr> NA, NA, "26 AVENUE", "EAST 118 STREET",…
    ## $ facility_type                  <chr> "N/A", NA, NA, NA, NA, NA, NA, NA, NA, …
    ## $ status                         <chr> "Open", "In Progress", "In Progress", "…
    ## $ due_date                       <lgl> NA, NA, NA, NA, NA, NA, NA, NA, NA, NA,…
    ## $ resolution_description         <chr> "The Department of Transportation refer…
    ## $ resolution_action_updated_date <dttm> 2026-12-01 03:01:01, NA, NA, NA, NA, N…
    ## $ community_board                <chr> "07 MANHATTAN", "0 Unspecified", "11 BR…
    ## $ council_district               <chr> "06", NA, "43", "08", "21", "39", "04",…
    ## $ police_precinct                <chr> "Precinct 20", "Unspecified", "Precinct…
    ## $ bbl                            <dbl> NA, NA, 3068690068, 1018060001, 4018900…
    ## $ borough                        <chr> "MANHATTAN", "Unspecified", "BROOKLYN",…
    ## $ x_coordinate_state_plane       <dbl> 989181, 937004, 988072, 1002493, 102169…
    ## $ y_coordinate_state_plane       <dbl> 220914, 172165, 156202, 229716, 209745,…
    ## $ open_data_channel_type         <chr> "UNKNOWN", "MOBILE", "ONLINE", "ONLINE"…
    ## $ park_facility_name             <chr> "Unspecified", "Unspecified", "Unspecif…
    ## $ park_borough                   <chr> "MANHATTAN", "Unspecified", "BROOKLYN",…
    ## $ vehicle_type                   <chr> NA, NA, NA, NA, NA, NA, NA, NA, NA, NA,…
    ## $ taxi_company_borough           <lgl> NA, NA, NA, NA, NA, NA, NA, NA, NA, NA,…
    ## $ taxi_pick_up_location          <chr> NA, NA, NA, NA, NA, NA, NA, NA, NA, NA,…
    ## $ bridge_highway_name            <chr> NA, NA, NA, NA, NA, NA, NA, NA, NA, NA,…
    ## $ bridge_highway_direction       <chr> NA, NA, NA, NA, NA, NA, NA, NA, NA, NA,…
    ## $ road_ramp                      <chr> NA, NA, NA, NA, NA, NA, NA, NA, NA, NA,…
    ## $ bridge_highway_segment         <chr> NA, NA, NA, NA, NA, NA, NA, NA, NA, NA,…
    ## $ latitude                       <dbl> 40.77303, 40.63910, 40.59541, 40.79717,…
    ## $ longitude                      <dbl> -73.98220, -74.17024, -73.98624, -73.93…
    ## $ location                       <chr> "POINT (-73.98219708225 40.773032859233…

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

    ## [1] 446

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
