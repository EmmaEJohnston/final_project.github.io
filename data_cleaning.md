Data Cleaning
================
November 29, 2026

#### Load packages:

``` r
library(tidyverse)
library(tidycensus)
library(lubridate)
library(sf)
library(tigris)
library(patchwork)
library(scales)
```

#### Set global plotting options:

``` r
knitr::opts_chunk$set(  
  collapse = TRUE,   
  fig.width = 10,
  fig.asp = 0.6,       
  out.width = "90%",   
  fig.retina = 2,     
  dpi = 300
  ) 
```

## Data import and processing:

#### Load and process 311 data:

``` r
pigeon_311_df = read_csv("data/contains_'Pigeon'_20261117.csv") |> 
  janitor::clean_names() |> 
  select(
    unique_key, created_date, closed_date, problem_formerly_complaint_type, 
    problem_detail_formerly_descriptor, location_type, incident_zip, latitude, longitude, 
    borough, status, resolution_description, resolution_action_updated_date, location
    ) |> 
  mutate(
    created_date = ymd_hms(created_date),
    created_year = year(created_date),
    created_month = month(created_date, label = TRUE, abbr = TRUE),
    closed_date = ymd_hms(closed_date),
    complaint_type = factor(problem_formerly_complaint_type),
    complaint_descriptor = factor(problem_detail_formerly_descriptor),
    location_type = replace_when(
      location_type, 
      location_type == "1-2 FamilyDwelling" ~ "1-2 Family Dwelling"
      ),
    location_type = replace_when(
      location_type, 
      location_type == "3+ Family Mixed" ~ "3+ Family Mixed Use Building"
      ),
    location_type = replace_when(
      location_type, 
      location_type == "3+ Family Apart" ~ "3+ Family Apartment Building"
      ),
    location_type = replace_when(
      location_type, 
      location_type == "Street Area" ~ "Other"
      ),
    location_type = replace_when(
      location_type, 
      location_type == "School" ~ "Other"
      ),
    location_type = replace_when(
      location_type, 
      location_type == "Residential Building" ~ "Other"
      ),
    location_type = replace_when(
      location_type, 
      location_type == "3+ Family" ~ "Other"
      ),
    location_type = factor(location_type),
    incident_zip = factor(incident_zip),
    borough = factor(str_to_title(borough)),
    length_open = difftime(closed_date, created_date, units = "days")
    ) |> 
  select(-contains("problem")) |> 
  relocate(
    unique_key, created_date, created_year, created_month, closed_date, length_open, status, location, 
    latitude, longitude, incident_zip, borough, location_type, complaint_type, complaint_descriptor, 
    resolution_description, resolution_action_updated_date
    ) 
```

#### Import income data:

``` r
## Intialize API key if necessary. Otherwise, keep line commented out:
## census_api_key("f8e602dfbaa32070e224824940f2b356d38db646", overwrite = TRUE, install = TRUE)

## Pull data from 2024:
income_df =
  get_acs(
    geography = "tract",
    variable  = "B19013_001",
    state     = "NY",
    county    = c("Bronx", "Kings", "New York", "Queens", "Richmond"),
    year      = 2024,        
    survey    = "acs5",
    cache_table = TRUE,
    geometry = TRUE) |> 
  st_transform(4326) |> 
  janitor::clean_names() |> 
  select(geoid, geometry, estimate, moe)
```

#### Merge income data with the 311 data:

``` r
## Make a list of sf data:
pigeon_311_sf = pigeon_311_df |> 
  filter(!is.na(longitude)) |> 
  st_as_sf(coords = c("longitude", "latitude"), crs = 4326) |> 
  select(unique_key, geometry)

## Create a merged data frame of unique id's and census data:
pigeon_311_merge =  pigeon_311_sf |> 
  st_join(income_df, left = T)

## Merge with the pigeon df:
pigeon_311_df = pigeon_311_df |> 
  left_join(pigeon_311_merge, by = "unique_key") |> 
  rename(median_inc_est = estimate, median_inc_moe = moe)
```

#### Add E-Bird data:

``` r
## Load and process ebird data:
pigeon_ebird_df = read_csv("data/ebird.csv.zip") |> 
  select(
    gbifID, occurrenceID, recordedBy, eventDate, individualCount, 
    locality, occurrenceStatus, decimalLatitude, decimalLongitude
    ) |> 
  janitor::clean_names() |> 
  rename(latitude = decimal_latitude, longitude = decimal_longitude) |> 
  mutate(event_date = mdy(event_date)) |> 
  st_as_sf(coords = c("longitude", "latitude"), crs = 4326)

## Load nyc boundary:
nyc <- counties(state = "NY", cb = TRUE) |>
  filter(COUNTYFP %in% c("005", "047", "061", "081", "085")) |>
  st_transform(st_crs(pigeon_ebird_df)) |>
  select(county = NAME)

## Subset the ebird data by nyc boundaries:
pigeon_ebird_df <- st_join(pigeon_ebird_df, nyc, left = FALSE) 
```

Data are imported and tidied. `pigeon_311_df` is the 311 dataset.
`pigeon_ebird_df` is the E-Bird dataset.

## Analyses:

#### Yearly trends in the number of complaints

``` r
pigeon_311_df |> 
  count(created_year, name = "n_reports") |> 
  ggplot(aes(x = created_year, y = n_reports)) +
  geom_line() +
  geom_point() +
  scale_x_continuous(breaks = seq(2020, 2026, 1)) +
  scale_y_continuous(
    breaks = seq(0, 2000, 400),
    limits = c(0, 2000)
    ) +
  labs(
    title = "311 Pigeon-Related Complaints per Year",
    x = "Year",
    y = "Number of Pigeon-Related Complaints"
    ) +
  theme_minimal() + 
  theme(panel.grid.minor = element_blank())
```

<img src="data_cleaning_files/figure-gfm/unnamed-chunk-7-1.png" alt="" width="90%" />

The number of pigeon-related 311 complaints steadily increased between
2020 and 2025. 2026 not over yet –\> looks like it plateued but will
most likely still be an increase (albeit a smaller one)

#### Yearly trends in the number of complaints by borough

``` r
pigeon_311_df |> 
  group_by(borough, created_year) |> 
  summarize(n_reports = n()) |> 
  ggplot(aes(x = created_year, y = n_reports, color = borough, shape = borough)) +
  geom_line() +
  geom_point() +
  scale_x_continuous(breaks = seq(2020, 2026, 1)) +
  scale_y_continuous(
    breaks = seq(0, 1000, 200),
    limits = c(0, 1000)
    ) +
  labs(
    title = "311 Pigeon-Related Complaints per Year by Boroughs",
    x = "Year",
    y = "Number of Pigeon-Related Complaints"
    ) +
  theme_minimal() + 
  theme(
    panel.grid.minor = element_blank(),
    legend.title = element_blank(),
    legend.position = "top"
    )
```

<img src="data_cleaning_files/figure-gfm/unnamed-chunk-8-1.png" alt="" width="90%" />

Yearly trends in number of pigeon-related 311 complaints differed across
boroughs. The number of complaints between 2020 and 2026 in the Bronx
and Staten Island was stable. The number of complains in Brooklyn,
Manhattan, and Queens increased between 2020 and 2026, with the increase
being much greater in Manhattan. The divergence in trend between
Manhattan and Brooklyn or Queens began in 2024.

#### Seasonal trends in the level of complaints across years

``` r
pigeon_311_df |> 
  count(created_month, name = "n_reports") |> 
  ggplot(aes(x = created_month, y = n_reports, group = 1)) +
  geom_line() +
  geom_point() +
  scale_y_continuous(
    breaks = seq(0, 1000, 200),
    limits = c(0, 1000)
    ) +
  labs(
    title = "311 Pigeon-Related Complaints per Month Across Years",
    x = "Month",
    y = "Number of Pigeon-Related Complaints"
    ) +
  theme_minimal()
```

<img src="data_cleaning_files/figure-gfm/unnamed-chunk-9-1.png" alt="" width="90%" />

Across years, the number of 311 pigeon-related complaints peaks during
summer in July before reaching a low point during winter in December.

#### Spatial visualization of complaints, E-Bird sightings, and median household income

``` r
land_boundary_sf =
  read_csv("data/Modified_Zip_Code_Tabulation_Areas_(MODZCTA)_20260924.csv") |> 
  st_as_sf( wkt = "the_geom", crs = 4326) |> 
  st_make_valid() |> 
  st_union()

income_df = 
  st_intersection(income_df, land_boundary_sf)

#income
ggplot() +
  geom_sf(
    data = income_df,
    aes(fill = estimate),
    color = NA
    ) +
 scale_fill_gradientn(
    name = "($)",
    colors = scales:: brewer_pal(palette = "YlGnBu")(9),
    trans = "sqrt"     
    ) +
  theme_void() +
    labs(
    title = "Median Annual Household Income by Census Tract, 2024",
    caption = "*grey areas represent census tracts for which median household \nincome is not estimated by the ACS due to a small populations")
```

<img src="data_cleaning_files/figure-gfm/unnamed-chunk-10-1.png" alt="" width="90%" />

``` r
  
#Complaint locations
ggplot()+
    geom_sf(
    data = income_df,
    color="grey84") +
  geom_sf(
    data = pigeon_311_sf, 
    size = 0.1,
    alpha = 0.1,
    color = "red"
  ) +
  theme_void()+
  labs(
    title = "Locations of 311 Pigeon Related Complaints, 2020-2026")
```

<img src="data_cleaning_files/figure-gfm/unnamed-chunk-10-2.png" alt="" width="90%" />

``` r

#ebird sighting locations
ggplot()+
    geom_sf(
    data = income_df,
    color="grey84") +
  geom_sf(
    data = pigeon_ebird_df, 
    size = 0.1,
    alpha = 0.1,
    color = "red"
  ) +
  theme_void()+
  labs(
    title = "Locations of Pigeon eBird Sightings, 2020-2025")
```

<img src="data_cleaning_files/figure-gfm/unnamed-chunk-10-3.png" alt="" width="90%" />

\[Add description of exhibits?\]

#### Spatial visualization of number of pigeon complaints and ebird sightings per census tract

\*\*unsure if this step should go in the data cleaning

``` r
pigeon_counts_census_tract =
  income_df |> 
  mutate(
    n_complaints = lengths(st_intersects(income_df, pigeon_311_sf)), 
    n_sightings = lengths(st_intersects(income_df, pigeon_ebird_df))
    ) |> 
  relocate(n_complaints, n_sightings, estimate, moe, geometry) |> 
  st_intersection(land_boundary_sf)
## Warning: attribute variables are assumed to be spatially constant throughout
## all geometries

#complaints
complaints_census_tract_map=
ggplot() +
  geom_sf(
    data = pigeon_counts_census_tract,
    aes(fill = n_complaints),
    color = NA
  ) +
 scale_fill_gradientn(
    name = "Count",
    colors = scales:: brewer_pal(palette = "YlGnBu")(9),
    trans = "log1p",     
  ) +
  geom_sf(
    data = land_boundary_sf,
    fill = NA,
    color = "grey80"
  ) +
  theme_void() +
    labs(
    title = "Number of Pigeon Related Complaints \nby Census Tract")

#sightings
sightings_census_tract_map =
ggplot() +
  geom_sf(
    data = pigeon_counts_census_tract,
    aes(fill = n_sightings),
    color = NA
  ) +
 scale_fill_gradientn(
    name = "Count",
    colors = scales:: brewer_pal(palette = "YlGnBu")(9),
    trans = "log1p",
    breaks = c(0, 100, 1000, 10000, 40000)
  ) +
  geom_sf(
    data = land_boundary_sf,
    fill = NA,
    color = "grey80"
  ) +
  theme_void() +
    labs(
    title = "Number of eBird Pigeon Sightings \nby Census Tract")

complaints_census_tract_map+sightings_census_tract_map 
```

<img src="data_cleaning_files/figure-gfm/unnamed-chunk-11-1.png" alt="" width="90%" />

\[Add description of exhibits?\]

#### Scatterplots to visualize correlation between pigeon complaints, pigeon sightings, and income

``` r
income_by_complaints =
  pigeon_counts_census_tract |> 
  ggplot(aes(x = estimate, y = n_complaints)) + 
  geom_point(
    color = "turquoise4",
    alpha = 0.5
  ) +
  scale_y_continuous(
    limits = c(0, 130))+
  labs(
    title    = "Pigeon Complaints and Median Income \nby Census Tract",
    x        = "Median Annual Household Income ($)",
    y        = "Number Complaints"
  ) +
  theme_minimal()

income_by_sightings =
  pigeon_counts_census_tract |> 
  ggplot(aes(x = estimate, y = n_sightings)) + 
  geom_point(
    color = "turquoise4",
    alpha = 0.5
  ) +
  scale_y_continuous(
    limits = c(0, 6000))+
  labs(
    title    = "Pigeon eBrid Sightings and Median Income \nby Census Tract",
    x        = "Median Annual Household Income ($)",
    y        = "Number Sightings"
  ) +
  theme_minimal()


income_by_complaints + income_by_sightings
## Warning: Removed 123 rows containing missing values or values outside the
## scale range (`geom_point()`).
## Removed 123 rows containing missing values or values outside the
## scale range (`geom_point()`).
```

<img src="data_cleaning_files/figure-gfm/unnamed-chunk-12-1.png" alt="" width="90%" />

``` r

#can also create density plots for this 
```

\[Add description of exhibits?\]

- Additional analyses by borough and neighborhood (incorporate income)?

#### Type and details of complaints

``` r
complaint_type_plot = 
  pigeon_311_df |> 
  count(complaint_type, name = "n_reports") |> 
  ggplot(aes(x = complaint_type, y = n_reports)) +
  geom_col() +
  labs(
    title = "311 Pigeon-Related Complaint Types",
    x = "Complaint Type",
    y = "Number of Pigeon-Related Complaints"
  ) +
  theme_minimal()

complaint_descriptor_plot = 
  pigeon_311_df |> 
  filter(!is.na(complaint_descriptor), complaint_descriptor != "N/A") |>
  count(complaint_descriptor, name = "n_reports") |> 
  ggplot(aes(x = complaint_descriptor, y = n_reports)) +
  geom_col() +
  labs(
    title = "311 Pigeon-Related Complaint Descriptors",
    x = "Complaint Descriptor",
    y = "Number of Pigeon-Related Complaints"
  ) +
  theme_minimal()

complaint_type_plot + complaint_descriptor_plot
```

<img src="data_cleaning_files/figure-gfm/unnamed-chunk-13-1.png" alt="" width="90%" />

I can make all of these plots more attractive once we commit to
including them!!

- See next exhibits. I made tables which may be easier to present,
  especially because the trapping pigeon result is hard to interpret in
  the figure.

``` r
pigeon_311_df |> 
  count(complaint_type, name = "n_reports") |> 
  arrange(desc(n_reports)) |> 
  knitr::kable(
    col.names = c("Complaint Type", "Number of Reports"),
    align = "lll"
    )
```

| Complaint Type              | Number of Reports |
|:----------------------------|:------------------|
| Unsanitary Pigeon Condition | 8643              |
| Trapping Pigeon             | 1                 |

``` r
  
pigeon_311_df |> 
  filter(complaint_type == "Unsanitary Pigeon Condition") |> 
  count(complaint_descriptor, name = "n_reports") |> 
  mutate(proportion_reports = n_reports / sum(n_reports)) |> 
  arrange(desc(n_reports)) |> 
  knitr::kable(
    digits = 2, 
    col.names = c("Complaint Detail", "Number of Reports", "Proportion of Reports"),
    align = "lll"
    )
```

| Complaint Detail | Number of Reports | Proportion of Reports |
|:-----------------|:------------------|:----------------------|
| Pigeon Waste     | 7932              | 0.92                  |
| Pigeon Odor      | 711               | 0.08                  |

\[Add description of exhibit?\]

#### Number of complaints by building type

- Residential building versus commercial building versus school versus
  street area, etc.

``` r
pigeon_311_df |> 
  count(location_type, name = "n_reports") |> 
  mutate(location_type = fct_reorder(location_type, n_reports)) |>
  ggplot(aes(x = location_type, y = n_reports)) +
  geom_col() +
  coord_flip() +
  scale_y_continuous() +
  labs(
    title = "311 Pigeon-Related Complaints by Building Type",
    x = "Building Type",
    y = "Number of Pigeon-Related Complaints"
    ) +
  theme_minimal()
```

<img src="data_cleaning_files/figure-gfm/unnamed-chunk-15-1.png" alt="" width="90%" />

Table may be more straightforward here, too:

``` r
pigeon_311_df |> 
  count(location_type, name = "n_reports") |> 
  mutate(proportion_reports = n_reports / sum(n_reports)) |> 
  arrange(desc(n_reports)) |> 
  knitr::kable(
    digits = 2, 
    col.names = c("Building Type", "Number of Reports", "Proportion of Reports"),
    align = "lll"
    )
```

| Building Type                 | Number of Reports | Proportion of Reports |
|:------------------------------|:------------------|:----------------------|
| 3+ Family Apartment Building  | 3059              | 0.35                  |
| Commercial Building           | 2303              | 0.27                  |
| 1-2 Family Dwelling           | 1930              | 0.22                  |
| 3+ Family Mixed Use Building  | 1037              | 0.12                  |
| 1-2 Family Mixed Use Building | 307               | 0.04                  |
| Other                         | 8                 | 0.00                  |

\[Add description of exhibit?\]

#### How long it takes for a 311 Pigeon call to get resolved

``` r
pigeon_311_df %>%
  summarise(
    nonmissing = sum(!is.na(length_open)),
    missing = sum(is.na(length_open))
    )
## # A tibble: 1 × 2
##   nonmissing missing
##        <int>   <int>
## 1       8197     447

resolve_statistics <- pigeon_311_df %>%
  summarise(
    mean_val = mean(length_open, na.rm = TRUE),
    median_val = median(length_open, na.rm = TRUE)
    )

pigeon_311_df |> 
  mutate(
    length_open = if_else(
      length_open > as.difftime(100, units = "days"),
      as.difftime(100, units = "days"),
      length_open
      )
    ) |> 
  ggplot(mapping = aes(x = length_open)) +
  geom_density() + 
  scale_x_continuous(
    breaks = seq(0, 100, 10),
    labels = c("0", "10", "20", "30", "40", "50", "60", "70", "80", "90", "100+"),
    expand = c(0.01, 0.01)
    ) +
  labs(
    title = "Days to Resolution for 311 Pigeon-Related Complaints",
    x = "Days to Resolution",
    y = "Density"
    ) +
  theme_minimal() + 
  geom_text(
    data = resolve_statistics,
    mapping = aes(
      x = mean_val, 
      y = Inf, 
      label = str_c("Mean: ", round(mean_val, 1), " Days", "\nMedian: ", median_val, " Days")),
    vjust = 1.5, hjust = -0.1
  )
```

<img src="data_cleaning_files/figure-gfm/unnamed-chunk-17-1.png" alt="" width="90%" />

``` r

pigeon_311_df %>%
  group_by(borough) |> 
  summarise(
    mean_val = mean(length_open, na.rm = TRUE),
    median_val = median(length_open, na.rm = TRUE)
    ) |> 
  knitr::kable(
    digits = 2, 
    col.names = c("Borough", "Mean", "Median"),
    align = "lll"
    )
```

| Borough       | Mean      | Median |
|:--------------|:----------|:-------|
| Bronx         | 3.52 days | 0 days |
| Brooklyn      | 5.31 days | 0 days |
| Manhattan     | 2.60 days | 0 days |
| Queens        | 8.11 days | 0 days |
| Staten Island | 5.44 days | 0 days |

\[Add description of exhibits?\]

- Additional analysis which incorporates income?

#### Are there correlations between where pigeon sightings are reported on eBird and where people file pigeon complaints?

tbd

#### Next steps from last meeting:

2.  Use API to load pigeon data.
3.  Visualizations:

- Mapping - GM
- Complaint closure randomly dispersed???
  - Local Moran’s I
