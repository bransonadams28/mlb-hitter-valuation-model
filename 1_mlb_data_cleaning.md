MLB Hitter Valuation Model: Cleaning Notebook
================

Loading Libraries

``` r
library(tidyverse)
```

    ## ── Attaching core tidyverse packages ──────────────────────── tidyverse 2.0.0 ──
    ## ✔ dplyr     1.2.1     ✔ readr     2.2.0
    ## ✔ forcats   1.0.1     ✔ stringr   1.6.0
    ## ✔ ggplot2   4.0.3     ✔ tibble    3.3.1
    ## ✔ lubridate 1.9.5     ✔ tidyr     1.3.2
    ## ✔ purrr     1.2.2     
    ## ── Conflicts ────────────────────────────────────────── tidyverse_conflicts() ──
    ## ✖ dplyr::filter() masks stats::filter()
    ## ✖ dplyr::lag()    masks stats::lag()
    ## ℹ Use the conflicted package (<http://conflicted.r-lib.org/>) to force all conflicts to become errors

``` r
library(ggrepel)
```

    ## Warning: package 'ggrepel' was built under R version 4.6.2

``` r
library(janitor)
```

    ## 
    ## Attaching package: 'janitor'
    ## 
    ## The following objects are masked from 'package:stats':
    ## 
    ##     chisq.test, fisher.test

Reading .csv data files

``` r
hitting_stats_2022 <- read_csv("data/fangraphs_hitting_stats_2022.csv", locale = locale(encoding = "latin1"))
```

    ## Rows: 1495 Columns: 14
    ## ── Column specification ────────────────────────────────────────────────────────
    ## Delimiter: ","
    ## chr (5): Name, Team, HardHit%, BB%, K%
    ## dbl (9): #, AB, HR, AVG, OPS, wOBA, wRC+, WAR, Age
    ## 
    ## ℹ Use `spec()` to retrieve the full column specification for this data.
    ## ℹ Specify the column types or set `show_col_types = FALSE` to quiet this message.

``` r
hitting_stats_2023 <- read_csv("data/fangraphs_hitting_stats_2023.csv", locale = locale(encoding = "latin1"))
```

    ## Rows: 1457 Columns: 14
    ## ── Column specification ────────────────────────────────────────────────────────
    ## Delimiter: ","
    ## chr (5): Name, Team, HardHit%, BB%, K%
    ## dbl (9): #, AB, HR, AVG, OPS, wOBA, wRC+, WAR, Age
    ## 
    ## ℹ Use `spec()` to retrieve the full column specification for this data.
    ## ℹ Specify the column types or set `show_col_types = FALSE` to quiet this message.

``` r
hitting_stats_2024 <- read_csv("data/fangraphs_hitting_stats_2024.csv", locale = locale(encoding = "latin1"))
```

    ## Rows: 1454 Columns: 14
    ## ── Column specification ────────────────────────────────────────────────────────
    ## Delimiter: ","
    ## chr (5): Name, Team, HardHit%, BB%, K%
    ## dbl (9): #, AB, HR, AVG, OPS, wOBA, wRC+, WAR, Age
    ## 
    ## ℹ Use `spec()` to retrieve the full column specification for this data.
    ## ℹ Specify the column types or set `show_col_types = FALSE` to quiet this message.

``` r
salary_data <- read_csv("data/mlb_salary_data.csv", locale = locale(encoding = "latin1"))
```

    ## Rows: 13954 Columns: 4
    ## ── Column specification ────────────────────────────────────────────────────────
    ## Delimiter: ","
    ## chr (3): Team, Name, Salary
    ## dbl (1): Year
    ## 
    ## ℹ Use `spec()` to retrieve the full column specification for this data.
    ## ℹ Specify the column types or set `show_col_types = FALSE` to quiet this message.

Cleaning Column Names

``` r
hitting_stats_2022 <- hitting_stats_2022 |> 
  janitor::clean_names() |> 
  mutate(year = 2022)
hitting_stats_2023 <- hitting_stats_2023 |> 
  janitor::clean_names() |> 
  mutate(year = 2023)
hitting_stats_2024 <- hitting_stats_2024 |> 
  janitor::clean_names() |> 
  mutate(year = 2024)
salary_data <- salary_data |> 
  janitor::clean_names()
```

Combining the FanGraphs datasets

``` r
complete_hitting_stats <- bind_rows(hitting_stats_2022, hitting_stats_2023, hitting_stats_2024) |> 
  mutate(name = str_trim(name)) |>
  select(-number)
```

Converting hard_hit_percent, bb_percent, and k_percent into doubles

``` r
complete_hitting_stats <- complete_hitting_stats |> 
  mutate(
    hard_hit_percent = as.double(str_remove(hard_hit_percent, "%")) / 100,
    bb_percent = as.double(str_remove(bb_percent, "%")) / 100,
    k_percent = as.double(str_remove(k_percent, "%")) / 100
  )
```

Converting salary values into integers

``` r
salary_data <- salary_data |> 
  mutate(
    salary = as.numeric(str_remove_all(salary, "[\\$,]")),
  )
```

``` r
salary_and_hitting_stats <- salary_data |>  
  left_join(complete_hitting_stats, by = c("name", "year")) 
```

    ## Warning in left_join(salary_data, complete_hitting_stats, by = c("name", : Detected an unexpected many-to-many relationship between `x` and `y`.
    ## ℹ Row 5324 of `x` matches multiple rows in `y`.
    ## ℹ Row 1727 of `y` matches multiple rows in `x`.
    ## ℹ If a many-to-many relationship is expected, set `relationship =
    ##   "many-to-many"` to silence this warning.

Filtering down data set to only include observations from within a
3-year period (2022-24) and players that had more than 150 At-Bats. This
should help remove observations that have many NA values due to a low
sample size as well as prevent skewing from outliers.

``` r
salary_and_hitting_stats <- salary_and_hitting_stats |>
  filter(year >= 2022,
         ab >= 150)
```

``` r
salary_and_hitting_stats <- salary_and_hitting_stats |> 
  filter(salary >= 740000)
```

Players must make the league minimum to be considered

``` r
write_csv(salary_and_hitting_stats, "data/cleaned_mlb_data.csv")
```
