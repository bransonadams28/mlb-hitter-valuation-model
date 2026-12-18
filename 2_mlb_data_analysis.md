MLB Hitter Valuation Model: Exploratory Analysis Notebook
================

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
salary_and_hitting_stats <- read_csv("data/cleaned_mlb_data.csv")
```

    ## Rows: 683 Columns: 16
    ## ── Column specification ────────────────────────────────────────────────────────
    ## Delimiter: ","
    ## chr  (3): team.x, name, team.y
    ## dbl (13): year, salary, ab, hr, avg, ops, w_oba, w_rc, hard_hit_percent, bb_...
    ## 
    ## ℹ Use `spec()` to retrieve the full column specification for this data.
    ## ℹ Specify the column types or set `show_col_types = FALSE` to quiet this message.

``` r
ggplot(salary_and_hitting_stats |> 
         mutate(salary = salary / 1000000), aes(x = war, y = salary)) +
  geom_point() +
  geom_smooth(method = "lm") +
  labs(x = "WAR",
       y = "Annual Salary (in millions of $)",
       title = "WAR vs. Annual Salary")
```

    ## `geom_smooth()` using formula = 'y ~ x'

![](2_mlb_data_analysis_files/figure-gfm/unnamed-chunk-3-1.png)<!-- -->

``` r
age_group <- salary_and_hitting_stats |> 
  group_by(age) |> 
  summarize(avg_salary = mean(salary),
            total_players = n()) |> 
  arrange(desc(avg_salary))

#We see older players are making a lot of money, likely due to long guaranteed deals
ggplot(age_group |> 
         mutate(avg_salary = avg_salary / 1000000) |> 
         filter(total_players >= 3),
       aes(x = age, y = avg_salary)) +
  geom_point() +
  geom_smooth(method = "lm") +
  labs(x = "Player Age",
       y = "Average Annual Salary (in millions of $)",
       title = "Player Age vs. Average Annual Salary",
       caption = "Age groups needed a minimum of 3 observations for consideration")
```

    ## `geom_smooth()` using formula = 'y ~ x'

![](2_mlb_data_analysis_files/figure-gfm/unnamed-chunk-4-1.png)<!-- -->

``` r
year_group <- salary_and_hitting_stats |> 
  group_by(year) |> 
  summarize(avg_salary = mean(salary),
            avg_war = mean(war))
year_group
```

    ## # A tibble: 3 × 3
    ##    year avg_salary avg_war
    ##   <dbl>      <dbl>   <dbl>
    ## 1  2022   7855635.    2.04
    ## 2  2023   7960203.    2.10
    ## 3  2024   7009954.    1.94

``` r
#Salaries did not drastically change, neither did war
```

``` r
correlation_df <- salary_and_hitting_stats |> 
  select(-name, -team.x, -team.y)
cor(correlation_df)[2,]
```

    ##             year           salary               ab               hr 
    ##      -0.04104274       1.00000000       0.26779201       0.37424082 
    ##              avg              ops            w_oba             w_rc 
    ##       0.20875163       0.33412062       0.32743052       0.32135057 
    ## hard_hit_percent       bb_percent        k_percent              war 
    ##       0.28275518       0.21918430      -0.07152412       0.30493469 
    ##              age 
    ##       0.37239623

``` r
#This reveals that there is a somewhat moderate, positive correlation between salary and the following variables: ab, hr, ops, w_oba, w_rc, war, and age. Other variables will be plotted against salary to see if they share a nonlinear relationship
```

Let’s create three unique regression models for salary. We’ll use
log(salary) to prevent skewing from higher salaries. (Note: Age must be
included in all models, for it plays a major role in MLB contract
negotiations. More information available in the README)

We will also create a naive model with all variables to compare.

First model is focused on reliable offense. How much is a front office
willing to pay for a player based on their ability to stay healthy and
offensive production?

``` r
pure_hitting_model <- salary_and_hitting_stats |> 
  lm(log(salary) ~ age + w_oba + ab, data = _)

pure_df <- salary_and_hitting_stats |> 
  mutate(predicted = predict(pure_hitting_model),
         salary = log(salary)) |> 
  select(salary, predicted) |> 
  mutate(error = salary - predicted)

pure_summary <- pure_df |> 
  summarize(rmse = sqrt(mean(error ** 2)),
            mape = mean(abs(error / salary)) * 100,
            mae = mean(abs(error))) |> 
  mutate(adj_r_squared = summary(pure_hitting_model)$adj.r.squared,
         r_squared = summary(pure_hitting_model)$r.squared)
```

Second model is focused on overall production. How much of a premium do
teams pay for additional fWAR from position players?

``` r
war_model <- salary_and_hitting_stats |> 
  lm(log(salary) ~ age + war, data = _)

war_df <- salary_and_hitting_stats |> 
  mutate(predicted = predict(war_model),
         salary = log(salary)) |> 
  select(salary, predicted) |> 
  mutate(error = salary - predicted)

war_summary <- war_df |> 
  summarize(rmse = sqrt(mean(error ** 2)),
            mape = mean(abs(error / salary)) * 100,
            mae = mean(abs(error))) |> 
  mutate(adj_r_squared = summary(war_model)$adj.r.squared,
         r_squared = summary(war_model)$r.squared)
```

Third model is focused on advanced metrics. How do plate skills and
durability affect a player’s contract?

``` r
advanced_metrics_model <- salary_and_hitting_stats |> 
  lm(log(salary) ~ age + k_percent + bb_percent + hard_hit_percent, data = _)

advanced_df <- salary_and_hitting_stats |> 
  mutate(predicted = predict(advanced_metrics_model),
         salary = log(salary)) |> 
  select(salary, predicted) |> 
  mutate(error = salary - predicted)

advanced_summary <- advanced_df |> 
  summarize(rmse = sqrt(mean(error ** 2)),
            mape = mean(abs(error / salary)) * 100,
            mae = mean(abs(error))) |> 
  mutate(adj_r_squared = summary(advanced_metrics_model)$adj.r.squared,
         r_squared = summary(advanced_metrics_model)$r.squared)
```

Now the naive model

``` r
naive_model <- salary_and_hitting_stats |> 
  select(-name, -team.x, -team.y) |> 
  lm(log(salary) ~ ., data = _)

naive_df <- salary_and_hitting_stats |> 
  mutate(predicted = predict(naive_model),
         salary = log(salary)) |> 
  select(salary, predicted) |> 
  mutate(error = salary - predicted)

naive_summary <- naive_df |> 
  summarize(rmse = sqrt(mean(error ** 2)),
            mape = mean(abs(error / salary)) * 100,
            mae = mean(abs(error))) |> 
  mutate(adj_r_squared = summary(naive_model)$adj.r.squared,
         r_squared = summary(naive_model)$r.squared)
```

``` r
summary(naive_model)
```

    ## 
    ## Call:
    ## lm(formula = log(salary) ~ ., data = select(salary_and_hitting_stats, 
    ##     -name, -team.x, -team.y))
    ## 
    ## Residuals:
    ##      Min       1Q   Median       3Q      Max 
    ## -2.77825 -0.62741 -0.02603  0.62183  2.45297 
    ## 
    ## Coefficients:
    ##                    Estimate Std. Error t value Pr(>|t|)    
    ## (Intercept)       2.254e+02  8.723e+01   2.584 0.009968 ** 
    ## year             -1.068e-01  4.306e-02  -2.479 0.013402 *  
    ## ab                1.553e-03  5.164e-04   3.008 0.002729 ** 
    ## hr                2.014e-02  1.173e-02   1.716 0.086603 .  
    ## avg               6.406e+00  3.825e+00   1.675 0.094463 .  
    ## ops               1.160e+01  5.276e+00   2.198 0.028313 *  
    ## w_oba            -3.490e+01  1.552e+01  -2.249 0.024866 *  
    ## w_rc             -4.477e-03  8.289e-03  -0.540 0.589283    
    ## hard_hit_percent  2.108e+00  6.659e-01   3.165 0.001620 ** 
    ## bb_percent        9.157e+00  2.356e+00   3.886 0.000112 ***
    ## k_percent        -2.725e+00  8.342e-01  -3.267 0.001143 ** 
    ## war               6.973e-02  3.363e-02   2.073 0.038508 *  
    ## age               1.769e-01  1.033e-02  17.124  < 2e-16 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Residual standard error: 0.9002 on 670 degrees of freedom
    ## Multiple R-squared:  0.441,  Adjusted R-squared:  0.431 
    ## F-statistic: 44.05 on 12 and 670 DF,  p-value: < 2.2e-16

``` r
summary(pure_hitting_model)
```

    ## 
    ## Call:
    ## lm(formula = log(salary) ~ age + w_oba + ab, data = salary_and_hitting_stats)
    ## 
    ## Residuals:
    ##      Min       1Q   Median       3Q      Max 
    ## -2.84705 -0.70408 -0.04466  0.69922  2.67555 
    ## 
    ## Coefficients:
    ##              Estimate Std. Error t value Pr(>|t|)    
    ## (Intercept) 6.5731099  0.4539590  14.480  < 2e-16 ***
    ## age         0.1813115  0.0102250  17.732  < 2e-16 ***
    ## w_oba       6.7007930  1.0718717   6.251 7.18e-10 ***
    ## ab          0.0028781  0.0003101   9.280  < 2e-16 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Residual standard error: 0.9324 on 679 degrees of freedom
    ## Multiple R-squared:  0.3923, Adjusted R-squared:  0.3896 
    ## F-statistic: 146.1 on 3 and 679 DF,  p-value: < 2.2e-16

Let’s create graphs to visualize the differences

``` r
results_df <- data.frame(
  model = factor(
    c("Naive (12 inputs)", "Pure (3 inputs)", "Advanced (4 inputs)", "WAR (2 inputs)"),
      levels = c("Naive (12 inputs)", "Pure (3 inputs)", "Advanced (4 inputs)", "WAR (2 inputs)")),
  adjusted_r_squared = c(naive_summary$adj_r_squared, pure_summary$adj_r_squared, advanced_summary$adj_r_squared, war_summary$adj_r_squared)
)

ggplot(results_df, aes(x= model, y = adjusted_r_squared, fill = model)) +
  geom_col() +
  labs(x = "Model",
       y = "Adjusted R Squared",
       title = "Pure Offensive Model Nearly Matches Naive Model With 9 Fewer Inputs",
       subtitle = "Adjusted R Squared Across Different Regression Models",
       fill = "Model") +
  theme_bw()
```

![](2_mlb_data_analysis_files/figure-gfm/unnamed-chunk-13-1.png)<!-- -->

``` r
coefficient_df <- data.frame(
  stat = c(rep("w_oba", 2),rep("age", 2)),
  model = c("Pure Model", "Naive Model"),
  estimate = c(6.7008, -34.90, 0.1813, 0.1769),
  std_error = c(1.0719, 15.52, 0.0102, 0.0103)
  ) |> 
  mutate(
    conf_low = estimate - 1.96 * std_error,
    conf_high = estimate + 1.96 * std_error
  )

ggplot(coefficient_df, aes(x = stat, y = estimate, color = model)) +
  geom_hline(yintercept = 0) +
  geom_point(position = position_dodge(width = 0.4), size = 3) +
  geom_errorbar(
    aes(ymin = conf_low, ymax = conf_high),
    position = position_dodge(width = 0.4),
    width = 0.2
  ) +
  labs(x = "Input Variable",
       y = "Estimated Coefficient",
       title = "Multicollinearity Causes Negative wOBA For Naive Model",
       subtitle = "Regression coefficient estimates with 95% confidence intervals",
       color = "Model") +
  scale_x_discrete(labels = c("Age", "wOBA")) +
  theme_bw()
```

![](2_mlb_data_analysis_files/figure-gfm/unnamed-chunk-14-1.png)<!-- -->

``` r
data_df <- salary_and_hitting_stats |> 
  mutate(log_salary = log(salary), 
  predicted = predict(pure_hitting_model),
  error = log_salary - predicted
)

overpaid_df <- data_df |> 
  arrange(desc(error)) |> 
  distinct(name, .keep_all = TRUE) |> 
  slice_head(n = 5)

underpaid_df <- data_df |> 
  arrange(error) |> 
  distinct(name, .keep_all = TRUE) |> 
  slice_head(n = 5)

outliers_df <- rbind(overpaid_df, underpaid_df)

ggplot(data_df, aes(x = predicted, y = log_salary)) +
  geom_point(alpha = .2) +
  geom_smooth(method = "lm", se = FALSE) +
  geom_point(data = outliers_df, color = "red") +
  geom_text_repel(data = outliers_df, aes(label = name)) +
  labs(x = "Predicted Salary",
       y = "Actual Salary",
       title = "Actual vs. Predicted Log Salary",
       subtitle = "Using the Pure Offensive Model") +
  theme_bw()
```

    ## `geom_smooth()` using formula = 'y ~ x'

![](2_mlb_data_analysis_files/figure-gfm/unnamed-chunk-15-1.png)<!-- -->

``` r
train_df <- salary_and_hitting_stats |>
  filter(year %in% c(2022, 2023))

test_df <- salary_and_hitting_stats |>
  filter(year == 2024)

pure_train <- lm(log(salary) ~ age + w_oba + ab, data = train_df)

war_train <- lm(log(salary) ~ age + war, data = train_df)

advanced_train <- lm(log(salary) ~ age + k_percent + bb_percent + hard_hit_percent, data = train_df)

naive_train <- train_df |>
  select(-name, -team.x, -team.y, -year) |>
  lm(log(salary) ~ ., data = _)

pure_test <- test_df |>
  mutate(predicted = predict(pure_train, newdata = test_df),
         actual = log(salary),
         error = actual - predicted) |>
  summarize(Model = "Pure (3 inputs)",
            test_rmse = sqrt(mean(error^2, na.rm = TRUE)),
            test_mape = mean(abs(error / actual), na.rm = TRUE) * 100,
            test_mae  = mean(abs(error), na.rm = TRUE))

war_test <- test_df |>
  mutate(predicted = predict(war_train, newdata = test_df),
         actual = log(salary),
         error = actual - predicted) |>
  summarize(Model = "WAR (2 inputs)",
            test_rmse = sqrt(mean(error^2, na.rm = TRUE)),
            test_mape = mean(abs(error / actual), na.rm = TRUE) * 100,
            test_mae  = mean(abs(error), na.rm = TRUE))

advanced_test <- test_df |>
  mutate(predicted = predict(advanced_train, newdata = test_df),
         actual = log(salary),
         error = actual - predicted) |>
  summarize(Model = "Advanced (4 inputs)",
            test_rmse = sqrt(mean(error^2, na.rm = TRUE)),
            test_mape = mean(abs(error / actual), na.rm = TRUE) * 100,
            test_mae  = mean(abs(error), na.rm = TRUE))

naive_test <- test_df |>
  mutate(predicted = predict(naive_train, newdata = test_df),
         actual = log(salary),
         error = actual - predicted) |> 
  summarize(Model = "Naive (11 inputs)",
            test_rmse = sqrt(mean(error^2, na.rm = TRUE)),
            test_mape = mean(abs(error / actual), na.rm = TRUE) * 100,
            test_mae  = mean(abs(error), na.rm = TRUE))

test_comparison <- rbind(naive_test, pure_test, advanced_test, war_test)
test_comparison
```

    ## # A tibble: 4 × 4
    ##   Model               test_rmse test_mape test_mae
    ##   <chr>                   <dbl>     <dbl>    <dbl>
    ## 1 Naive (11 inputs)       0.939      5.29    0.789
    ## 2 Pure (3 inputs)         0.971      5.46    0.814
    ## 3 Advanced (4 inputs)     0.984      5.58    0.832
    ## 4 WAR (2 inputs)          0.997      5.77    0.862
