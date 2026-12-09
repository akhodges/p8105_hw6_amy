Data Science: Homework 6
================
Amy Hodges
~ November 30th, 2026

### Problem 1

#### Data Cleaning

``` r
# Importing data
homicide_data <- read.csv("data/homicide_data.csv")

# Cleaning data
homicide_clean <- homicide_data %>%
  mutate(
    uid = as.factor(uid),
    city_state = paste(city, state, sep = ", "),
    city = as.factor(city),
    state = as.factor(state),
    resolved = disposition == "Closed by arrest",
    victim_age = as.numeric(victim_age),
    victim_sex = as.factor(victim_sex),
    victim_race = as.factor(victim_race),
    victim_last = str_to_title(victim_last),
    victim_first = str_to_title(victim_first),
    reported_date = as.character(reported_date),
    reported_date = lubridate::ymd(reported_date),
    reported_year = lubridate::year(reported_date),
    reported_month = lubridate::month(reported_date),
    reported_day = lubridate::day(reported_date),
    reported_day = as.numeric(reported_day),
    disposition = as.factor(disposition)
  ) %>%
  filter(
    !city_state %in% c(
      "Dallas, TX",
      "Phoenix, AZ",
      "Kansas City, MO",
      "Tulsa, AL"
    ),
    victim_race %in% c("White", "Black")
  )
```

    ## Warning: There were 2 warnings in `mutate()`.
    ## The first warning was:
    ## ℹ In argument: `victim_age = as.numeric(victim_age)`.
    ## Caused by warning:
    ## ! NAs introduced by coercion
    ## ℹ Run `dplyr::last_dplyr_warnings()` to see the 1 remaining warning.

``` r
# Checking data
glimpse(homicide_clean)
```

    ## Rows: 39,693
    ## Columns: 17
    ## $ uid            <fct> Alb-000003, Alb-000005, Alb-000006, Alb-000009, Alb-000…
    ## $ reported_date  <date> 2010-06-01, 2010-01-02, 2010-01-26, 2010-01-30, 2010-0…
    ## $ victim_last    <chr> "Satterfield", "Mula", "Book", "Martin-Leyva", "Lujan",…
    ## $ victim_first   <chr> "Viviana", "Vivian", "Geraldine", "Gustavo", "Kevin", "…
    ## $ victim_race    <fct> White, White, White, White, White, White, White, White,…
    ## $ victim_age     <dbl> 15, 72, 91, 56, NA, 43, 52, 22, 15, 25, 20, 88, 36, 47,…
    ## $ victim_sex     <fct> Female, Female, Female, Male, Male, Female, Male, Femal…
    ## $ city           <fct> Albuquerque, Albuquerque, Albuquerque, Albuquerque, Alb…
    ## $ state          <fct> NM, NM, NM, NM, NM, NM, NM, NM, NM, NM, NM, NM, NM, NM,…
    ## $ lat            <dbl> 35.08609, 35.13036, 35.15111, 35.07538, 35.07701, 35.07…
    ## $ lon            <dbl> -106.6956, -106.5810, -106.5378, -106.5535, -106.5649, …
    ## $ disposition    <fct> Closed without arrest, Closed without arrest, Open/No a…
    ## $ city_state     <chr> "Albuquerque, NM", "Albuquerque, NM", "Albuquerque, NM"…
    ## $ resolved       <lgl> FALSE, FALSE, FALSE, FALSE, FALSE, TRUE, TRUE, TRUE, TR…
    ## $ reported_year  <dbl> 2010, 2010, 2010, 2010, 2010, 2010, 2010, 2010, 2010, 2…
    ## $ reported_month <dbl> 6, 1, 1, 1, 2, 3, 3, 4, 4, 4, 5, 6, 7, 7, 9, 9, 10, 10,…
    ## $ reported_day   <dbl> 1, 2, 26, 30, 18, 8, 23, 2, 23, 23, 18, 2, 12, 12, 19, …

This dataset provides information on homicides in 50 U.S. cities,
including a total of 39693 observations across 17 variables. Each
observation in this dataset represents a single homicide, including
information about both the homicide (location, date reported, and
investigation status) and victim (name, age, sex, and race).

#### Baltimore: Solving Male vs. Female Homicides

``` r
# Filtering for Baltimore
baltimore_data <- homicide_clean %>%
  filter(city_state == "Baltimore, MD")

# Fitting logistic regression
baltimore_model <- glm(
  resolved ~ victim_age + victim_sex + victim_race,
  data = baltimore_data,
  family = binomial()
)

# Getting ORs and CIs
baltimore_results <- broom::tidy(
  baltimore_model,
  conf.int = TRUE,
  exponentiate = TRUE
)

# Filter only male female comparison
baltimore_sex_results <- baltimore_results %>%
  filter(term == "victim_sexMale") %>%
  select(term, estimate, conf.low, conf.high, p.value)

baltimore_sex_results
```

    ## # A tibble: 1 × 5
    ##   term           estimate conf.low conf.high  p.value
    ##   <chr>             <dbl>    <dbl>     <dbl>    <dbl>
    ## 1 victim_sexMale    0.426    0.324     0.558 6.26e-10

According to the regression above, homicides of male victims in
Baltimore had 0.43 times the odds of being solved compared to homicides
of female victims, when holding victim age and race constant. The 95%
confidence interval (0.32–0.56) does not include 1, and the p-value is
extremely small, suggesting a statistically significant association. In
other words, homicides with male victims had approximately 57% lower
odds of being solved than those with female victims in Baltimore.

#### All Cities: Solving Male vs. Female Homicides

``` r
# Creating nested dataset
city_models <- homicide_clean %>%
  group_by(city_state) %>%
  nest()

# Fitting logistic regression for each city
city_models <- city_models %>%
  mutate(
    model = map(data, ~ glm(
      resolved ~ victim_age + victim_sex + victim_race,
      data = .x,
      family = binomial()
      ))
    )

# Tidying city models
city_models <- city_models %>%
  mutate(
    results = map(
      model,
      ~ broom::tidy(
        .x,
        conf.int = TRUE,
        exponentiate = TRUE
      )
    )
  )
```

    ## Warning: There were 43 warnings in `mutate()`.
    ## The first warning was:
    ## ℹ In argument: `results = map(model, ~broom::tidy(.x, conf.int = TRUE,
    ##   exponentiate = TRUE))`.
    ## ℹ In group 1: `city_state = "Albuquerque, NM"`.
    ## Caused by warning:
    ## ! glm.fit: fitted probabilities numerically 0 or 1 occurred
    ## ℹ Run `dplyr::last_dplyr_warnings()` to see the 42 remaining warnings.

``` r
# Unnesting and selecting results for plotting
city_results <- city_models %>%
  select(city_state, results) %>%
  unnest(results) %>%
  filter(term == "victim_sexMale") %>%
  select(
    city_state,
    estimate,
    conf.low,
    conf.high,
    p.value
  ) %>%
  arrange(estimate)

glimpse(city_results)
```

    ## Rows: 47
    ## Columns: 5
    ## Groups: city_state [47]
    ## $ city_state <chr> "New York, NY", "Baton Rouge, LA", "Omaha, NE", "Cincinnati…
    ## $ estimate   <dbl> 0.2623978, 0.3814393, 0.3824861, 0.3998277, 0.4100982, 0.41…
    ## $ conf.low   <dbl> 0.1327512, 0.2043481, 0.1988357, 0.2313767, 0.3361233, 0.14…
    ## $ conf.high  <dbl> 0.4850117, 0.6836343, 0.7109316, 0.6670456, 0.5008546, 1.02…
    ## $ p.value    <dbl> 4.538891e-05, 1.653543e-03, 2.951394e-03, 6.485442e-04, 1.8…

``` r
# Plot: ORs and CIs by city
ggplot(
  city_results,
  aes(
    x = reorder(city_state, estimate),
    y = estimate
  )
) +
  geom_errorbar(
    aes(ymin = conf.low, ymax = conf.high),
    width = 0.2,
    color = "palevioletred") +
  geom_hline(
    yintercept = 1,
    linetype = "dashed",
    color = "gray60"
  ) +
  geom_point(size = 2, color = "red4") +
  coord_flip() +
  scale_y_log10() +
  labs(
    title = "Adjusted Odds of Solving Male vs. Female Homicides by City",
    x = "City",
    y = "Odds Ratio (Male vs. Female Victims)"
  ) +
  theme_minimal() +
  theme(
    axis.text.y = element_text(size = 6)
    )
```

![](p8105_hw6_amy_files/figure-gfm/unnamed-chunk-3-1.png)<!-- -->

The plot shows that the odds ratios for solving homicides of male versus
female victims vary across cities. In most cities, the odds ratios are
below 1, suggesting that homicides of male victims have lower odds of
being solved compared with female victims, adjusting for victim age and
race. A few cities have odds ratios above 1, suggesting higher odds of
solving male-victim homicides. That being said, the confidence intervals
for most cities include 1, so it is not clear if there is a true
difference in odds of solving between male- and female-victim homicides
in those cities.

### Problem 2

#### R-Squared and Coefficient Ratio

``` r
# Importing data and removing missing values
data("weather_df")

weather_clean <- weather_df %>%
  drop_na(tmax, tmin, prcp)

# Fitting regression
weather_model <- lm(tmax ~ tmin + prcp, data = weather_clean)

broom::glance(weather_model)
```

    ## # A tibble: 1 × 12
    ##   r.squared adj.r.squared sigma statistic p.value    df logLik    AIC    BIC
    ##       <dbl>         <dbl> <dbl>     <dbl>   <dbl> <dbl>  <dbl>  <dbl>  <dbl>
    ## 1     0.941         0.941  2.73    17245.       0     2 -5259. 10526. 10549.
    ## # ℹ 3 more variables: deviance <dbl>, df.residual <int>, nobs <int>

``` r
broom::tidy(weather_model)
```

    ## # A tibble: 3 × 5
    ##   term        estimate std.error statistic  p.value
    ##   <chr>          <dbl>     <dbl>     <dbl>    <dbl>
    ## 1 (Intercept)  7.78     0.0854       91.0  0       
    ## 2 tmin         1.02     0.00558     182.   0       
    ## 3 prcp        -0.00558  0.000593     -9.41 1.21e-20

``` r
# Bootstrap function
bootstrap_function <- function(data) {

  bootstrap_sample <- data %>%
    slice_sample(n = nrow(data), replace = TRUE)

  bootstrap_model <- lm(tmax ~ tmin + prcp, data = bootstrap_sample)

  r_squared <- broom::glance(bootstrap_model) %>%
    pull(r.squared)

  coefficients <- broom::tidy(bootstrap_model)

  beta_1 <- coefficients %>%
    filter(term == "tmin") %>%
    pull(estimate)

  beta_2 <- coefficients %>%
    filter(term == "prcp") %>%
    pull(estimate)

  beta_ratio <- beta_1 / beta_2

  tibble(
    r_squared = r_squared,
    beta_ratio = beta_ratio
  )
}

# Running 5000 bootstrap samples
bootstrap_results <- map_dfr(
  1:5000,
  ~ bootstrap_function(weather_clean)
)

bootstrap_results
```

    ## # A tibble: 5,000 × 2
    ##    r_squared beta_ratio
    ##        <dbl>      <dbl>
    ##  1     0.941      -205.
    ##  2     0.937      -229.
    ##  3     0.945      -164.
    ##  4     0.942      -167.
    ##  5     0.943      -178.
    ##  6     0.942      -159.
    ##  7     0.939      -176.
    ##  8     0.939      -227.
    ##  9     0.938      -162.
    ## 10     0.935      -201.
    ## # ℹ 4,990 more rows

``` r
# Plotting bootstrap distributions
ggplot(bootstrap_results, aes(x = r_squared)) +
  geom_histogram(bins = 40, fill = "skyblue", color = "white") +
  labs(
    title = "Bootstrap Distribution of R-squared",
    x = "R-squared",
    y = "Count"
  ) +
  theme_minimal()
```

![](p8105_hw6_amy_files/figure-gfm/unnamed-chunk-4-1.png)<!-- -->

The distribution of the 5,000 bootstrap estimates of R-squared is
reasonably symmetric and bell-shaped, with most estimates clustering
around 0.94. The distribution is also relatively narrow, so the
estimated R-squared seems to be fairly consistent across bootstrap
samples. The model explains roughly 94% of the variation in maximum
temperature using minimum temperature and precipitation.

``` r
# Plot: Distribution of the coefficient ratio
ggplot(bootstrap_results, aes(x = beta_ratio)) +
  geom_histogram(bins = 40, fill = "skyblue", color = "white") +
  labs(
    title = "Bootstrap Distribution of Beta 1 / Beta 2",
    x = "Beta 1 / Beta 2",
    y = "Count"
  ) +
  theme_minimal()
```

![](p8105_hw6_amy_files/figure-gfm/unnamed-chunk-5-1.png)<!-- -->

``` r
# Calculating CIs
bootstrap_results %>%
  summarise(
    r_squared_lower = quantile(r_squared, 0.025),
    r_squared_upper = quantile(r_squared, 0.975),
    beta_ratio_lower = quantile(beta_ratio, 0.025),
    beta_ratio_upper = quantile(beta_ratio, 0.975)
  )
```

    ## # A tibble: 1 × 4
    ##   r_squared_lower r_squared_upper beta_ratio_lower beta_ratio_upper
    ##             <dbl>           <dbl>            <dbl>            <dbl>
    ## 1           0.934           0.947            -275.            -125.

The distribution of the coefficient ratio is clustered around -175 with
a left-skew. This implies more variability in the coefficient ratio
across bootstrap samples compared to R-squared.

Overall, the bootstrap distributions suggest that R-squared is
relatively stable across samples, while the ratio of the two regression
coefficients is more variable and less evenly distributed.
