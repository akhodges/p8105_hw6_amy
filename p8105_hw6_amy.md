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

#### Title

``` r
data("weather_df")
```
