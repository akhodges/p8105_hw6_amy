Data Science: Homework 6
================
Amy Hodges
~ November 30th, 2026

### Problem 1: Homicides in U.S. Cities

#### Data Cleaning & Overview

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
    disposition = as.factor(disposition),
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
    reported_day = as.numeric(reported_day)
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

#### Baltimore: Odds of Solving Male vs. Female Homicides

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

#### All Cities: Odds of Solving Male vs. Female Homicides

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

# Unnesting and filtering results for plot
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

The plot shows that the odds ratio for solving homicides of male versus
female victims varies across cities. In most cities, the odds ratio is
below 1, suggesting that homicides of male victims have lower odds of
being solved compared with female victims, adjusting for victim age and
race. A few cities have odds ratios above 1, suggesting higher odds of
solving male-victim homicides. That being said, the confidence intervals
for most cities include 1, so it is not clear if there is a true
difference in odds of solving between male- and female-victim homicides
in those cities.

### Problem 2: Central Park Weather

#### Data Cleaning & Overview

``` r
# Importing data and removing missing values
data("weather_df")

weather_clean <- weather_df %>%
  drop_na(tmax, tmin, prcp)

glimpse(weather_clean)
```

    ## Rows: 2,171
    ## Columns: 6
    ## $ name <chr> "CentralPark_NY", "CentralPark_NY", "CentralPark_NY", "CentralPar…
    ## $ id   <chr> "USW00094728", "USW00094728", "USW00094728", "USW00094728", "USW0…
    ## $ date <date> 2021-01-01, 2021-01-02, 2021-01-03, 2021-01-04, 2021-01-05, 2021…
    ## $ prcp <dbl> 157, 13, 56, 5, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 97, 198, 0, 0, 0, 5…
    ## $ tmax <dbl> 4.4, 10.6, 3.3, 6.1, 5.6, 5.0, 5.0, 2.8, 2.8, 5.0, 2.8, 6.7, 6.1,…
    ## $ tmin <dbl> 0.6, 2.2, 1.1, 1.7, 2.2, 1.1, -1.0, -2.7, -4.3, -1.6, -2.1, 0.6, …

This dataset provides information about weather in Central Park,
featuring a total of 2171 observations across 6 variables, including
date, maximum temperature, minimum temperature, and precipitation. Each
observation in this dataset represents weather data on a single calendar
date.

#### Predicting Tmax using Tmin and Precipitation: R-Squared Bootstrapping

``` r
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
  geom_histogram(bins = 40, fill = "palegreen3", color = "white") +
  labs(
    title = "Bootstrap Distribution of R-Squared",
    x = "R-Squared",
    y = "Count"
  ) +
  theme_minimal()
```

![](p8105_hw6_amy_files/figure-gfm/unnamed-chunk-5-1.png)<!-- -->

The distribution of the 5,000 bootstrap estimates of R-squared is
reasonably symmetric and bell-shaped, with most estimates clustering
around 0.94. The distribution is also relatively narrow, so the
estimated R-squared seems to be fairly consistent across bootstrap
samples. The model explains roughly 94% of the variation in maximum
temperature using minimum temperature and precipitation.

#### Predicting Tmax using Tmin and Precipitation: Regression Coefficient Ratio Bootstrapping

``` r
# Plot: Distribution of the regression coefficient ratio
ggplot(bootstrap_results, aes(x = beta_ratio)) +
  geom_histogram(bins = 40, fill = "seagreen", color = "white") +
  labs(
    title = "Bootstrap Distribution of Regression Coefficient Ratio",
    x = "Beta 1 / Beta 2",
    y = "Count"
  ) +
  theme_minimal()
```

![](p8105_hw6_amy_files/figure-gfm/unnamed-chunk-6-1.png)<!-- -->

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
a left skew. This suggests more variability in the coefficient ratio
across bootstrap samples compared to R-squared. This implies that the
effects of minimum temperature and precipitation on maximum temperature
are less dependable than the model’s overall explanatory ability.

### Problem 3: Birthweight Regression Models

#### Data Cleaning & Overview

``` r
# Importing the data
birthweight_raw <- read_csv("data/birthweight.csv")

# Cleaning variable names and changing variable types
birthweight_clean <- birthweight_raw %>%
  rename(
    baby_sex = babysex,
    head_circumference = bhead,
    birth_length = blength,
    birthweight = bwt,
    delivery_weight = delwt,
    family_income = fincome,
    father_race = frace,
    gestational_age = gaweeks,
    malformation = malform,
    maternal_menarche_age = menarche,
    maternal_height = mheight,
    maternal_age = momage,
    mother_race = mrace,
    parity = parity,
    previous_low_birthweight = pnumlbw,
    previous_small_for_gestational_age = pnumsga,
    pre_pregnancy_bmi = ppbmi,
    pre_pregnancy_weight = ppwt,
    maternal_smoking = smoken,
    maternal_weight_gain = wtgain
    ) %>%
  mutate(
    baby_sex = factor(
      baby_sex,
      levels = c(1, 2),
      labels = c("Male", "Female")
      ),
    malformation = factor(
      malformation,
      levels = c(0, 1),
      labels = c("Absent", "Present")
      ),
    father_race = factor(father_race),
    mother_race = factor(mother_race)
    )

# Checking cleaned data
glimpse(birthweight_clean)
```

    ## Rows: 4,342
    ## Columns: 20
    ## $ baby_sex                           <fct> Female, Male, Female, Male, Female,…
    ## $ head_circumference                 <dbl> 34, 34, 36, 34, 34, 33, 33, 33, 36,…
    ## $ birth_length                       <dbl> 51, 48, 50, 52, 52, 52, 46, 49, 52,…
    ## $ birthweight                        <dbl> 3629, 3062, 3345, 3062, 3374, 3374,…
    ## $ delivery_weight                    <dbl> 177, 156, 148, 157, 156, 129, 126, …
    ## $ family_income                      <dbl> 35, 65, 85, 55, 5, 55, 96, 5, 85, 7…
    ## $ father_race                        <fct> 1, 2, 1, 1, 1, 1, 2, 1, 1, 2, 1, 1,…
    ## $ gestational_age                    <dbl> 39.9, 25.9, 39.9, 40.0, 41.6, 40.7,…
    ## $ malformation                       <fct> Absent, Absent, Absent, Absent, Abs…
    ## $ maternal_menarche_age              <dbl> 13, 14, 12, 14, 13, 12, 14, 12, 11,…
    ## $ maternal_height                    <dbl> 63, 65, 64, 64, 66, 66, 72, 62, 61,…
    ## $ maternal_age                       <dbl> 36, 25, 29, 18, 20, 23, 29, 19, 13,…
    ## $ mother_race                        <fct> 1, 2, 1, 1, 1, 1, 2, 1, 1, 2, 1, 1,…
    ## $ parity                             <dbl> 3, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,…
    ## $ previous_low_birthweight           <dbl> 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,…
    ## $ previous_small_for_gestational_age <dbl> 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,…
    ## $ pre_pregnancy_bmi                  <dbl> 26.27184, 21.34485, 23.56517, 21.84…
    ## $ pre_pregnancy_weight               <dbl> 148, 128, 137, 127, 130, 115, 105, …
    ## $ maternal_smoking                   <dbl> 0.000, 0.000, 1.000, 10.000, 1.000,…
    ## $ maternal_weight_gain               <dbl> 29, 28, 11, 30, 26, 14, 21, 21, 41,…

``` r
# Checking for missing data
birthweight_clean %>%
  summarise(
    across(everything(), ~ sum(is.na(.)))
  )
```

    ## # A tibble: 1 × 20
    ##   baby_sex head_circumference birth_length birthweight delivery_weight
    ##      <int>              <int>        <int>       <int>           <int>
    ## 1        0                  0            0           0               0
    ## # ℹ 15 more variables: family_income <int>, father_race <int>,
    ## #   gestational_age <int>, malformation <int>, maternal_menarche_age <int>,
    ## #   maternal_height <int>, maternal_age <int>, mother_race <int>, parity <int>,
    ## #   previous_low_birthweight <int>, previous_small_for_gestational_age <int>,
    ## #   pre_pregnancy_bmi <int>, pre_pregnancy_weight <int>,
    ## #   maternal_smoking <int>, maternal_weight_gain <int>

This dataset contains information on birthweight and maternal and infant
characteristics, including a total of 4342 observations across 20
variables. Each observation represents a single child and includes
information about the child (sex, head circumference, length, and
birthweight), pregnancy (gestational age, malformations, and maternal
smoking), and mother (age, race, height, weight, BMI, income, and
previous birth history). The dataset contains no missing values.

#### Proposed Regression Model for Predicting Birthweight

``` r
# Proposed regression model
birthweight_model <- lm(
  birthweight ~ head_circumference + birth_length + baby_sex + gestational_age +
    maternal_smoking + maternal_weight_gain + pre_pregnancy_bmi + maternal_age + parity + mother_race,
  data = birthweight_clean
)

# Checking model output
broom::tidy(birthweight_model)
```

    ## # A tibble: 13 × 5
    ##    term                 estimate std.error statistic   p.value
    ##    <chr>                   <dbl>     <dbl>     <dbl>     <dbl>
    ##  1 (Intercept)          -5782.     103.       -56.3  0        
    ##  2 head_circumference     132.       3.47      38.1  6.07e-274
    ##  3 birth_length            76.5      2.02      37.9  7.10e-272
    ##  4 baby_sexFemale          31.4      8.51       3.70 2.22e-  4
    ##  5 gestational_age         11.3      1.47       7.70 1.71e- 14
    ##  6 maternal_smoking        -4.62     0.588     -7.85 5.22e- 15
    ##  7 maternal_weight_gain     4.13     0.396     10.4  4.07e- 25
    ##  8 pre_pregnancy_bmi        6.86     1.34       5.11 3.40e-  7
    ##  9 maternal_age             1.80     1.17       1.54 1.24e-  1
    ## 10 parity                  87.1     40.7        2.14 3.23e-  2
    ## 11 mother_race2          -143.       9.80     -14.6  5.14e- 47
    ## 12 mother_race3          -104.      42.8       -2.43 1.52e-  2
    ## 13 mother_race4          -135.      18.9       -7.15 1.03e- 12

``` r
broom::glance(birthweight_model)
```

    ## # A tibble: 1 × 12
    ##   r.squared adj.r.squared sigma statistic p.value    df  logLik    AIC    BIC
    ##       <dbl>         <dbl> <dbl>     <dbl>   <dbl> <dbl>   <dbl>  <dbl>  <dbl>
    ## 1     0.714         0.713  274.      902.       0    12 -30529. 61086. 61176.
    ## # ℹ 3 more variables: deviance <dbl>, df.residual <int>, nobs <int>

For the proposed regression model, I chose factors that have been shown
in the literature to be associated with infant birthweight. My proposed
model included infant head circumference, length, and sex, as well as
gestational age, maternal smoking, weight gain during pregnancy,
pre-pregnancy BMI, maternal age, parity, and maternal race. I used a
multiple linear regression model to look at the relationships between
these factors and birthweight while accounting for the other variables
in the model.

``` r
# Predictions and residuals
birthweight_residuals <- birthweight_clean %>%
  add_predictions(birthweight_model) %>%
  add_residuals(birthweight_model)

# Plot: Residuals vs. fitted values
ggplot(birthweight_residuals, aes(x = pred, y = resid)) +
  geom_point(alpha = 0.4, color = "skyblue") +
  geom_hline(yintercept = 0, linetype = "dashed", color = "skyblue4") +
  labs(
    title = "Residuals vs. Fitted Values",
    x = "Fitted Values",
    y = "Residuals"
  ) +
  theme_minimal()
```

![](p8105_hw6_amy_files/figure-gfm/unnamed-chunk-9-1.png)<!-- -->

The residuals vs. fitted values plot shows that most residuals are
clustered around zero, suggesting that the model generally predicts
birthweight reasonably well. The spread of residuals is not completely
uniform, but there is not any strong curved pattern seen. Several
observations have larger residuals, suggesting that the model does not
predict birthweight equally well for every observation. Overall, the
plot implies a reasonably appropriate model for predicting birthweight
outcomes.

#### Cross-Validation and RMSE

``` r
# Cross validation samples
cv_df <- crossv_mc(birthweight_clean, 100) %>%
  mutate(
    train = map(train, as_tibble),
    test = map(test, as_tibble)
  )

# Fitting all three models to training sample
cv_df <- cv_df %>%
  mutate(
    model_proposed = map(
      train,
      ~ lm(
        birthweight ~ head_circumference + birth_length + baby_sex + gestational_age +
          maternal_smoking + maternal_weight_gain + pre_pregnancy_bmi + maternal_age + parity + mother_race,
        data = .x
      )
    ),

    model_length_ga = map(
      train,
      ~ lm(birthweight ~ birth_length + gestational_age, data = .x)
    ),

    model_interactions = map(
      train,
      ~ lm(birthweight ~ head_circumference * birth_length * baby_sex, data = .x)
    )
  )

# Calculating root mean square error
 cv_df <- cv_df %>%
  mutate(
    rmse_proposed = map2_dbl(
      model_proposed, test, rmse
    ),

    rmse_length_ga = map2_dbl(
      model_length_ga, test, rmse
    ),

    rmse_interactions = map2_dbl(
      model_interactions, test, rmse
    )
  )

# Comparing three models
 cv_results <- cv_df %>%
  summarise(
    proposed = mean(rmse_proposed),
    length_ga = mean(rmse_length_ga),
    interactions = mean(rmse_interactions)
  ) %>%
  pivot_longer(
    everything(),
    names_to = "model",
    values_to = "mean_rmse"
  )

cv_results
```

    ## # A tibble: 3 × 2
    ##   model        mean_rmse
    ##   <chr>            <dbl>
    ## 1 proposed          274.
    ## 2 length_ga         333.
    ## 3 interactions      289.

Based on the results of the cross-validation, my proposed regression
model seems to have the best predictive value, with an average root mean
square error (RMSE) of 274.54 grams. The model using length and
gestational age had the highest RMSE (331.69 grams), while the model
using head circumference, length, sex, and their interaction had an RMSE
of 288.02 grams. These results suggest that including additional
maternal and pregnancy-related predictors improve the model’s ability to
predict infant birthweight.
