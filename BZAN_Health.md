BZAN_Health
================
2026-11-30

### Define Objective

#### - Predict heart disease from 13 routine clinical measurements

``` r
library(tidyverse)   
```

    ## ── Attaching core tidyverse packages ──────────────────────── tidyverse 2.0.0 ──
    ## ✔ dplyr     1.2.1     ✔ readr     2.2.0
    ## ✔ forcats   1.0.1     ✔ stringr   1.6.0
    ## ✔ ggplot2   4.0.4     ✔ tibble    3.3.1
    ## ✔ lubridate 1.9.5     ✔ tidyr     1.3.2
    ## ✔ purrr     1.2.2     
    ## ── Conflicts ────────────────────────────────────────── tidyverse_conflicts() ──
    ## ✖ dplyr::filter() masks stats::filter()
    ## ✖ dplyr::lag()    masks stats::lag()
    ## ℹ Use the conflicted package (<http://conflicted.r-lib.org/>) to force all conflicts to become errors

``` r
library(tidymodels)
```

    ## ── Attaching packages ────────────────────────────────────── tidymodels 1.5.0 ──
    ## ✔ broom        1.0.13     ✔ rsample      1.3.2 
    ## ✔ dials        1.4.5      ✔ tailor       0.1.0 
    ## ✔ infer        1.1.0      ✔ tune         2.1.0 
    ## ✔ modeldata    1.6.0      ✔ workflows    1.3.0 
    ## ✔ parsnip      1.7.0      ✔ workflowsets 1.1.1 
    ## ✔ recipes      1.4.0      ✔ yardstick    1.5.0 
    ## ── Conflicts ───────────────────────────────────────── tidymodels_conflicts() ──
    ## ✖ scales::discard() masks purrr::discard()
    ## ✖ dplyr::filter()   masks stats::filter()
    ## ✖ recipes::fixed()  masks stringr::fixed()
    ## ✖ dplyr::lag()      masks stats::lag()
    ## ✖ yardstick::spec() masks readr::spec()
    ## ✖ recipes::step()   masks stats::step()

``` r
library(ranger) 
library(corrplot)
```

    ## corrplot 0.95 loaded

``` r
set.seed(42)
```

### Data Collection and Understanding

#### Loading the Data

``` r
heart_raw <- read.table("heart.dat", header = FALSE, sep = "")
```

``` r
colnames(heart_raw) <- c("age", "sex", "chest_pain", "resting_bp", "cholesterol",
                         "fasting_bs", "rest_ecg", "max_hr", "exercise_angina",
                         "st_depression", "st_slope", "major_vessels", "thal",
                         "disease")
```

#### Number of rows and columns

``` r
dim(heart_raw)
```

    ## [1] 270  14

#### First few rows

``` r
head(heart_raw)
```

    ##   age sex chest_pain resting_bp cholesterol fasting_bs rest_ecg max_hr
    ## 1  70   1          4        130         322          0        2    109
    ## 2  67   0          3        115         564          0        2    160
    ## 3  57   1          2        124         261          0        0    141
    ## 4  64   1          4        128         263          0        0    105
    ## 5  74   0          2        120         269          0        2    121
    ## 6  65   1          4        120         177          0        0    140
    ##   exercise_angina st_depression st_slope major_vessels thal disease
    ## 1               0           2.4        2             3    3       2
    ## 2               0           1.6        2             0    7       1
    ## 3               0           0.3        1             0    7       2
    ## 4               1           0.2        2             1    7       1
    ## 5               1           0.2        1             1    3       1
    ## 6               0           0.4        1             0    7       1

#### Structure of the data

``` r
str(heart_raw)
```

    ## 'data.frame':    270 obs. of  14 variables:
    ##  $ age            : num  70 67 57 64 74 65 56 59 60 63 ...
    ##  $ sex            : num  1 0 1 1 0 1 1 1 1 0 ...
    ##  $ chest_pain     : num  4 3 2 4 2 4 3 4 4 4 ...
    ##  $ resting_bp     : num  130 115 124 128 120 120 130 110 140 150 ...
    ##  $ cholesterol    : num  322 564 261 263 269 177 256 239 293 407 ...
    ##  $ fasting_bs     : num  0 0 0 0 0 0 1 0 0 0 ...
    ##  $ rest_ecg       : num  2 2 0 0 2 0 2 2 2 2 ...
    ##  $ max_hr         : num  109 160 141 105 121 140 142 142 170 154 ...
    ##  $ exercise_angina: num  0 0 0 1 1 0 1 1 0 0 ...
    ##  $ st_depression  : num  2.4 1.6 0.3 0.2 0.2 0.4 0.6 1.2 1.2 4 ...
    ##  $ st_slope       : num  2 2 1 2 1 1 2 2 2 2 ...
    ##  $ major_vessels  : num  3 0 0 1 1 0 1 1 2 3 ...
    ##  $ thal           : num  3 7 7 7 3 7 6 7 7 7 ...
    ##  $ disease        : int  2 1 2 1 1 1 2 2 2 2 ...

### Data Cleaning and Preparation

#### Missing values

``` r
colSums(is.na(heart_raw))
```

    ##             age             sex      chest_pain      resting_bp     cholesterol 
    ##               0               0               0               0               0 
    ##      fasting_bs        rest_ecg          max_hr exercise_angina   st_depression 
    ##               0               0               0               0               0 
    ##        st_slope   major_vessels            thal         disease 
    ##               0               0               0               0

#### Duplicates

``` r
sum(duplicated(heart_raw))
```

    ## [1] 0

``` r
heart_raw <- heart_raw %>%
  mutate(
    disease = factor(disease, levels = c(2, 1), labels = c("Yes", "No")),
    across(c(sex, chest_pain, fasting_bs, rest_ecg, exercise_angina, st_slope, thal), as.factor)
  )
```

#### Train/test split

``` r
set.seed(42)
split <- initial_split(heart_raw, prop = 0.75, strata = disease)
train <- training(split)
test  <- testing(split)
```

### Exploratory Data Analysis

#### Class balance

``` r
ggplot(heart_raw, aes(disease, fill = disease)) +
  geom_bar() +
  labs(title = "Heart Disease Class Balance", x = "Heart disease", y = "Count")
```

![](BZAN_Health_files/figure-gfm/unnamed-chunk-12-1.png)<!-- -->

#### Numeric variables by disease status

``` r
heart_raw %>%
  select(disease, age, resting_bp, cholesterol, max_hr, st_depression, major_vessels) %>%
  pivot_longer(-disease) %>%
  ggplot(aes(disease, value, fill = disease)) +
  geom_boxplot() +
  facet_wrap(~ name, scales = "free_y") +
  labs(title = "Numeric Variables by Heart Disease Status", x = NULL, y = NULL)
```

![](BZAN_Health_files/figure-gfm/unnamed-chunk-13-1.png)<!-- -->

#### Categorical variables by disease status

``` r
heart_raw %>%
  select(disease, sex, chest_pain, fasting_bs, rest_ecg, exercise_angina, st_slope, thal) %>%
  pivot_longer(-disease) %>%
  ggplot(aes(value, fill = disease)) +
  geom_bar(position = "fill") +
  facet_wrap(~ name, scales = "free_x") +
  labs(title = "Share with Heart Disease by Category", x = NULL, y = "Proportion")
```

![](BZAN_Health_files/figure-gfm/unnamed-chunk-14-1.png)<!-- -->

#### Data Modeling and Analysis

#### Preprocessing data

``` r
rec <- recipe(disease ~ ., data = train) %>% step_dummy(all_nominal_predictors())
```

#### Training Logistic and Random Forest models

``` r
lr_fit <- workflow(rec, logistic_reg()) %>% fit(train)
rf_fit <- workflow(rec, rand_forest(mode = "classification")) %>% fit(train)
```

#### Predicting on test set

``` r
lr_pred <- augment(lr_fit, test)
rf_pred <- augment(rf_fit, test)
```

#### Evaluating and comparing models

``` r
eval_metrics <- metric_set(yardstick::accuracy, yardstick::sensitivity,
                           yardstick::specificity, yardstick::roc_auc)
```

#### Logistic model evaluation

``` r
eval_metrics(lr_pred, truth = disease, estimate = .pred_class, .pred_Yes)
```

    ## # A tibble: 4 × 3
    ##   .metric     .estimator .estimate
    ##   <chr>       <chr>          <dbl>
    ## 1 accuracy    binary         0.838
    ## 2 sensitivity binary         0.8  
    ## 3 specificity binary         0.868
    ## 4 roc_auc     binary         0.905

#### Random Forest model evaluation

``` r
eval_metrics(rf_pred, truth = disease, estimate = .pred_class, .pred_Yes)
```

    ## # A tibble: 4 × 3
    ##   .metric     .estimator .estimate
    ##   <chr>       <chr>          <dbl>
    ## 1 accuracy    binary         0.853
    ## 2 sensitivity binary         0.9  
    ## 3 specificity binary         0.816
    ## 4 roc_auc     binary         0.95

### Both models were evaluated on the test set. Logistic Regression (ROC-AUC .90, sensitivity .80) and Random Forest (ROC-AUC .95 , sensitivity .90) performed similarly. The Logistic Regression is preferred because it is simpler and easier to interpret.

### Visualization & Reporting

#### ROC curves

``` r
bind_rows(`Logistic Regression` = lr_pred, `Random Forest` = rf_pred, .id = "model") %>%
  group_by(model) %>%
  yardstick::roc_curve(disease, .pred_Yes) %>%
  autoplot()
```

![](BZAN_Health_files/figure-gfm/unnamed-chunk-21-1.png)<!-- -->

#### Confusion matrix (Logistic)

``` r
autoplot(yardstick::conf_mat(lr_pred, truth = disease, estimate = .pred_class), type = "heatmap") +
  labs(title = "Logistic Regression")
```

![](BZAN_Health_files/figure-gfm/unnamed-chunk-22-1.png)<!-- -->

#### Confusion matrix (Random Forest)

``` r
autoplot(yardstick::conf_mat(rf_pred, truth = disease, estimate = .pred_class), type = "heatmap") +
  labs(title = "Random Forest")
```

![](BZAN_Health_files/figure-gfm/unnamed-chunk-23-1.png)<!-- -->

#### Most important predictors

``` r
tidy(lr_fit) %>%
  filter(term != "(Intercept)") %>%
  ggplot(aes(abs(estimate), reorder(term, abs(estimate)))) +
  geom_col() +
  labs(x = "Importance (|coefficient|)", y = NULL)
```

![](BZAN_Health_files/figure-gfm/unnamed-chunk-24-1.png)<!-- -->

### Insights and Recommendations

#### - Both models predicted heart disease well on the test set. Their performance was similar, so the simpler, interpretable model is the better choice. The strongest predictors were chest pain type, thallium test result and number of major vessels which matches clinical knowledge.

#### - Use Logistic Regression as a decision-support tool to flag patients for further cardiac testing.

#### - Validate the model on larger, current patient data before using it in practice.

### References:

#### - Anthropic. (2026). Claude (Opus 5.5 version) \[Large language model\]. <https://claude.ai>

#### - UCI Machine Learning Repository. (n.d.). Statlog (Heart) \[Dataset\]. <https://doi.org/10.24432/C57303>
