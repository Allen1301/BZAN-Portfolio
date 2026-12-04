BZAN_Gov
================
2026-11-30

### Define Objective

#### - Predict a vehicle’s fuel efficiency (combined MPG) from its specifications to support better vehicle purchasing decisions.

#### - Find which features most affect MPG.

### Data Collection and Understanding

#### - The data comes from FuelEconomy.gov (DOE/EPA), found through Data.gov. It covers vehicles from model years 1984–2026, one row per model configuration, with MPG values from EPA testing.

#### Loading Data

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
vehicles <- read.csv("vehicles.csv", stringsAsFactors = FALSE)
```

#### Number of rows and columns

``` r
dim(vehicles)
```

    ## [1] 50744    84

#### Updating data to focus on primary variables

``` r
vehicles_new <- vehicles %>%
  select(comb08, year, displ, cylinders, trany, drive, VClass, fuelType, atvType, make)
```

#### Structure of the data

``` r
str(vehicles_new)
```

    ## 'data.frame':    50744 obs. of  10 variables:
    ##  $ comb08   : int  21 11 27 11 19 22 25 24 26 25 ...
    ##  $ year     : int  1985 1985 1985 1985 1993 1993 1993 1993 1993 1993 ...
    ##  $ displ    : num  2 4.9 2.2 5.2 2.2 1.8 1.8 1.6 1.6 1.8 ...
    ##  $ cylinders: int  4 12 4 8 4 4 4 4 4 4 ...
    ##  $ trany    : chr  "Manual 5-spd" "Manual 5-spd" "Manual 5-spd" "Automatic 3-spd" ...
    ##  $ drive    : chr  "Rear-Wheel Drive" "Rear-Wheel Drive" "Front-Wheel Drive" "Rear-Wheel Drive" ...
    ##  $ VClass   : chr  "Two Seaters" "Two Seaters" "Subcompact Cars" "Vans" ...
    ##  $ fuelType : chr  "Regular" "Regular" "Regular" "Regular" ...
    ##  $ atvType  : chr  "" "" "" "" ...
    ##  $ make     : chr  "Alfa Romeo" "Ferrari" "Dodge" "Dodge" ...

#### Data Summary

``` r
summary(vehicles_new)
```

    ##      comb08            year          displ         cylinders     
    ##  Min.   :  7.00   Min.   :1984   Min.   :0.000   Min.   : 2.000  
    ##  1st Qu.: 17.00   1st Qu.:1993   1st Qu.:2.100   1st Qu.: 4.000  
    ##  Median : 20.00   Median :2007   Median :3.000   Median : 6.000  
    ##  Mean   : 23.23   Mean   :2006   Mean   :3.261   Mean   : 5.689  
    ##  3rd Qu.: 24.00   3rd Qu.:2017   3rd Qu.:4.100   3rd Qu.: 6.000  
    ##  Max.   :146.00   Max.   :2027   Max.   :8.400   Max.   :16.000  
    ##                                  NAs    :1739    NAs    :1741    
    ##        trany             drive             VClass           fuelType    
    ##  Length   :50744   Length   :50744   Length   :50744   Length   :50744  
    ##  N.unique :   41   N.unique :    8   N.unique :   35   N.unique :   16  
    ##  N.blank  :   11   N.blank  : 1186   N.blank  :    0   N.blank  :    0  
    ##  Min.nchar:    0   Min.nchar:    0   Min.nchar:    4   Min.nchar:    3  
    ##  Max.nchar:   32   Max.nchar:   26   Max.nchar:   34   Max.nchar:   27  
    ##                                                                         
    ##                                                                         
    ##       atvType             make      
    ##  Length   :50744   Length   :50744  
    ##  N.unique :   11   N.unique :  146  
    ##  N.blank  :43708   N.blank  :    0  
    ##  Min.nchar:    0   Min.nchar:    3  
    ##  Max.nchar:   14   Max.nchar:   34  
    ##                                     
    ## 

#### Missing Values

``` r
colSums(is.na(vehicles_new) | vehicles_new == "")
```

    ##    comb08      year     displ cylinders     trany     drive    VClass  fuelType 
    ##         0         0      1739      1741        11      1186         0         0 
    ##   atvType      make 
    ##     43708         0

### Data Cleaning and Preparation

#### Removing electric and plug-in hybrids

``` r
vehicles_clean <- vehicles_new %>% filter(!atvType %in% c("EV", "Plug-in Hybrid"), fuelType != "Electricity")
```

#### Remove missing values and duplicates

``` r
vehicles_clean <- vehicles_clean %>% filter(!is.na(displ), !is.na(cylinders), drive != "", trany != "") %>%
distinct()
```

#### Simplify categories

``` r
vehicles_clean <- vehicles_clean %>%
  mutate(
    transmission = ifelse(grepl("Automatic", trany), "Automatic", "Manual"),
    drive = case_when(
      grepl("Front", drive) ~ "FWD",
      grepl("Rear", drive) ~ "RWD",
      TRUE ~ "AWD/4WD"
    ),
    vehicle_class = case_when(
      grepl("Pickup", VClass) ~ "Pickup",
      grepl("Sport Utility", VClass) ~ "SUV",
      grepl("Van", VClass) ~ "Van",
      grepl("Special Purpose", VClass) ~ "Other",
      TRUE ~ "Car"
    ),
    fuel = case_when(
      grepl("Premium", fuelType) ~ "Premium",
      grepl("Regular", fuelType) ~ "Regular",
      grepl("Diesel", fuelType) ~ "Diesel",
      TRUE ~ "Other"
    ),
    hybrid = ifelse(atvType %in% "Hybrid", "Yes", "No")
  )
```

#### Keep modeling variables and convert to factors

``` r
vehicles_clean <- vehicles_clean %>%
  select(comb08, year, displ, cylinders, transmission, drive,
         vehicle_class, fuel, hybrid) %>%
  mutate(across(c(transmission, drive, vehicle_class, fuel, hybrid), as.factor))
```

#### New number of rows and columns

``` r
dim(vehicles_clean)
```

    ## [1] 40062     9

#### New summary

``` r
summary(vehicles_clean)
```

    ##      comb08           year          displ         cylinders     
    ##  Min.   : 7.00   Min.   :1984   Min.   :0.900   Min.   : 2.000  
    ##  1st Qu.:17.00   1st Qu.:1994   1st Qu.:2.000   1st Qu.: 4.000  
    ##  Median :20.00   Median :2006   Median :3.000   Median : 6.000  
    ##  Mean   :20.92   Mean   :2005   Mean   :3.214   Mean   : 5.626  
    ##  3rd Qu.:24.00   3rd Qu.:2016   3rd Qu.:4.000   3rd Qu.: 6.000  
    ##  Max.   :59.00   Max.   :2027   Max.   :8.400   Max.   :16.000  
    ##     transmission       drive       vehicle_class       fuel       hybrid     
    ##  Automatic:29088   AWD/4WD:13220   Car   :23116   Diesel :  944   No :38312  
    ##  Manual   :10974   FWD    :14074   Other : 2141   Other  : 1448   Yes: 1750  
    ##                    RWD    :12768   Pickup: 5645   Premium:12523              
    ##                                    SUV   : 7731   Regular:25147              
    ##                                    Van   : 1429                              
    ## 

### Rechecking missing values

``` r
colSums(is.na(vehicles_clean))
```

    ##        comb08          year         displ     cylinders  transmission 
    ##             0             0             0             0             0 
    ##         drive vehicle_class          fuel        hybrid 
    ##             0             0             0             0

### Exploratory Data Analysis

#### Combined MPG Distributuin

``` r
ggplot(vehicles_clean, aes(x = comb08)) +
  geom_histogram(binwidth = 2, fill = "steelblue", color = "white") +
  labs(title = "Distribution of Combined MPG", x = "Combined MPG", y = "Count")
```

![](BZAN_Gov_files/figure-gfm/unnamed-chunk-14-1.png)<!-- -->

#### Combined MPG vs Engine Size

``` r
ggplot(vehicles_clean, aes(x = displ, y = comb08)) +
  geom_point(alpha = 0.2, color = "steelblue") +
  labs(title = "MPG vs. Engine Size", x = "Engine Size (L)", y = "Combined MPG")
```

![](BZAN_Gov_files/figure-gfm/unnamed-chunk-15-1.png)<!-- -->

#### MPG by vehicale class and hybrid status

``` r
ggplot(vehicles_clean, aes(x = vehicle_class, y = comb08, fill = hybrid)) +
  geom_boxplot() +
  labs(title = "MPG by Vehicle Class and Hybrid Status", x = "Vehicle Class", y = "Combined MPG")
```

![](BZAN_Gov_files/figure-gfm/unnamed-chunk-16-1.png)<!-- -->

#### Correlation matrix

``` r
cor(vehicles_clean %>% select(comb08, year, displ, cylinders))
```

    ##               comb08         year       displ    cylinders
    ## comb08     1.0000000  0.296262576 -0.70672169 -0.670148453
    ## year       0.2962626  1.000000000 -0.02095981  0.002297775
    ## displ     -0.7067217 -0.020959812  1.00000000  0.905560587
    ## cylinders -0.6701485  0.002297775  0.90556059  1.000000000

##### Engine size and cylinders have strong negative correlations with MPG.

### Data Modeling and Analysis

#### - We will be using 2 models to predict combined MPG- Multiple Linear Regression and Random Forest

#### Setting seed

``` r
library(randomForest)
```

    ## randomForest 4.7-1.2

    ## Type rfNews() to see new features/changes/bug fixes.

    ## 
    ## Attaching package: 'randomForest'

    ## The following object is masked from 'package:dplyr':
    ## 
    ##     combine

    ## The following object is masked from 'package:ggplot2':
    ## 
    ##     margin

``` r
set.seed(123)
train_index <- sample(nrow(vehicles_clean), 0.8 * nrow(vehicles_clean))
train <- vehicles_clean[train_index, ]
test  <- vehicles_clean[-train_index, ]
```

#### Linear Model

``` r
lm_model <- lm(comb08 ~ ., data = train)
summary(lm_model)
```

    ## 
    ## Call:
    ## lm(formula = comb08 ~ ., data = train)
    ## 
    ## Residuals:
    ##      Min       1Q   Median       3Q      Max 
    ## -14.2868  -1.6270  -0.1029   1.4106  22.4643 
    ## 
    ## Coefficients:
    ##                       Estimate Std. Error t value Pr(>|t|)    
    ## (Intercept)         -2.482e+02  3.135e+00  -79.18   <2e-16 ***
    ## year                 1.412e-01  1.559e-03   90.58   <2e-16 ***
    ## displ               -1.400e+00  3.150e-02  -44.44   <2e-16 ***
    ## cylinders           -7.183e-01  2.272e-02  -31.61   <2e-16 ***
    ## transmissionManual   5.004e-01  3.816e-02   13.12   <2e-16 ***
    ## driveFWD             2.311e+00  4.788e-02   48.27   <2e-16 ***
    ## driveRWD             7.103e-01  4.190e-02   16.95   <2e-16 ***
    ## vehicle_classOther  -2.639e+00  7.699e-02  -34.28   <2e-16 ***
    ## vehicle_classPickup -2.519e+00  5.897e-02  -42.71   <2e-16 ***
    ## vehicle_classSUV    -2.340e+00  4.851e-02  -48.23   <2e-16 ***
    ## vehicle_classVan    -2.529e+00  9.472e-02  -26.69   <2e-16 ***
    ## fuelOther           -5.900e+00  1.329e-01  -44.39   <2e-16 ***
    ## fuelPremium         -7.334e+00  1.099e-01  -66.74   <2e-16 ***
    ## fuelRegular         -5.601e+00  1.047e-01  -53.48   <2e-16 ***
    ## hybridYes            7.740e+00  7.946e-02   97.41   <2e-16 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Residual standard error: 2.789 on 32034 degrees of freedom
    ## Multiple R-squared:  0.7591, Adjusted R-squared:  0.759 
    ## F-statistic:  7209 on 14 and 32034 DF,  p-value: < 2.2e-16

``` r
lm_pred <- predict(lm_model, test)
```

#### Random Forest

``` r
rf_model <- randomForest(comb08 ~ ., data = train, ntree = 100, importance = TRUE)
rf_model
```

    ## 
    ## Call:
    ##  randomForest(formula = comb08 ~ ., data = train, ntree = 100,      importance = TRUE) 
    ##                Type of random forest: regression
    ##                      Number of trees: 100
    ## No. of variables tried at each split: 2
    ## 
    ##           Mean of squared residuals: 3.253277
    ##                     % Var explained: 89.92

``` r
rf_pred <- predict(rf_model, test)
```

#### Results

``` r
metrics <- function(actual, predicted) {
  c(RMSE = sqrt(mean((actual - predicted)^2)),
    MAE  = mean(abs(actual - predicted)),
    R2   = 1 - sum((actual - predicted)^2) / sum((actual - mean(actual))^2))
}

results <- rbind(
  "Linear Regression" = metrics(test$comb08, lm_pred),
  "Random Forest"     = metrics(test$comb08, rf_pred)
)
round(results, 3)
```

    ##                    RMSE   MAE    R2
    ## Linear Regression 2.822 2.023 0.751
    ## Random Forest     1.805 1.288 0.898

##### Based on our current resuts, it looks like the random forest will be a better fit overall due to the higher R-square and the lower RMSE and MAE when compared to the linear regression model.

### Visualization and Reporting

``` r
plot_data <- data.frame(
  actual    = rep(test$comb08, 2),
  predicted = c(lm_pred, rf_pred),
  model     = rep(c("Linear Regression", "Random Forest"), each = nrow(test))
)

ggplot(plot_data, aes(x = actual, y = predicted)) +
  geom_point(alpha = 0.2, color = "steelblue") +
  geom_abline(color = "red") +
  facet_wrap(~ model) +
  labs(x = "Actual MPG", y = "Predicted MPG")
```

![](BZAN_Gov_files/figure-gfm/unnamed-chunk-22-1.png)<!-- -->

``` r
varImpPlot(rf_model, type = 1, main = "Variable Importance")
```

![](BZAN_Gov_files/figure-gfm/unnamed-chunk-23-1.png)<!-- -->

##### From our results, we can see that the random forest’s prediciton sits a little closer to the line, which confirms it is a more accurate model. Factors such as engine size, hybrid status and cylinders matter most for predicting MPG.

### Insights and Recommendations

#### Insights: Engine size has the biggest effect on MPG and hybrids are much more efficient than conventional vehicles. Cars generally get the highest MPG and pickups and vans the lowest. The random forest predicted MPG more accurately while the linear regression was easier to interpret in my opinion.

#### Recommendations:

#### - I would prioritize hybrids and smaller engines and only use pickups and vans only when the job requires them.

#### - I would also use the random forest to estimate MPG before buying a vehicle.

### References

#### - U.S. Department of Energy & U.S. Environmental Protection Agency. (2026). Fuel economy data: All model years (1984–2026) \[Data set\]. FuelEconomy.gov. Retrieved November 29, 2026, from <https://www.fueleconomy.gov/feg/download.shtml>

#### - Anthropic. (2026). Claude (Opus 5.5) \[Large language model\]. <https://claude.ai>
