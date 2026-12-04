BZAN_WineQuality
================
2026-10-09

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

# Problem Definition and Business Understanding:

#### - For the purpose of this project, only red wine will be selected from the Vinho Verde wine brand. The data was retrieved through UCI’s Machine Learning Repository under the Wine Quality dataset.

#### - The business question to be answered during this study will be- What properties affect red wine’s quality score and by how much? The target variable will be Quality and I will be testing what predictive variables affect it the most.

#### - The objective is to build a multiple linear regression model to analyze what predictive factors affect quality. The model will be evaluated using the R-square, RMSE, MAE and p-values.I believe multiple linear regression suits this objective because it is highly interpretable. Each coefficient translates directly into a statement a winemaker can act on, such as how much quality is expected to change with a one-unit increase in alcohol content.

``` r
wine <- read.csv("~/Desktop/winequality-red.csv", sep = ";")
```

# Data Preparation and Cleaning:

### Data Summary

``` r
summary(wine)
```

    ##  fixed.acidity   volatile.acidity  citric.acid    residual.sugar  
    ##  Min.   : 4.60   Min.   :0.1200   Min.   :0.000   Min.   : 0.900  
    ##  1st Qu.: 7.10   1st Qu.:0.3900   1st Qu.:0.090   1st Qu.: 1.900  
    ##  Median : 7.90   Median :0.5200   Median :0.260   Median : 2.200  
    ##  Mean   : 8.32   Mean   :0.5278   Mean   :0.271   Mean   : 2.539  
    ##  3rd Qu.: 9.20   3rd Qu.:0.6400   3rd Qu.:0.420   3rd Qu.: 2.600  
    ##  Max.   :15.90   Max.   :1.5800   Max.   :1.000   Max.   :15.500  
    ##    chlorides       free.sulfur.dioxide total.sulfur.dioxide    density      
    ##  Min.   :0.01200   Min.   : 1.00       Min.   :  6.00       Min.   :0.9901  
    ##  1st Qu.:0.07000   1st Qu.: 7.00       1st Qu.: 22.00       1st Qu.:0.9956  
    ##  Median :0.07900   Median :14.00       Median : 38.00       Median :0.9968  
    ##  Mean   :0.08747   Mean   :15.87       Mean   : 46.47       Mean   :0.9967  
    ##  3rd Qu.:0.09000   3rd Qu.:21.00       3rd Qu.: 62.00       3rd Qu.:0.9978  
    ##  Max.   :0.61100   Max.   :72.00       Max.   :289.00       Max.   :1.0037  
    ##        pH          sulphates         alcohol         quality     
    ##  Min.   :2.740   Min.   :0.3300   Min.   : 8.40   Min.   :3.000  
    ##  1st Qu.:3.210   1st Qu.:0.5500   1st Qu.: 9.50   1st Qu.:5.000  
    ##  Median :3.310   Median :0.6200   Median :10.20   Median :6.000  
    ##  Mean   :3.311   Mean   :0.6581   Mean   :10.42   Mean   :5.636  
    ##  3rd Qu.:3.400   3rd Qu.:0.7300   3rd Qu.:11.10   3rd Qu.:6.000  
    ##  Max.   :4.010   Max.   :2.0000   Max.   :14.90   Max.   :8.000

### Number of Rows

``` r
nrow(wine)
```

    ## [1] 1599

### Number of Columns

``` r
ncol(wine)
```

    ## [1] 12

### First Few Rows

``` r
head(wine)
```

    ##   fixed.acidity volatile.acidity citric.acid residual.sugar chlorides
    ## 1           7.4             0.70        0.00            1.9     0.076
    ## 2           7.8             0.88        0.00            2.6     0.098
    ## 3           7.8             0.76        0.04            2.3     0.092
    ## 4          11.2             0.28        0.56            1.9     0.075
    ## 5           7.4             0.70        0.00            1.9     0.076
    ## 6           7.4             0.66        0.00            1.8     0.075
    ##   free.sulfur.dioxide total.sulfur.dioxide density   pH sulphates alcohol
    ## 1                  11                   34  0.9978 3.51      0.56     9.4
    ## 2                  25                   67  0.9968 3.20      0.68     9.8
    ## 3                  15                   54  0.9970 3.26      0.65     9.8
    ## 4                  17                   60  0.9980 3.16      0.58     9.8
    ## 5                  11                   34  0.9978 3.51      0.56     9.4
    ## 6                  13                   40  0.9978 3.51      0.56     9.4
    ##   quality
    ## 1       5
    ## 2       5
    ## 3       5
    ## 4       6
    ## 5       5
    ## 6       5

### Types of Variables

``` r
str(wine)
```

    ## 'data.frame':    1599 obs. of  12 variables:
    ##  $ fixed.acidity       : num  7.4 7.8 7.8 11.2 7.4 7.4 7.9 7.3 7.8 7.5 ...
    ##  $ volatile.acidity    : num  0.7 0.88 0.76 0.28 0.7 0.66 0.6 0.65 0.58 0.5 ...
    ##  $ citric.acid         : num  0 0 0.04 0.56 0 0 0.06 0 0.02 0.36 ...
    ##  $ residual.sugar      : num  1.9 2.6 2.3 1.9 1.9 1.8 1.6 1.2 2 6.1 ...
    ##  $ chlorides           : num  0.076 0.098 0.092 0.075 0.076 0.075 0.069 0.065 0.073 0.071 ...
    ##  $ free.sulfur.dioxide : num  11 25 15 17 11 13 15 15 9 17 ...
    ##  $ total.sulfur.dioxide: num  34 67 54 60 34 40 59 21 18 102 ...
    ##  $ density             : num  0.998 0.997 0.997 0.998 0.998 ...
    ##  $ pH                  : num  3.51 3.2 3.26 3.16 3.51 3.51 3.3 3.39 3.36 3.35 ...
    ##  $ sulphates           : num  0.56 0.68 0.65 0.58 0.56 0.56 0.46 0.47 0.57 0.8 ...
    ##  $ alcohol             : num  9.4 9.8 9.8 9.8 9.4 9.4 9.4 10 9.5 10.5 ...
    ##  $ quality             : int  5 5 5 6 5 5 5 7 7 5 ...

### Missing Values

``` r
colSums(is.na(wine))
```

    ##        fixed.acidity     volatile.acidity          citric.acid 
    ##                    0                    0                    0 
    ##       residual.sugar            chlorides  free.sulfur.dioxide 
    ##                    0                    0                    0 
    ## total.sulfur.dioxide              density                   pH 
    ##                    0                    0                    0 
    ##            sulphates              alcohol              quality 
    ##                    0                    0                    0

#### No missing values reported.

### Duplicate Values

``` r
sum(duplicated(wine))
```

    ## [1] 240

#### There are 240 duplicate rows. We will be removing these.

``` r
wine <- distinct(wine)
dim(wine)
```

    ## [1] 1359   12

#### There are now only 1359 rows instead of the original 1599 rows. The duplicates have been removed.

### Check Outliers

``` r
library (ggplot2)

wine %>%
pivot_longer(-quality) %>%
ggplot(aes(x = value)) + geom_boxplot() + facet_wrap(~name, scales = "free") +labs(title = "Boxplots of Various Variables")
```

![](BZAN_WineQuality_files/figure-gfm/unnamed-chunk-11-1.png)<!-- -->
\#### Outliers were found in various variables. These will be reported
in the summary.

### Summary of Findings:

#### - Missing Values were not found and no action was needed.

#### - Approximately 240 duplicate values were found and were removed.

#### - Variable types were all numeric. Quality was found was an integer but will be treated as a numeric value.

#### - Outliers were found among several variables such as residual sugar, chlorides, suplates, sulphur dioxides and several others. These will be retained for further analysis.

# Linear Regression Modelling:

### Exploratory Analysis

``` r
library(corrplot)
```

    ## corrplot 0.95 loaded

``` r
corrplot(cor(wine), method = "color", type = "upper", addCoef.col = "black",
         number.cex = 0.6, tl.cex = 0.7)
```

![](BZAN_WineQuality_files/figure-gfm/unnamed-chunk-12-1.png)<!-- -->
\#### Looking at the quality side of the heatmap, we see that alcohol
has the highest positive correlation with quality. We will start with
this as our first predictor.

``` r
wine_model <- lm(quality ~ alcohol, data = wine)
summary(wine_model)
```

    ## 
    ## Call:
    ## lm(formula = quality ~ alcohol, data = wine)
    ## 
    ## Residuals:
    ##     Min      1Q  Median      3Q     Max 
    ## -2.8308 -0.3921 -0.1727  0.5348  2.6079 
    ## 
    ## Coefficients:
    ##             Estimate Std. Error t value Pr(>|t|)    
    ## (Intercept)  1.80923    0.19007   9.519   <2e-16 ***
    ## alcohol      0.36560    0.01812  20.174   <2e-16 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Residual standard error: 0.7226 on 1357 degrees of freedom
    ## Multiple R-squared:  0.2307, Adjusted R-squared:  0.2302 
    ## F-statistic:   407 on 1 and 1357 DF,  p-value: < 2.2e-16

#### Adding all other predictors:

``` r
m1  <- lm(quality ~ alcohol, data = wine)
m2  <- update(m1,  . ~ . + volatile.acidity)
m3  <- update(m2,  . ~ . + sulphates)
m4  <- update(m3,  . ~ . + citric.acid)
m5  <- update(m4,  . ~ . + total.sulfur.dioxide)
m6  <- update(m5,  . ~ . + density)
m7  <- update(m6,  . ~ . + chlorides)
m8  <- update(m7,  . ~ . + fixed.acidity)
m9  <- update(m8,  . ~ . + pH)
m10 <- update(m9,  . ~ . + free.sulfur.dioxide)
m11 <- update(m10, . ~ . + residual.sugar)
```

#### Plotting Linear regression with all predictors:

``` r
library(tidyverse)

plot_data <- data.frame(actual = wine$quality, predicted = fitted(m11))

ggplot(plot_data, aes(x = actual, y = predicted)) +
  geom_jitter(width = 0.15, alpha = 0.4) +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "red") +
  geom_smooth(method = "lm", se = FALSE, color = "blue") +
  labs(title = "Predicted vs actual quality (all 11 predictors)",
       x = "Actual quality", y = "Predicted quality")
```

    ## `geom_smooth()` using formula = 'y ~ x'

![](BZAN_WineQuality_files/figure-gfm/unnamed-chunk-15-1.png)<!-- -->

``` r
summary(m11)
```

    ## 
    ## Call:
    ## lm(formula = quality ~ alcohol + volatile.acidity + sulphates + 
    ##     citric.acid + total.sulfur.dioxide + density + chlorides + 
    ##     fixed.acidity + pH + free.sulfur.dioxide + residual.sugar, 
    ##     data = wine)
    ## 
    ## Residuals:
    ##      Min       1Q   Median       3Q      Max 
    ## -2.64913 -0.36259 -0.03834  0.46208  1.99662 
    ## 
    ## Coefficients:
    ##                        Estimate Std. Error t value Pr(>|t|)    
    ## (Intercept)          13.2379410 23.5218706   0.563 0.573670    
    ## alcohol               0.2895307  0.0293153   9.876  < 2e-16 ***
    ## volatile.acidity     -1.1204370  0.1303899  -8.593  < 2e-16 ***
    ## sulphates             0.9147023  0.1270138   7.202 9.87e-13 ***
    ## citric.acid          -0.1642423  0.1618053  -1.015 0.310259    
    ## total.sulfur.dioxide -0.0027073  0.0007976  -3.394 0.000709 ***
    ## density              -8.9904296 24.0017287  -0.375 0.708036    
    ## chlorides            -1.9302567  0.4484864  -4.304 1.80e-05 ***
    ## fixed.acidity         0.0125661  0.0289274   0.434 0.664067    
    ## pH                   -0.4584869  0.2127934  -2.155 0.031369 *  
    ## free.sulfur.dioxide   0.0033430  0.0023930   1.397 0.162645    
    ## residual.sugar        0.0071080  0.0169600   0.419 0.675207    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Residual standard error: 0.6596 on 1347 degrees of freedom
    ## Multiple R-squared:  0.3638, Adjusted R-squared:  0.3586 
    ## F-statistic: 70.02 on 11 and 1347 DF,  p-value: < 2.2e-16

#### What predictive factors are significant/insignificant?

#### - Significant predictive factors are alcohol, volatile acidity, sulphates, chlorides, total sulphur dioxide and pH. They all have a p-value of less than 0.05.

#### - Insignificant predictive factors are density, residual sugar, fixed acidity, citric acid, free sulphur dioxide. They have a p-value of less than 0.05.

#### - Current regression model formula -\> Quality = 13.2379 + 0.2895(Alcohol) − 1.1204(Volatile Acidity) + 0.9147(Sulphates) − 0.1642(Citric Acid) − 0.0027(Total Sulfur Dioxide) − 8.9904(Density) − 1.9303(Chlorides) + 0.0126(Fixed Acidity) − 0.4585(pH) + 0.0033(Free Sulfur Dioxide) + 0.0071(Residual Sugar)

### New regression model with significant factors ONLY:

``` r
wine_updated <- lm(quality ~ alcohol + volatile.acidity + sulphates + chlorides +
                  total.sulfur.dioxide + pH, data = wine)
```

``` r
plot_data <- data.frame(actual = wine$quality, predicted = fitted(wine_updated))

ggplot(plot_data, aes(x = actual, y = predicted)) +
  geom_jitter(width = 0.15, alpha = 0.4) +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "red") +
  geom_smooth(method = "lm", se = FALSE, color = "blue") +
  labs(title = "Predicted vs actual quality (significant factors only model)",
       x = "Actual quality", y = "Predicted quality")
```

    ## `geom_smooth()` using formula = 'y ~ x'

![](BZAN_WineQuality_files/figure-gfm/unnamed-chunk-18-1.png)<!-- -->

``` r
summary(wine_updated)
```

    ## 
    ## Call:
    ## lm(formula = quality ~ alcohol + volatile.acidity + sulphates + 
    ##     chlorides + total.sulfur.dioxide + pH, data = wine)
    ## 
    ## Residuals:
    ##      Min       1Q   Median       3Q      Max 
    ## -2.59564 -0.35599 -0.03833  0.47065  1.94988 
    ## 
    ## Coefficients:
    ##                       Estimate Std. Error t value Pr(>|t|)    
    ## (Intercept)           4.185009   0.439966   9.512  < 2e-16 ***
    ## alcohol               0.294817   0.018365  16.054  < 2e-16 ***
    ## volatile.acidity     -1.073193   0.108415  -9.899  < 2e-16 ***
    ## sulphates             0.899244   0.121879   7.378 2.79e-13 ***
    ## chlorides            -2.037876   0.423260  -4.815 1.64e-06 ***
    ## total.sulfur.dioxide -0.002061   0.000551  -3.740 0.000191 ***
    ## pH                   -0.418574   0.128484  -3.258 0.001151 ** 
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Residual standard error: 0.6593 on 1352 degrees of freedom
    ## Multiple R-squared:  0.3619, Adjusted R-squared:  0.3591 
    ## F-statistic: 127.8 on 6 and 1352 DF,  p-value: < 2.2e-16

#### Finding RMSE and MAE:

``` r
c(RMSE = sqrt(mean(residuals(wine_updated)^2)),
  MAE  = mean(abs(residuals(wine_updated))))
```

    ##      RMSE       MAE 
    ## 0.6576327 0.5079678

# Model Evaluation:

#### - The R-Square indicates that 36.19% of the variability can be explained using this model. The adjusted R-Square in this model lies at 0.3591 which closely resembles the R-Square. This shows that there are no insignificant predictors that are inflating the model. The new model shows an RMSE of 0.658 and MAE of 0.508. The MAE indicates that the model’s predicted quality score differs from the expert rating by about half a point on the 0–10 scale. The RMSE is somewhat higher than the MAE because it gives more weight to large errors.

#### - New Regression Equation would be -\> Quality = 4.1850 + 0.2948(Alcohol) − 1.0732(Volatile Acidity) + 0.8992(Sulphates) − 2.0379(Chlorides) − 0.0021(Total Sulfur Dioxide) − 0.4186(pH)

# Interpretation and Business Insights:

### Based on my analysis of the data, the below is what i concluded and what I would recommend-

#### - Use the model as a quality screening tool: Because of the R-Square, I would say that the model isn’t precise enough to replace expert tasters, but it could possibly support them. Lab results are available early in production, so the producer can use predicted scores to rank batches and send the most promising and most at-risk wines to the tasting panel first. This would let the business focus costly expert time only on areas that matter the most. I think it could also catch quality problems before bottling, and make earlier decisions about which batches to market as premium.

#### - Manage alcohol through harvest timing: As we’ve seen, alcohol is the strongest positive predictor. Higher alcohol usually comes from riper grapes, so harvest timing and vineyard practices that support full ripeness are likely to improve quality. However, I do think that it should be pushed too hard without a limit and there should be some regulations set in place.

#### - Invest in better data: About 64% of the variation in quality still remains unexplained, likely due to other factors the dataset doesn’t include- aroma, methods used for ageing, vineyard location for example. Collecting this information could maybe allow a more accurate model.

#### - Treat the findings as guidance, not guarantees: This model only identifies associations. They are not proven causes. Therefore, before making major production changes, I would recommend the producer to test adjustments on small batches and confirm improvements through expert tasting. This reduces the risk of costly changes that don’t deliver the expected results (if done on bigger batches).

## References:

#### - UCI Machine Learning Repository

#### - Warwick Evan Publishing- The Research on Influence Factors of Red Wine Quality (article)

#### - Claude (used to help in research and some coding)
