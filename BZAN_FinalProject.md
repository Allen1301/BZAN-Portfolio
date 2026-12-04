BZAN_FinalProject
================
2026-11-26

``` r
library(dplyr)
```

    ## 
    ## Attaching package: 'dplyr'

    ## The following objects are masked from 'package:stats':
    ## 
    ##     filter, lag

    ## The following objects are masked from 'package:base':
    ## 
    ##     intersect, setdiff, setequal, union

``` r
library(ggplot2)
library(rpart)
library(rpart.plot)
library(caret)
```

    ## Loading required package: lattice

``` r
library(knitr)
```

### Define Objectives

#### - It was only about 12% of the bank’s marketing call that ended up in a term deposit, so most of the calling effort is wasted.

#### - The question we will attempt to answer will be which customer factors can help us predict who will subscribe?

#### - The goal here is to use a decision tree to find the most likely subscribers and turn its rules into targeting recommendations.

### Data Collection and Understanding

#### Loading Data

``` r
lines <- readLines("bank-full.csv", warn = FALSE)
lines <- gsub('"', '', lines)
bank  <- read.csv(text = lines, sep = ";", stringsAsFactors = TRUE)
```

#### Structure of Data

``` r
str(bank)
```

    ## 'data.frame':    45211 obs. of  17 variables:
    ##  $ age      : int  58 44 33 47 33 35 28 42 58 43 ...
    ##  $ job      : Factor w/ 12 levels "admin.","blue-collar",..: 5 10 3 2 12 5 5 3 6 10 ...
    ##  $ marital  : Factor w/ 3 levels "divorced","married",..: 2 3 2 2 3 2 3 1 2 3 ...
    ##  $ education: Factor w/ 4 levels "primary","secondary",..: 3 2 2 4 4 3 3 3 1 2 ...
    ##  $ default  : Factor w/ 2 levels "no","yes": 1 1 1 1 1 1 1 2 1 1 ...
    ##  $ balance  : int  2143 29 2 1506 1 231 447 2 121 593 ...
    ##  $ housing  : Factor w/ 2 levels "no","yes": 2 2 2 2 1 2 2 2 2 2 ...
    ##  $ loan     : Factor w/ 2 levels "no","yes": 1 1 2 1 1 1 2 1 1 1 ...
    ##  $ contact  : Factor w/ 3 levels "cellular","telephone",..: 3 3 3 3 3 3 3 3 3 3 ...
    ##  $ day      : int  5 5 5 5 5 5 5 5 5 5 ...
    ##  $ month    : Factor w/ 12 levels "apr","aug","dec",..: 9 9 9 9 9 9 9 9 9 9 ...
    ##  $ duration : int  261 151 76 92 198 139 217 380 50 55 ...
    ##  $ campaign : int  1 1 1 1 1 1 1 1 1 1 ...
    ##  $ pdays    : int  -1 -1 -1 -1 -1 -1 -1 -1 -1 -1 ...
    ##  $ previous : int  0 0 0 0 0 0 0 0 0 0 ...
    ##  $ poutcome : Factor w/ 4 levels "failure","other",..: 4 4 4 4 4 4 4 4 4 4 ...
    ##  $ y        : Factor w/ 2 levels "no","yes": 1 1 1 1 1 1 1 1 1 1 ...

#### Number of Rows and Columns

``` r
dim(bank)
```

    ## [1] 45211    17

#### Data Types

``` r
table(sapply(bank, class))
```

    ## 
    ##  factor integer 
    ##      10       7

#### Data Summary

``` r
library(knitr)
kable(data.frame(
  Column  = names(bank),
  Type    = sapply(bank, class),
  Unknown = colSums(bank == "unknown")
), row.names = FALSE)
```

| Column    | Type    | Unknown |
|:----------|:--------|--------:|
| age       | integer |       0 |
| job       | factor  |     288 |
| marital   | factor  |       0 |
| education | factor  |    1857 |
| default   | factor  |       0 |
| balance   | integer |       0 |
| housing   | factor  |       0 |
| loan      | factor  |       0 |
| contact   | factor  |   13020 |
| day       | integer |       0 |
| month     | factor  |       0 |
| duration  | integer |       0 |
| campaign  | integer |       0 |
| pdays     | integer |       0 |
| previous  | integer |       0 |
| poutcome  | factor  |   36959 |
| y         | factor  |       0 |

### Data Cleaning and Preparation

library(dplyr)

#### Checking Duplicates

``` r
sum(duplicated(bank))
```

    ## [1] 0

#### Checking outliers

``` r
num_cols <- c("age", "balance", "campaign", "previous")
sapply(bank[num_cols], function(x) {
  q <- quantile(x, c(.25, .75)); iqr <- diff(q)
  sum(x < q[1] - 1.5 * iqr | x > q[2] + 1.5 * iqr)
})
```

    ##      age  balance campaign previous 
    ##      487     4729     3064     8257

``` r
par(mfrow = c(1, 2))
boxplot(bank$balance,  main = "Balance",  col = "lightblue")
boxplot(bank$campaign, main = "Campaign", col = "lightblue")
```

![](BZAN_FinalProject_files/figure-gfm/unnamed-chunk-8-1.png)<!-- -->

``` r
par(mfrow = c(1, 1))
```

#### Cleaning Dataset

``` r
cap <- function(x) pmin(pmax(x, quantile(x, .01)), quantile(x, .99))
bank_new <- bank %>%
  select(-duration) %>%                                # remove leakage
  mutate(
    prev_contacted = factor(ifelse(pdays == -1, "no", "yes")),  # recode -1 into a flag
    balance  = cap(balance),
    campaign = cap(campaign),
    previous = cap(previous),
    month = factor(month, levels = c("jan","feb","mar","apr","may","jun",
                                     "jul","aug","sep","oct","nov","dec")),
    y = relevel(y, ref = "no")
  )
str(bank_new)
```

    ## 'data.frame':    45211 obs. of  17 variables:
    ##  $ age           : int  58 44 33 47 33 35 28 42 58 43 ...
    ##  $ job           : Factor w/ 12 levels "admin.","blue-collar",..: 5 10 3 2 12 5 5 3 6 10 ...
    ##  $ marital       : Factor w/ 3 levels "divorced","married",..: 2 3 2 2 3 2 3 1 2 3 ...
    ##  $ education     : Factor w/ 4 levels "primary","secondary",..: 3 2 2 4 4 3 3 3 1 2 ...
    ##  $ default       : Factor w/ 2 levels "no","yes": 1 1 1 1 1 1 1 2 1 1 ...
    ##  $ balance       : num  2143 29 2 1506 1 ...
    ##  $ housing       : Factor w/ 2 levels "no","yes": 2 2 2 2 1 2 2 2 2 2 ...
    ##  $ loan          : Factor w/ 2 levels "no","yes": 1 1 2 1 1 1 2 1 1 1 ...
    ##  $ contact       : Factor w/ 3 levels "cellular","telephone",..: 3 3 3 3 3 3 3 3 3 3 ...
    ##  $ day           : int  5 5 5 5 5 5 5 5 5 5 ...
    ##  $ month         : Factor w/ 12 levels "jan","feb","mar",..: 5 5 5 5 5 5 5 5 5 5 ...
    ##  $ campaign      : num  1 1 1 1 1 1 1 1 1 1 ...
    ##  $ pdays         : int  -1 -1 -1 -1 -1 -1 -1 -1 -1 -1 ...
    ##  $ previous      : num  0 0 0 0 0 0 0 0 0 0 ...
    ##  $ poutcome      : Factor w/ 4 levels "failure","other",..: 4 4 4 4 4 4 4 4 4 4 ...
    ##  $ y             : Factor w/ 2 levels "no","yes": 1 1 1 1 1 1 1 1 1 1 ...
    ##  $ prev_contacted: Factor w/ 2 levels "no","yes": 1 1 1 1 1 1 1 1 1 1 ...

#### - There were no duplicate rows. “Unknown” values were kept as their own category instead of being deleted. Removing them would have dropped about 82% of the data because of poutcome, and the “unknown” label itself carries information.

### Exploratory Data Analysis:

``` r
rate_plot <- function(var) {
  bank_new %>%
    group_by(.data[[var]]) %>%
    summarise(rate = mean(y == "yes")) %>%
    ggplot(aes(reorder(.data[[var]], rate), rate)) +
    geom_col(fill = "steelblue") +
    geom_hline(yintercept = 0.117, linetype = "dashed", color = "red") +
    coord_flip() +
    scale_y_continuous(labels = scales::percent) +
    labs(title = paste("Subscription rate by", var), x = NULL, y = NULL)
}
```

#### Number of targets subscribed

``` r
ggplot(bank_new, aes(y)) + geom_bar(fill = "steelblue") +
  labs(title = "Only ~12% subscribed")
```

![](BZAN_FinalProject_files/figure-gfm/unnamed-chunk-11-1.png)<!-- -->

#### Subscription rate by outcome

``` r
rate_plot("poutcome")
```

![](BZAN_FinalProject_files/figure-gfm/unnamed-chunk-12-1.png)<!-- -->

#### Subscription rate by month

``` r
rate_plot("month")
```

![](BZAN_FinalProject_files/figure-gfm/unnamed-chunk-13-1.png)<!-- -->

#### Subscription rate by job

``` r
rate_plot("job")
```

![](BZAN_FinalProject_files/figure-gfm/unnamed-chunk-14-1.png)<!-- -->

#### Age vs subscription

``` r
ggplot(bank_new, aes(y, age, fill = y)) + geom_boxplot() +
  labs(title = "Age by subscription") + theme(legend.position = "none")
```

![](BZAN_FinalProject_files/figure-gfm/unnamed-chunk-15-1.png)<!-- -->

#### Statistical test

``` r
chisq.test(table(bank_new$poutcome, bank_new$y))
```

    ## 
    ##  Pearson's Chi-squared test
    ## 
    ## data:  table(bank_new$poutcome, bank_new$y)
    ## X-squared = 4391.5, df = 3, p-value < 2.2e-16

#### The clients who said yes in a past campaign are much more likely to say yes again, and the test confirms this isn’t a fluke. For the bank, it means past successful customers should be called first.

### Data Modeling and Analysis

#### Train/test split

``` r
set.seed(123)
idx   <- createDataPartition(bank_new$y, p = 0.7, list = FALSE)
train <- bank_new[idx, ]
test  <- bank_new[-idx, ]
```

#### Give “yes” cases more weight to handle the imbalance

``` r
w <- ifelse(train$y == "yes", sum(train$y == "no") / sum(train$y == "yes"), 1)
```

#### Tree fitting

``` r
tree <- rpart(y ~ . - pdays, data = train, method = "class", weights = w,
              control = rpart.control(cp = 0.001, maxdepth = 5))
```

#### Tree plotting

``` r
rpart.plot(tree, extra = 104, box.palette = "RdGn", main = "Decision Tree")
```

![](BZAN_FinalProject_files/figure-gfm/unnamed-chunk-20-1.png)<!-- -->

#### Evaluating test set

``` r
pred <- predict(tree, test, type = "class")
confusionMatrix(pred, test$y, positive = "yes")
```

    ## Confusion Matrix and Statistics
    ## 
    ##           Reference
    ## Prediction    no   yes
    ##        no  11150   860
    ##        yes   826   726
    ##                                         
    ##                Accuracy : 0.8757        
    ##                  95% CI : (0.87, 0.8812)
    ##     No Information Rate : 0.8831        
    ##     P-Value [Acc > NIR] : 0.9961        
    ##                                         
    ##                   Kappa : 0.3924        
    ##                                         
    ##  Mcnemar's Test P-Value : 0.4216        
    ##                                         
    ##             Sensitivity : 0.45776       
    ##             Specificity : 0.93103       
    ##          Pos Pred Value : 0.46778       
    ##          Neg Pred Value : 0.92839       
    ##              Prevalence : 0.11694       
    ##          Detection Rate : 0.05353       
    ##    Detection Prevalence : 0.11444       
    ##       Balanced Accuracy : 0.69439       
    ##                                         
    ##        'Positive' Class : yes           
    ## 

### Insights and Recommendations

#### Insights

#### - Past campaign success is the strongest predictor of subscribing again.

#### - Timing matters: March, September, October and December convert far better than May–August.

#### - Clients without housing loans and clients aged 61+ are more likely to subscribe.

#### - Targeting with the model converts better than random calling, which succeeds about 12% of the time.

#### Recommendations

#### - Call past subscribers first. They’re the highest-value, lowest-effort group.

#### - Shift campaigns to high-converting months and reduce calling volume in May–August.

#### - Prioritize clients without housing loans and older clients when choosing who to call.

#### - Record contact information. Clients with an “unknown” contact type perform worst, so the bank should collect this data.

#### - Use the model to rank clients before each campaign, so fewer calls bring in more subscriptions.

### References

#### Moro, S., Rita, P., & Cortez, P. (2014). Bank marketing \[Dataset\]. UCI Machine Learning Repository. <https://doi.org/10.24432/C5K306>

#### Anthropic. (2026). Claude (Opus 5.5) \[Large language model\]. <https://claude.ai>

#### Singh, R. (2026, Spring). Week 6: Decision trees and random forest \[Lecture slides\]. BZAN 6351, C. T. Bauer College of Business, University of Houston.
