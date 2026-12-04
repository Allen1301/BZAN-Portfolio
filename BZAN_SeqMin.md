BZAN_SeqMin
================
2026-11-30

### Define objectives

#### - Analyze 1,000 labelled Yelp restaurant reviews to find out what drives positive and negative customer experiences.

#### - Identify the most common words in positive and negative reviews, shown with word clouds.

#### - Recommend actions restaurants can take to improve customer satisfaction.

### Data Collection and Understanding

#### The data is 1,000 Yelp restaurant review sentences from the UCI Machine Learning Repository. Each sentence is labelled 1 (positive) or 0 (negative).

#### Loading the Data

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
raw_lines <- readLines("yelp_labelled.csv", warn = FALSE)
parts <- str_match(raw_lines, "^(.*?)[,\t]+([01])[,\t ]*$")
reviews <- tibble(review = parts[, 2],
                  label  = as.integer(parts[, 3])) %>%
  filter(!is.na(review))
```

#### Number of rows

``` r
nrow(reviews)
```

    ## [1] 1000

#### Checking first few rows

``` r
head(reviews)
```

    ## # A tibble: 6 × 2
    ##   review                                                                   label
    ##   <chr>                                                                    <int>
    ## 1 Wow... Loved this place.                                                     1
    ## 2 Crust is not good.                                                           0
    ## 3 Not tasty and the texture was just nasty.                                    0
    ## 4 Stopped by during the late May bank holiday off Rick Steve recommendati…     1
    ## 5 The selection on the menu was great and so were the prices.                  1
    ## 6 Now I am getting angry and I want my damn pho.                               0

### Data Cleaning and Preparation

#### Remove stray quotation marks and extra spaces

``` r
reviews <- reviews %>%
  mutate(review = str_squish(str_remove_all(review, '"')))
```

#### Missing Values

``` r
sum(is.na(reviews))
```

    ## [1] 0

#### Removing Duplicate Reviews

``` r
reviews <- reviews %>% distinct(review, .keep_all = TRUE)
nrow(reviews)
```

    ## [1] 996

##### 4 review were removed.

#### Add Review ID

``` r
reviews <- reviews %>%
  mutate(id = row_number(),
         sentiment = if_else(label == 1, "Positive", "Negative"))
```

#### Split reviews into words

``` r
library(tidytext)
words <- reviews %>% unnest_tokens(word, review)
```

#### Remove Stop Words

``` r
keep <- c("not", "no", "never", "don't", "won't", "good", "great", "best")
my_stop_words <- stop_words %>% filter(!word %in% keep)

clean_words <- words %>%
  anti_join(my_stop_words, by = "word") %>%
  filter(!str_detect(word, "[0-9]"))

head(clean_words)
```

    ## # A tibble: 6 × 4
    ##   label    id sentiment word 
    ##   <int> <int> <chr>     <chr>
    ## 1     1     1 Positive  wow  
    ## 2     1     1 Positive  loved
    ## 3     0     2 Negative  crust
    ## 4     0     2 Negative  not  
    ## 5     0     2 Negative  good 
    ## 6     0     3 Negative  not

### Exploratory Data Analysis

#### Top 15 Words Used

``` r
clean_words %>%
  count(word, sort = TRUE) %>%
  head(15) %>%
  ggplot(aes(x = n, y = reorder(word, n))) +
  geom_col(fill = "steelblue") +
  labs(title = "Top 15 Words", x = "Count", y = NULL)
```

![](BZAN_SeqMin_files/figure-gfm/unnamed-chunk-10-1.png)<!-- -->

#### Creating Wordcloud

``` r
library(wordcloud)
```

    ## Loading required package: RColorBrewer

``` r
word_counts <- clean_words %>% count(word)
wordcloud(word_counts$word, word_counts$n, max.words = 100,
          colors = brewer.pal(8, "Dark2"))
```

![](BZAN_SeqMin_files/figure-gfm/unnamed-chunk-11-1.png)<!-- -->

### Data Modeling & Analysis

#### The Bing Lexicon Labels (positive or negative)

``` r
bing <- get_sentiments("bing")

sentiment_words <- clean_words %>%
  select(id, word) %>%
  inner_join(bing, by = "word")

sentiment_words %>%
  count(word, sentiment, sort = TRUE) %>%
  group_by(sentiment) %>%
  slice_max(n, n = 10, with_ties = FALSE) %>%
  ggplot(aes(x = n, y = reorder(word, n), fill = sentiment)) +
  geom_col(show.legend = FALSE) +
  facet_wrap(~ sentiment, scales = "free_y") +
  labs(title = "Top Positive and Negative Words", x = "Count", y = NULL)
```

![](BZAN_SeqMin_files/figure-gfm/unnamed-chunk-12-1.png)<!-- -->

``` r
scores <- sentiment_words %>%
  count(id, sentiment) %>%
  pivot_wider(names_from = sentiment, values_from = n, values_fill = 0) %>%
  mutate(score = positive - negative)

results <- reviews %>%
  left_join(scores, by = "id") %>%
  mutate(score = replace_na(score, 0),
         predicted = if_else(score > 0, 1, 0))

accuracy <- mean(results$predicted == results$label)
accuracy
```

    ## [1] 0.8082329

##### - The top positive words are “good”, “great” and “friendly”. The top negative words include “bad”, “disappointed” and “slow”. Bing sentiment matched the actual labels 80% of the time.

### Visualization & Reporting

``` r
results %>%
  ggplot(aes(x = score, fill = sentiment)) +
  geom_histogram(binwidth = 1, position = "dodge") +
  labs(title = "Sentiment Score by Actual Review Label",
       x = "Bing Sentiment Score", y = "Number of Reviews")
```

![](BZAN_SeqMin_files/figure-gfm/unnamed-chunk-14-1.png)<!-- -->

#### Positive reviews mostly have scores above 0 and negative reviews mostly have scores at or below 0. This confirms that the sentiment scores reflect what customers actually felt.

### Insights & Recommendations

#### - Food and service are what customers talk about most, in both positive and negative reviews.

#### - Slow service and long waits (“minutes”, “slow”) are common complaints.So I would reduce wait times by adding staff during busy hours.

#### - Friendly staff and good-tasting food drive positive reviews.So staff and customer service training is key.

#### - Lexicon-based sentiment analysis is fairly accurate, but it misses phrases like “not good” and reviews with no emotional words (“I won’t be back”).

### References

#### - Anthropic. (2026). *Claude* (Opus 5.5) \[Large language model\]. <https://claude.ai>

#### - Kotzias, D. (2015). *Sentiment Labelled Sentences* \[Data set: yelp_labelled.csv\]. UCI Machine Learning Repository. <https://doi.org/10.24432/C57604>

#### - Singh, R. (2026). *Week 12: Sequence mining and text mining* \[Lecture slides\]. BZAN 6351, C. T. Bauer College of Business, University of Houston.
