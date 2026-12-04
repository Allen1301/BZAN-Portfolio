# BZAN 6351 Data Mining Portfolio

Five data mining projects completed in **R** for BZAN 6351 (C. T. Bauer College of Business, University of Houston). Each project covers the full workflow: defining a business problem, cleaning real-world data, building and evaluating models, and turning results into recommendations.

| # | Project | Business Question | Method | Key Result |
|---|---|---|---|---|
| 1 | [Bank Marketing Targeting](#1-bank-marketing-targeting) | Which customers will subscribe to a term deposit? | Decision Tree | 4x better hit rate than random calling |
| 2 | [Vehicle Fuel Efficiency](#2-vehicle-fuel-efficiency) | What drives a vehicle's MPG? | Linear Regression vs. Random Forest | Random Forest R² = 0.90 |
| 3 | [Heart Disease Prediction](#3-heart-disease-prediction) | Can routine clinical data flag heart disease? | Logistic Regression vs. Random Forest | ROC-AUC up to 0.95 |
| 4 | [Restaurant Review Sentiment](#4-restaurant-review-sentiment) | What drives positive and negative dining experiences? | Text Mining + Bing Sentiment Lexicon | 81% agreement with true labels |
| 5 | [Red Wine Quality](#5-red-wine-quality) | Which chemical properties affect wine quality? | Multiple Linear Regression | Alcohol is the strongest driver |

**Tools:** R, RStudio, R Markdown · tidyverse, tidymodels, caret, rpart, randomForest, ranger, tidytext, ggplot2

---

## 1. Bank Marketing Targeting

📄 [View the full analysis](BZAN_FinalProject.md)

### Problem Statement
Only about 12% of a Portuguese bank's marketing calls end in a term deposit subscription, so most calling effort is wasted. **Which customer factors predict who will subscribe, and how can the bank target its calls better?**

### Data
- **Source:** UCI Machine Learning Repository, Bank Marketing dataset (Moro, Rita & Cortez, 2014)
- **Description:** 45,211 customer contacts, 17 variables: demographics (age, job, marital status, education), finances (balance, housing loan, personal loan), and campaign history (contact type, month, number of contacts, previous outcome). Target: `y` (subscribed yes/no).

### Data Mining Operations
- **Data wrangling:**
  - Removed `duration` (call length) to prevent **data leakage**, since call length isn't known before the call is made
  - Kept "unknown" values as their own category; deleting them would have removed ~82% of the data, and "unknown" itself carries information
  - Capped extreme values in balance, campaign, and previous at the 1st/99th percentiles
  - Created a `prev_contacted` flag from `pdays` (where -1 meant never contacted)
  - Chi-square test confirmed previous campaign outcome is strongly related to subscribing (p < 2.2e-16)
- **Modeling:** 70/30 stratified train/test split. Because only 12% subscribed, "yes" cases were **weighted** to handle class imbalance.
- **Algorithm:** Decision Tree (CART, max depth 5)
- **Libraries:** dplyr, ggplot2, rpart, rpart.plot, caret, knitr
- **Why this algorithm:** A decision tree produces plain if-then rules ("if the customer subscribed before and it's March, then call") that a marketing team can act on directly without a statistics background.

### Model Outputs
![Decision Tree](BZAN_FinalProject_files/figure-gfm/unnamed-chunk-20-1.png)

| Metric | Value |
|---|---|
| Accuracy | 87.6% |
| Precision (of predicted "yes", how many subscribed) | **46.8%** |
| Sensitivity (subscribers caught) | 45.8% |
| Specificity | 93.1% |
| Balanced Accuracy | 69.4% |

**Insights:**
- Past campaign success is the strongest predictor of subscribing again.
- Timing matters: March, September, October, and December convert far better than May–August.
- Customers without housing loans and those aged 61+ are more likely to subscribe.
- Customers with "unknown" contact type perform worst.

**Recommendations:** Call past subscribers first, shift campaigns to high-converting months, prioritize older customers and those without housing loans, collect better contact data, and use the model to rank customers before each campaign.

### Limitations
- Strong class imbalance (88% "no") makes accuracy misleading. Raw accuracy (87.6%) is slightly *below* the 88.3% you'd get by predicting "no" for everyone, so precision and sensitivity are the meaningful metrics.
- The model catches fewer than half of all subscribers.
- Data comes from one Portuguese bank (2008–2010), so results may not carry over to other banks or time periods.

### Did It Solve the Problem?
**Yes, for the business goal.** Random calling succeeds about 12% of the time; customers the model flags subscribe **46.8%** of the time, roughly **4x more efficient**. The model would let the bank make far fewer calls for the same number of subscriptions. It is a targeting tool, not a perfect predictor, since it still misses about half of potential subscribers.

---

## 2. Vehicle Fuel Efficiency

📄 [View the full analysis](BZAN_Gov.md)

### Problem Statement
**Can a vehicle's combined fuel efficiency (MPG) be predicted from its specifications, and which features affect MPG the most?** This supports better vehicle purchasing decisions, such as for a fleet.

### Data
- **Source:** FuelEconomy.gov (U.S. Department of Energy & EPA), accessed through Data.gov
- **Description:** 50,744 vehicle configurations from model years 1984–2026 with 84 columns. Target: `comb08` (EPA combined MPG).

### Data Mining Operations
- **Data wrangling:**
  - Reduced 84 columns to 9 relevant predictors
  - Removed electric vehicles and plug-in hybrids, since they use different efficiency measures
  - Removed rows with missing engine size, cylinders, drive, or transmission, then removed duplicates (40,062 rows remained)
  - Simplified messy categories: 41 transmission types became Automatic/Manual, 35 vehicle classes became Car/SUV/Pickup/Van/Other, and 16 fuel types became Regular/Premium/Diesel/Other
- **Modeling:** 80/20 train/test split; two models compared on the test set
- **Algorithms:** Multiple Linear Regression and Random Forest (100 trees)
- **Libraries:** tidyverse, ggplot2, randomForest
- **Why these algorithms:** Linear regression is easy to interpret (each coefficient shows the MPG effect of a feature). Random forest captures non-linear relationships, like MPG dropping sharply then leveling off as engine size grows, which usually improves accuracy. Comparing both shows the tradeoff between interpretability and accuracy.

### Model Outputs
![Predicted vs Actual](BZAN_Gov_files/figure-gfm/unnamed-chunk-22-1.png)
![Variable Importance](BZAN_Gov_files/figure-gfm/unnamed-chunk-23-1.png)

| Model | RMSE | MAE | R² |
|---|---|---|---|
| Linear Regression | 2.82 | 2.02 | 0.751 |
| **Random Forest** | **1.81** | **1.29** | **0.898** |

**Insights:**
- Engine size has the biggest effect on MPG. In the linear model, each extra liter costs about 1.4 MPG, holding other factors constant.
- Hybrids get about 7.7 MPG more than comparable conventional vehicles.
- Newer vehicles are more efficient (about +0.14 MPG per model year).
- Cars get the best MPG; pickups, vans, and SUVs get roughly 2.3–2.6 MPG less.

### Limitations
- EPA MPG comes from standardized lab tests and may differ from real-world driving.
- EVs and plug-in hybrids were excluded, so the model doesn't apply to them.
- The random forest is more accurate but harder to explain than the linear model.
- Engine size and cylinders are highly correlated (r = 0.91), which makes their individual linear coefficients less reliable.

### Did It Solve the Problem?
**Yes.** The random forest predicts MPG within about 1.3 MPG on average for vehicles it had never seen, and explains about 90% of the variation. Both models agree on the key drivers: engine size, hybrid status, and cylinders.

---

## 3. Heart Disease Prediction

📄 [View the full analysis](BZAN_Health.md)

### Problem Statement
**Can heart disease be predicted from 13 routine clinical measurements, and which measurements matter most?** An accurate model could help doctors flag patients for further cardiac testing.

### Data
- **Source:** UCI Machine Learning Repository, Statlog (Heart) dataset
- **Description:** 270 patients, 13 predictors (age, sex, chest pain type, resting blood pressure, cholesterol, fasting blood sugar, resting ECG, max heart rate, exercise-induced angina, ST depression, ST slope, number of major vessels, thallium test result). Target: heart disease (yes/no).

### Data Mining Operations
- **Data wrangling:** Added column names (the raw file had none), confirmed no missing values or duplicates, converted coded categorical variables (chest pain type, thal, etc.) to factors, recoded the target from 1/2 to No/Yes, and created dummy variables for modeling.
- **Modeling:** 75/25 train/test split, stratified to keep the disease ratio equal in both sets
- **Algorithms:** Logistic Regression and Random Forest
- **Libraries:** tidyverse, tidymodels, ranger, corrplot
- **Why these algorithms:** Logistic regression is the standard for yes/no medical outcomes and its coefficients are interpretable, which matters when doctors need to trust a prediction. Random forest was used as a more flexible comparison model.

### Model Outputs
![ROC Curves](BZAN_Health_files/figure-gfm/unnamed-chunk-21-1.png)

| Model | Accuracy | Sensitivity | Specificity | ROC-AUC |
|---|---|---|---|---|
| Logistic Regression | 83.8% | 80.0% | 86.8% | 0.905 |
| Random Forest | 85.3% | 90.0% | 81.6% | 0.950 |

**Insights:**
- The strongest predictors were chest pain type, thallium test result, and number of major vessels, which matches clinical knowledge.
- Random forest caught more true disease cases (90% vs. 80% sensitivity). Logistic regression is simpler and easier for clinicians to interpret.

**Recommendations:** Use the logistic regression model as a decision-support tool to flag patients for further cardiac testing, and validate it on larger, current patient data before using it in practice.

### Limitations
- Very small dataset (270 patients; ~68 in the test set), so results could shift noticeably with a different random split.
- Older data from a limited patient population may not represent today's patients.
- In screening, a missed case (false negative) is costlier than a false alarm, which favors the random forest's higher sensitivity despite its lower interpretability.

### Did It Solve the Problem?
**Yes.** Both models predicted heart disease well on unseen patients (ROC-AUC 0.90–0.95) and identified clinically sensible risk factors. Logistic regression was chosen for interpretability; random forest would be the better choice if catching every possible case is the priority.

---

## 4. Restaurant Review Sentiment

📄 [View the full analysis](BZAN_SeqMin.md)

### Problem Statement
**What drives positive and negative restaurant experiences, according to Yelp reviews?** The goal is to find the words that dominate each type of review and turn them into actions restaurants can take to improve customer satisfaction.

### Data
- **Source:** UCI Machine Learning Repository, Sentiment Labelled Sentences (Kotzias, 2015), `yelp_labelled` file
- **Description:** 1,000 Yelp restaurant review sentences, each labeled 1 (positive) or 0 (negative)

### Data Mining Operations
- **Data wrangling:**
  - Parsed the raw text file with a regular expression to separate review text from labels
  - Removed stray quotation marks, extra spaces, and 4 duplicate reviews (996 remained)
  - Tokenized reviews into individual words
  - Removed stop words but **kept** negation and key sentiment words ("not", "no", "never", "good", "great") because they change meaning
  - Removed numbers
- **Modeling:** Each review was scored as (positive words − negative words) using the **Bing sentiment lexicon**. Reviews scoring above 0 were predicted positive, and predictions were compared with the true labels.
- **Algorithm:** Lexicon-based sentiment analysis (text mining)
- **Libraries:** tidyverse, tidytext, wordcloud, ggplot2
- **Why this algorithm:** A lexicon approach needs no training data, is fully transparent (you can see exactly which words drove each score), and directly answers the business question of *which words* drive positive and negative reviews.

### Model Outputs
![Top Positive and Negative Words](BZAN_SeqMin_files/figure-gfm/unnamed-chunk-12-1.png)

- **Accuracy:** Bing sentiment matched the true review label **80.8%** of the time.
- Top positive words: "good", "great", "friendly"
- Top negative words: "bad", "disappointed", "slow"

**Insights:**
- Food and service dominate both positive and negative reviews.
- Slow service and long waits ("slow", "minutes") are common complaints.
- Friendly staff and good-tasting food drive positive reviews.

**Recommendations:** Add staff during busy hours to cut wait times, and invest in staff and customer service training.

### Limitations
- Word-by-word scoring misses negation, so "not good" can be scored as positive.
- Reviews without emotional words ("I won't be back") score 0 and default to negative.
- Short sentences rather than full reviews, and only 1,000 of them.
- The lexicon is general-purpose, not restaurant-specific.

### Did It Solve the Problem?
**Mostly yes.** The analysis clearly identified what customers praise and complain about, and the simple lexicon approach agreed with true labels 81% of the time. A machine-learning classifier trained on the labels could improve accuracy and handle negation better.

---

## 5. Red Wine Quality

📄 [View the full analysis](BZAN_WineQuality.md)

### Problem Statement
**Which chemical properties affect red wine's quality score, and by how much?** The goal is to give a winemaker interpretable, actionable relationships between lab measurements and expert ratings.

### Data
- **Source:** UCI Machine Learning Repository, Wine Quality dataset (red Vinho Verde wines)
- **Description:** 1,599 wines, 11 chemical measurements (acidity levels, residual sugar, chlorides, sulfur dioxide, density, pH, sulphates, alcohol). Target: `quality` (expert score, 0–10 scale; observed range 3–8).

### Data Mining Operations
- **Data wrangling:** Checked for missing values (none), removed **240 duplicate rows** (1,359 remained), and checked outliers with boxplots; outliers were kept as realistic values.
- **Modeling:**
  - Used a correlation heatmap to pick the first predictor (alcohol), then added predictors one at a time up to a full 11-variable model
  - Removed non-significant predictors (p > 0.05) to build a final 6-variable model
- **Algorithm:** Multiple Linear Regression
- **Libraries:** tidyverse, ggplot2, corrplot
- **Why this algorithm:** It is highly interpretable. Each coefficient translates directly into a statement a winemaker can act on, such as how much quality changes with a one-unit increase in alcohol.

### Model Outputs
![Predicted vs Actual Quality](BZAN_WineQuality_files/figure-gfm/unnamed-chunk-18-1.png)

**Final model:**
Quality = 4.185 + 0.295(Alcohol) − 1.073(Volatile Acidity) + 0.899(Sulphates) − 2.038(Chlorides) − 0.002(Total SO₂) − 0.419(pH)

| Metric | Value |
|---|---|
| R² | 0.362 |
| Adjusted R² | 0.359 |
| RMSE | 0.658 |
| MAE | 0.508 |

**Insights:**
- **Alcohol** is the strongest positive driver: each 1% increase raises predicted quality by about 0.3 points.
- **Volatile acidity** (vinegar taste) and **chlorides** (saltiness) lower quality.
- **Sulphates** raise quality.
- Dropping the 5 insignificant predictors barely changed R² (0.364 → 0.362), giving a simpler model with the same power.

**Recommendations:** Use the model as a screening tool to prioritize batches for expert tasting, manage alcohol through harvest timing, collect more data (aroma, aging, vineyard), and test changes on small batches first.

### Limitations
- The model explains about 36% of the variation in quality; 64% depends on factors not in the data (aroma, aging methods, vineyard).
- Quality is a whole-number expert rating, mostly 5s and 6s, so the model struggles to predict very good or very poor wines.
- The model was evaluated on the same data it was trained on (no train/test split), so real-world error may be higher.
- Regression shows associations, not causes.

### Did It Solve the Problem?
**Partly.** The model clearly answers *which* properties matter and *by how much*, and its predictions are within about half a point on average. It isn't precise enough to replace expert tasters, but it can support them by flagging promising and at-risk batches early.

---

## References
- Moro, S., Rita, P., & Cortez, P. (2014). *Bank Marketing* [Dataset]. UCI Machine Learning Repository. https://doi.org/10.24432/C5K306
- U.S. Department of Energy & U.S. EPA. (2026). *Fuel Economy Data: All Model Years* [Dataset]. https://www.fueleconomy.gov/feg/download.shtml
- UCI Machine Learning Repository. *Statlog (Heart)* [Dataset]. https://doi.org/10.24432/C57303
- Kotzias, D. (2015). *Sentiment Labelled Sentences* [Dataset]. UCI Machine Learning Repository. https://doi.org/10.24432/C57604
- UCI Machine Learning Repository. *Wine Quality* [Dataset].
- Singh, R. (2026). BZAN 6351 lecture slides. C. T. Bauer College of Business, University of Houston.
- Anthropic. (2026). *Claude* (Opus 5.5) [Large language model]. https://claude.ai
