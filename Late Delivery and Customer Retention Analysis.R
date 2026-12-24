# MMGMT 724 | Olist: delivery promises and repeat purchasing | Group 3
# Iman Ahmed, Suchana Das, Jingshu Fu, Baljinderjit Kaur, YanXin Ma, Hanna Nguyen

# How to run this script and recreate the numbers in the analysis:
# Put the cleaned dataset Group3_Customers.csv into the same directory with this R script. 
# Run all lines from the top.

# Analysis only: Raw Olist tables were cleaned in Excel and merged into Group3_Customers.csv
# Every test, model and plot below is run in R.

# summary(lm) gives R-squared and the F-test. Coefficients, p-values and confidence
# intervals for the linear probability models come from robust (HC1) standard errors

# install.packages(c("sandwich", "lmtest"))
library(sandwich)
library(lmtest)
# Read the cleaned data, using this as table to use repurchase after 60 days as dependent variable
d <- read.csv("data/Customers_Data.csv")
## Create a main table to use repurchase after 90 days as dependent variable
main <- subset(d, !is.na(repurchase_90))
## Create a long table to use repurchase after 180 days as dependent variable
long <- subset(d, !is.na(repurchase_180))

# 0. Data exploration: structure of the cleaned customer file and the 90-day sample.
# One row per customer (cross-sectional): first delivered order and later outcomes.
## Checking the overall details of the cleaned dataset
str(d)
## Number of customers with 60 days repurchase info
nrow(d)
## Number of customers with 90 days repurchase info
nrow(main)
## Number of customers with 180 days repurchase info
nrow(long)
## Summary statistics for all columns in main dataset
summary(main)
## Summary statistics for first-order value
summary(main$order_value)
## Summary statistics for first-order freight cost
summary(main$freight_cost)
## Summary statistics for review score
summary(main$review_score)

## Count and proportion of on-time (0) and late (1) first deliveries - main table
table(main$late)
prop.table(table(main$late))
## Summary statistics for late orders
summary(main$days_late[main$late == 1])
## Count and proportion of customers who bought again within 90 days
table(main$repurchase_90)
prop.table(table(main$repurchase_90))
## Count of product category
table(main$product_category)
## Count of number of years in the data
table(main$purchase_year)
## Proportion of delivery routes taken
prop.table(table(main$route))
## Distribution of first deliveries who are late, by number of days
hist(main$days_late[main$late == 1], breaks = 30, col = "steelblue",
     xlab = "Days past the promised date", main = "Late first deliveries: days late")

# 1. Window choice: 0 = no return, 1 = a valid new order after receipt.
## Eligible customers at each horizon. 
## Rows = late indicator, columns = repeat indicator.
### Late vs. repurchase within 60 days, all customers with 60 days of follow-up
table(d$late, d$repurchase_60)
### Late vs. repurchase within 90 days, main dataset
table(main$late, main$repurchase_90)
### Late vs. repurchase within 180 days, all customers with 180 days of follow-up
table(long$late, long$repurchase_180)

# Fixed cohort: separates follow-up length from changing eligibility.
## Repeat buying counted at 60 days for only customers with 180 days of follow-up
table(long$late, long$repurchase_60)
## Repeat buying counted at 90 days for only customers with 180 days of follow-up
table(long$late, long$repurchase_90)
## Repeat buying counted at 180 days for only customers with 180 days of follow-up
table(long$late, long$repurchase_180)

# 2. Delivery routes: compare within-route proportions, then test independence.
## Number of first orders by route
table(main$route)
## Keeping orders with a known route
routes <- subset(main, route != "Unknown")
## Late deliveries by known route type
route_tab <- table(routes$route, routes$late)
route_tab
## Percentage of late deliveries by known route type
route_pct <- 100 * prop.table(route_tab, 1)
route_pct
## Chi-square test: is late delivery independent of route? (Insight 3)
chisq.test(route_tab)
## Percentage of late first deliveries by route (Figure A1)
barplot(route_pct[, "1"], ylab = "Late first deliveries (%)", col = "steelblue",
        main = "Late deliveries by route")

# 3. Post-delivery reviews: 
# Row = late indicator, column = eligible rating observed.
## Share of late and on-time customers who left an eligible post-delivery review
prop.table(table(main$late, !is.na(main$review_score)), 1)
## Keeping only customers with an eligible review score
rated <- subset(main, !is.na(review_score))
## Label each rated customer as "Late" or "On time" for the t-test
rated$timing <- ifelse(rated$late == 1, "Late", "On time")
## Mean review score for late vs. on-time orders
tapply(rated$review_score, rated$timing, mean)
## Welch two-sample t-test: do mean ratings differ by delivery timing? (Insight 4)
t.test(review_score ~ timing, data = rated)
## Bar chart of the mean review score by delivery timing (Figure A2)
barplot(tapply(rated$review_score, rated$timing, mean), ylim = c(0, 5),
        ylab = "Mean review score (stars)", col = "steelblue", main = "Post-delivery ratings")

# 4. Full model: late = 1 vs on time = 0. Multiply the coefficient by 100
# to express the change in percentage points. 
# Controls are measured at the first order.
## Observed 90-day repurchase rate for late vs. on-time customers (row percentages)
prop.table(table(main$late, main$repurchase_90), 1)

## Main LPM: 90-day repurchase on late plus all first-order controls
m90 <- lm(repurchase_90 ~ late + order_value + freight_cost + as.factor(product_category) +
          as.factor(customer_state) + as.factor(purchase_month) + as.factor(purchase_year), data = main)
### Model summary: R-squared and overall F-test
summary(m90)

## Recompute coefficients' standard errors and p-values with HC1 robust standard errors
rob_m90 <- coeftest(m90, vcov = vcovHC(m90, type = "HC1"))
rob_m90
### 95% confidence interval for the late coefficient, using robust standard errors
confint(rob_m90, "late")

# 4a. Route as an additional control (route is linked to lateness in Section 2).
## Main model with delivery route as control
m90_route <- lm(repurchase_90 ~ late + as.factor(route) + order_value + freight_cost + as.factor(product_category) +
          as.factor(customer_state) + as.factor(purchase_month) + as.factor(purchase_year), data = main)
summary(m90_route)
## HC1 robust standard errors with delivery route control
rob_m90_route <- coeftest(m90_route, vcov = vcovHC(m90_route, type = "HC1"))
### Late coefficient
rob_m90_route["late", ]
### 95% robust confidence interval for late with route controlled
confint(rob_m90_route, "late")

# 4b. No controls: raw late-vs-on-time gap, to compare with the full model.
## Raw gap on lateness with 90-day repurchase and no control
m90_nocontrols <- lm(repurchase_90 ~ late, data = main)
summary(m90_nocontrols)
## HC1 coefficient test for no control model
rob_m90_nocontrols <- coeftest(m90_nocontrols, vcov = vcovHC(m90_nocontrols, type = "HC1"))
rob_m90_nocontrols
### 95% robust confidence interval for the raw late gap
confint(rob_m90_nocontrols, "late")

# 5. Order value: median() obtains this project's sample split in BRL.
## Median first order value in the 90-day dataset
cutoff_value <- median(main$order_value, na.rm = TRUE)
cutoff_value
## Categorizing high or low first order value based on median cutoff
main$high_value <- ifelse(main$order_value > cutoff_value, 1, 0)
## Subset of lower-value customers (at or below the median)
low <- subset(main, high_value == 0)
## Subset of higher-value customers (above the median)
high <- subset(main, high_value == 1)
## Late vs. 90-day repurchase counts, lower-value group
table(low$late, low$repurchase_90)
## Late vs. 90-day repurchase counts, higher-value group
table(high$late, high$repurchase_90)
## Repurchase rates (%) by lateness, lower-value group
prop.table(table(low$late, low$repurchase_90), 1) * 100
## Repurchase rates (%) by lateness, higher-value group
prop.table(table(high$late, high$repurchase_90), 1) * 100

## Modelling on lower value customers
### Main model estimated on lower-value customers only
m_low <- lm(repurchase_90 ~ late + order_value + freight_cost + as.factor(product_category) +
          as.factor(customer_state) + as.factor(purchase_month) + as.factor(purchase_year), data = low)
summary(m_low)
### Robust coefficient test, lower-value group
rob_m_low <- coeftest(m_low, vcov = vcovHC(m_low, type = "HC1"))
### Late coefficient, lower-value group (Insight 2)
rob_m_low["late", ]
### 95% robust confidence interval for late, lower-value group
confint(rob_m_low, "late")

## Modelling on higher value customers
### Main model estimated on higher-value customers only
m_high <- lm(repurchase_90 ~ late + order_value + freight_cost + as.factor(product_category) +
          as.factor(customer_state) + as.factor(purchase_month) + as.factor(purchase_year), data = high)
summary(m_high)
### Late coefficient, higher-value group 
rob_m_high <- coeftest(m_high, vcov = vcovHC(m_high, type = "HC1"))
### Late coefficient, higher-value group
rob_m_high["late", ]
### 95% robust confidence interval for late, high-value group
confint(rob_m_high, "late")

# Interaction: compare slopes in one regression; lower-value orders are the reference.
## Pooled model with late x high_value interaction: tests whether the late effect differs by order value
m_interaction <- lm(repurchase_90 ~ late * high_value + order_value + freight_cost + as.factor(product_category) +
          as.factor(customer_state) + as.factor(purchase_month) + as.factor(purchase_year), data = main)
summary(m_interaction)
## Robust coefficient test for the interaction model
rob_m_interaction <- coeftest(m_interaction, vcov = vcovHC(m_interaction, type = "HC1"))
## Show late, high-value and interaction term for the robust coefficient test
rob_m_interaction[c("late", "high_value", "late:high_value"), ]
## 95% robust confidence interval for the interaction
confint(rob_m_interaction, "late:high_value")

# 6. Sensitivity checks: same controls, different windows, then the same customers.
## Main model with a 60-day window, all customers eligible at 60 days
m60 <- lm(repurchase_60 ~ late + order_value + freight_cost + as.factor(product_category) +
          as.factor(customer_state) + as.factor(purchase_month) + as.factor(purchase_year), data = d)
summary(m60)
### Robust coefficient test, 60-day model
rob_m60 <- coeftest(m60, vcov = vcovHC(m60, type = "HC1"))
rob_m60["late", ]
### 95% robust confidence interval for late, 60-day model
confint(rob_m60, "late")

## Main model with a 180-day window, customers eligible at 180 days
m180 <- lm(repurchase_180 ~ late + order_value + freight_cost + as.factor(product_category) +
          as.factor(customer_state) + as.factor(purchase_month) + as.factor(purchase_year), data = long)
summary(m180)
### Robust coefficient test, 180-day model
rob_m180 <- coeftest(m180, vcov = vcovHC(m180, type = "HC1"))
rob_m180["late", ]
### 95% robust confidence interval for late, 180-day model
confint(rob_m180, "late")

## 60-day fixed model for customers repurchase info avail at 180 days
m60_fixed <- lm(repurchase_60 ~ late + order_value + freight_cost + as.factor(product_category) +
          as.factor(customer_state) + as.factor(purchase_month) + as.factor(purchase_year), data = long)
summary(m60_fixed)
### Robust coefficient test, 60-day fixed model
rob_m60_fixed <- coeftest(m60_fixed, vcov = vcovHC(m60_fixed, type = "HC1"))
### Late coefficient, fixed-cohort 60-day model
rob_m60_fixed["late", ]
### 95% robust confidence interval for late, 60-day fixed model
confint(rob_m60_fixed, "late")

## 90-day fixed model for customers repurchase info avail at 180 days
m90_fixed <- lm(repurchase_90 ~ late + order_value + freight_cost + as.factor(product_category) +
          as.factor(customer_state) + as.factor(purchase_month) + as.factor(purchase_year), data = long)
summary(m90_fixed)
### Robust coefficient test, 90-day fixed model
rob_m90_fixed <- coeftest(m90_fixed, vcov = vcovHC(m90_fixed, type = "HC1"))
### Late coefficient, fixed-cohort 90-day model
rob_m90_fixed["late", ]
### 95% robust confidence interval for late, 90-day fixed model
confint(rob_m90_fixed, "late")


# Earlier cutoff: with an August 15, 2018 cutoff, a full 180-day window requires
# delivery on or before February 16, 2018 (August 15 minus 180 days).
## Keeping customers whose first order was delivered on or before February 16, 2018
aug15 <- subset(long, as.Date(order_delivered_customer_date) <= as.Date("2018-08-15") - 180)
## Number of customers after using the earlier cutoff
nrow(aug15)
## Late vs. 180-day repurchase counts under the earlier cutoff
table(aug15$late, aug15$repurchase_180)
## Percentage of late vs. 180-day repurchase counts under the earlier cutoff
prop.table(table(aug15$late, aug15$repurchase_180)) * 100

## 180-model re-estimated under the Aug 15 cutoff
m180_aug15 <- lm(repurchase_180 ~ late + order_value + freight_cost + as.factor(product_category) +
          as.factor(customer_state) + as.factor(purchase_month) + as.factor(purchase_year), data = aug15)
summary(m180_aug15)
## Robust coefficient test, Aug 15 cutoff model
rob_m180_aug15 <- coeftest(m180_aug15, vcov = vcovHC(m180_aug15, type = "HC1"))
## Late coefficient, Aug 15 cutoff model
rob_m180_aug15["late", ]
## 95% robust confidence interval for late, Aug 15 cutoff model
confint(rob_m180_aug15, "late")

# Days past promise: positive number of calendar days late, zero when on time.
## Main model with days late in place of the yes/no late flag
m_days <- lm(repurchase_90 ~ days_late + order_value + freight_cost + as.factor(product_category) +
          as.factor(customer_state) + as.factor(purchase_month) + as.factor(purchase_year), data = main)
summary(m_days)
## Robust coefficient test, days past promise model
rob_m_days <- coeftest(m_days, vcov = vcovHC(m_days, type = "HC1"))
## Number of late days coefficient: change in repurchase probability per extra day late
rob_m_days["days_late", ]
## 95% robust confidence interval for the number of late days coefficient
confint(rob_m_days, "days_late")
