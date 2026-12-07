
# MAT 327 - Statistical Inference
# Milestone 3: Confidence Intervals and Hypothesis Tests
# Coffee Sales Dataset


# Import the coffee sales dataset
library(readr)
coffee <- read_csv("Coffe_sales.csv")

# Rows: 3547 Columns: 11
# Column specification
# Delimiter: ","
# chr  (5): cash_type, coffee_name, Time_of_Day, Weekday, Month_name
# dbl  (4): hour_of_day, money, Weekdaysort, Monthsort
# date (1): Date
# time (1): Time


# STEP 1: 95% CONFIDENCE INTERVALS

# Confidence interval for average purchase hour
t.test(coffee$hour_of_day, conf.level = 0.95)

# One Sample t-test
#
# data:  coffee$hour_of_day
# t = 199.54, df = 3546, p-value < 2.2e-16
# alternative hypothesis: true mean is not equal to 0
# 95 percent confidence interval:
#  14.04641 14.32518
# sample estimates:
# mean of x
# 14.18579


# Confidence interval for average transaction amount
t.test(coffee$money, conf.level = 0.95)

# One Sample t-test
#
# data:  coffee$money
# t = 386.38, df = 3546, p-value < 2.2e-16
# alternative hypothesis: true mean is not equal to 0
# 95 percent confidence interval:
#  31.48464 31.80579
# sample estimates:
# mean of x
# 31.64522


# STEP 2: HYPOTHESIS TEST 1
# Is the average purchase hour different from 12 PM?

# H0: mu = 12
# H1: mu != 12

t.test(coffee$hour_of_day,
       mu = 12,
       alternative = "two.sided",
       conf.level = 0.95)

# One Sample t-test
#
# data:  coffee$hour_of_day
# t = 30.746, df = 3546, p-value < 2.2e-16
# alternative hypothesis: true mean is not equal to 12
# 95 percent confidence interval:
#  14.04641 14.32518
# sample estimates:
# mean of x
# 14.18579


# STEP 2: HYPOTHESIS TEST 2
# Is the proportion of afternoon purchases greater than 1/3?

# H0: p = 1/3
# H1: p > 1/3

afternoon <- sum(coffee$Time_of_Day == "Afternoon")
total <- nrow(coffee)

afternoon
# [1] 1205

total
# [1] 3547

prop.test(afternoon, total,
          p = 1/3,
          alternative = "greater",
          correct = FALSE)

# 1-sample proportions test without continuity correction
#
# data:  afternoon out of total, null probability 1/3
# X-squared = 0.65182, df = 1, p-value = 0.2097
# alternative hypothesis: true p is greater than 0.3333333
# 95 percent confidence interval:
#  0.3267698 1.0000000
# sample estimates:
#         p
#  0.3397237
