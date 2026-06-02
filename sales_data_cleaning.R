# =============================================================================
# STEP 1: DATA CLEANING & VALIDATION — Sales.csv
# =============================================================================

# ── 0. LIBRARIES ──────────────────────────────────────────────────────────────
library(tidyverse)
library(lubridate)
library(janitor)
library(skimr)

# ── 1. LOAD DATA ──────────────────────────────────────────────────────────────
df_raw <- read_csv("Sales.csv", show_col_types = FALSE)

cat("=== RAW DATA DIMENSIONS ===\n")
cat(sprintf("Rows: %d | Columns: %d\n\n", nrow(df_raw), ncol(df_raw)))


# =============================================================================
# VALIDATION 1: DUPLICATE RECORDS
# =============================================================================
cat("=== VALIDATION 1: DUPLICATE RECORDS ===\n")

dup_rows      <- sum(duplicated(df_raw))
dup_customers <- sum(duplicated(df_raw$CustomerID))

cat(sprintf("Duplicate rows:        %d\n", dup_rows))
cat(sprintf("Duplicate CustomerIDs: %d\n\n", dup_customers))

# Flag and remove duplicates if any
df_clean <- df_raw %>% distinct(CustomerID, .keep_all = TRUE)
cat(sprintf("Rows after deduplication: %d\n\n", nrow(df_clean)))


# =============================================================================
# VALIDATION 2: MISSING VALUES
# =============================================================================
cat("=== VALIDATION 2: MISSING VALUES ===\n")

missing_summary <- df_clean %>%
  summarise(across(everything(), ~ sum(is.na(.)))) %>%
  pivot_longer(everything(), names_to = "column", values_to = "missing_count") %>%
  filter(missing_count > 0) %>%
  mutate(missing_pct = round(missing_count / nrow(df_clean) * 100, 2))

if (nrow(missing_summary) == 0) {
  cat("✓ No missing values found across all columns.\n\n")
} else {
  cat("Columns with missing values:\n")
  print(missing_summary)
  cat("\n")
}


# =============================================================================
# VALIDATION 3: DATE PARSING & LOGICAL DATE ORDER
# =============================================================================
cat("=== VALIDATION 3: DATE PARSING & LOGICAL DATE ORDER ===\n")

df_clean <- df_clean %>%
  mutate(
    FIRST_ORDER_DATE  = mdy(FIRST_ORDER_DATE),
    LATEST_ORDER_DATE = mdy(LATEST_ORDER_DATE)
  )

date_parse_fails <- df_clean %>%
  filter(is.na(FIRST_ORDER_DATE) | is.na(LATEST_ORDER_DATE)) %>%
  nrow()

date_order_fails <- df_clean %>%
  filter(LATEST_ORDER_DATE < FIRST_ORDER_DATE) %>%
  nrow()

future_dates <- df_clean %>%
  filter(LATEST_ORDER_DATE > Sys.Date()) %>%
  nrow()

cat(sprintf("Date parse failures:                     %d\n", date_parse_fails))
cat(sprintf("Records where latest < first order date: %d\n", date_order_fails))
cat(sprintf("Records with future latest order date:   %d\n\n", future_dates))

# Add derived field: customer tenure in days
df_clean <- df_clean %>%
  mutate(CUSTOMER_TENURE_DAYS = as.integer(LATEST_ORDER_DATE - FIRST_ORDER_DATE))


# =============================================================================
# VALIDATION 4: NEGATIVE OR ZERO VALUES IN NUMERIC FIELDS
# =============================================================================
cat("=== VALIDATION 4: NEGATIVE / ZERO VALUES ===\n")

numeric_cols <- df_clean %>% select(where(is.numeric)) %>% names()

neg_check <- df_clean %>%
  summarise(across(all_of(numeric_cols), ~ sum(. < 0, na.rm = TRUE))) %>%
  pivot_longer(everything(), names_to = "column", values_to = "neg_count") %>%
  filter(neg_count > 0)

zero_revenue <- sum(df_clean$REVENUE == 0)
zero_orders  <- sum(df_clean$TOTAL_ORDERS == 0)

if (nrow(neg_check) == 0) {
  cat("✓ No negative values found in any numeric column.\n")
} else {
  cat("Columns with negative values:\n")
  print(neg_check)
}
cat(sprintf("Customers with zero revenue: %d\n", zero_revenue))
cat(sprintf("Customers with zero orders:  %d\n\n", zero_orders))


# =============================================================================
# VALIDATION 5: REVENUE CROSS-CHECK (DAY / WEEK / TIME BREAKDOWNS)
# =============================================================================
cat("=== VALIDATION 5: REVENUE BREAKDOWN RECONCILIATION ===\n")

# Tolerance: floating point differences < 0.01 are acceptable
tolerance <- 0.01

# 5a: Day-of-week revenue sum vs REVENUE
df_clean <- df_clean %>%
  mutate(
    DAY_REVENUE_SUM = MONDAY_REVENUE + TUESDAY_REVENUE + WEDNESDAY_REVENUE +
      THURSDAY_REVENUE + FRIDAY_REVENUE + SATURDAY_REVENUE + SUNDAY_REVENUE,
    DAY_REVENUE_DIFF = abs(REVENUE - DAY_REVENUE_SUM)
  )

day_mismatch <- sum(df_clean$DAY_REVENUE_DIFF > tolerance)

# 5b: Week-of-month revenue sum vs REVENUE
df_clean <- df_clean %>%
  mutate(
    WEEK_REVENUE_SUM = WEEK1_DAY01_DAY07_REVENUE + WEEK2_DAY08_DAY15_REVENUE +
      WEEK3_DAY16_DAY23_REVENUE  + WEEK4_DAY24_DAY31_REVENUE,
    WEEK_REVENUE_DIFF = abs(REVENUE - WEEK_REVENUE_SUM)
  )

week_mismatch <- sum(df_clean$WEEK_REVENUE_DIFF > tolerance)

# 5c: Time-of-day revenue sum vs REVENUE
df_clean <- df_clean %>%
  mutate(
    TIME_REVENUE_SUM = TIME_0000_0600_REVENUE + TIME_0601_1200_REVENUE +
      TIME_1200_1800_REVENUE  + TIME_1801_2359_REVENUE,
    TIME_REVENUE_DIFF = abs(REVENUE - TIME_REVENUE_SUM)
  )

time_mismatch <- sum(df_clean$TIME_REVENUE_DIFF > tolerance)

cat(sprintf("Day-of-week revenue mismatches:  %d\n", day_mismatch))
cat(sprintf("Week-of-month revenue mismatches:%d\n", week_mismatch))
cat(sprintf("Time-of-day revenue mismatches:  %d\n\n", time_mismatch))

# Drop helper diff columns (keep dataset clean)
df_clean <- df_clean %>%
  select(-DAY_REVENUE_DIFF, -WEEK_REVENUE_DIFF, -TIME_REVENUE_DIFF,
         -DAY_REVENUE_SUM, -WEEK_REVENUE_SUM, -TIME_REVENUE_SUM)


# =============================================================================
# VALIDATION 6: AVERAGE ORDER VALUE CONSISTENCY
# =============================================================================
cat("=== VALIDATION 6: AVERAGE ORDER VALUE CONSISTENCY ===\n")

df_clean <- df_clean %>%
  mutate(
    AOV_CALC  = round(REVENUE / TOTAL_ORDERS, 2),
    AOV_DIFF  = abs(AVERAGE_ORDER_VALUE - AOV_CALC)
  )

aov_mismatch <- sum(df_clean$AOV_DIFF > tolerance, na.rm = TRUE)

cat(sprintf("AOV mismatches (|reported - computed| > %.2f): %d\n\n", tolerance, aov_mismatch))

df_clean <- df_clean %>% select(-AOV_CALC, -AOV_DIFF)


# =============================================================================
# VALIDATION 7: OUTLIER DETECTION
# =============================================================================
cat("=== VALIDATION 7: OUTLIER DETECTION ===\n")

outlier_check <- function(col, label) {
  q1  <- quantile(col, 0.25, na.rm = TRUE)
  q3  <- quantile(col, 0.75, na.rm = TRUE)
  iqr <- q3 - q1
  low <- q1 - 3 * iqr
  high<- q3 + 3 * iqr
  n_out <- sum(col < low | col > high, na.rm = TRUE)
  cat(sprintf("  %-35s outliers (3×IQR): %d  [fence: %.2f – %.2f]\n", label, n_out, low, high))
}

cat("IQR-based outlier counts (3× IQR fence):\n")
outlier_check(df_clean$REVENUE,             "REVENUE")
outlier_check(df_clean$AVERAGE_ORDER_VALUE, "AVERAGE_ORDER_VALUE")
outlier_check(df_clean$TOTAL_ORDERS,        "TOTAL_ORDERS")
outlier_check(df_clean$AVERAGESHIPPING,     "AVERAGESHIPPING")
cat("\n")

# Flag extreme revenue outliers (above 99th percentile) for review
p99 <- quantile(df_clean$REVENUE, 0.99)
df_clean <- df_clean %>%
  mutate(REVENUE_OUTLIER_FLAG = if_else(REVENUE > p99, TRUE, FALSE))

cat(sprintf("Customers flagged as revenue outliers (>99th pctile = %.2f): %d\n\n", p99,
            sum(df_clean$REVENUE_OUTLIER_FLAG)))


# =============================================================================
# VALIDATION 8: CHURN RISK FLAG
# =============================================================================
cat("=== VALIDATION 8: CHURN RISK FLAGGING ===\n")

# Customers where days since last order is 3× their avg days between orders
# are considered at high churn risk
df_clean <- df_clean %>%
  mutate(
    CHURN_RISK_RATIO = round(DAYSSINCELASTORDER / AVGDAYSBETWEENORDERS, 2),
    CHURN_RISK_FLAG  = case_when(
      CHURN_RISK_RATIO >= 3 ~ "HIGH",
      CHURN_RISK_RATIO >= 1.5 ~ "MEDIUM",
      TRUE ~ "LOW"
    )
  )

churn_summary <- df_clean %>%
  count(CHURN_RISK_FLAG) %>%
  mutate(pct = round(n / sum(n) * 100, 1))

cat("Churn risk distribution:\n")
print(churn_summary)
cat("\n")


# =============================================================================
# VALIDATION 9: ORDER COUNT CROSS-CHECK (DAY / WEEK / TIME)
# =============================================================================
cat("=== VALIDATION 9: ORDER COUNT RECONCILIATION ===\n")

df_orders_check <- df_clean %>%
  mutate(
    DAY_ORDERS_SUM  = MONDAY_ORDERS + TUESDAY_ORDERS + WEDNESDAY_ORDERS +
      THURSDAY_ORDERS + FRIDAY_ORDERS + SATURDAY_ORDERS + SUNDAY_ORDERS,
    WEEK_ORDERS_SUM = WEEK1_DAY01_DAY07_ORDERS + WEEK2_DAY08_DAY15_ORDERS +
      WEEK3_DAY16_DAY23_ORDERS  + WEEK4_DAY24_DAY31_ORDERS,
    TIME_ORDERS_SUM = TIME_0000_0600_ORDERS + TIME_0601_1200_ORDERS +
      TIME_1200_1800_ORDERS  + TIME_1801_2359_ORDERS
  )

day_order_mismatch  <- sum(df_orders_check$DAY_ORDERS_SUM  != df_orders_check$TOTAL_ORDERS)
week_order_mismatch <- sum(df_orders_check$WEEK_ORDERS_SUM != df_orders_check$TOTAL_ORDERS)
time_order_mismatch <- sum(df_orders_check$TIME_ORDERS_SUM != df_orders_check$TOTAL_ORDERS)

cat(sprintf("Day-of-week order count mismatches:  %d\n", day_order_mismatch))
cat(sprintf("Week-of-month order count mismatches:%d\n", week_order_mismatch))
cat(sprintf("Time-of-day order count mismatches:  %d\n\n", time_order_mismatch))


# =============================================================================
# FINAL SUMMARY
# =============================================================================
cat("=== FINAL CLEANED DATASET SUMMARY ===\n")
cat(sprintf("Final row count:    %d\n", nrow(df_clean)))
cat(sprintf("Final column count: %d (original 41 + derived fields)\n", ncol(df_clean)))
cat("\nDerived columns added:\n")
cat("  - CUSTOMER_TENURE_DAYS  : days between first and latest order\n")
cat("  - REVENUE_OUTLIER_FLAG  : TRUE if revenue > 99th percentile\n")
cat("  - CHURN_RISK_RATIO      : DAYSSINCELASTORDER / AVGDAYSBETWEENORDERS\n")
cat("  - CHURN_RISK_FLAG       : HIGH / MEDIUM / LOW churn risk\n\n")

skim(df_clean %>% select(REVENUE, TOTAL_ORDERS, AVERAGE_ORDER_VALUE,
                         DAYSSINCELASTORDER, AVGDAYSBETWEENORDERS,
                         CUSTOMER_TENURE_DAYS, CHURN_RISK_RATIO))


# =============================================================================
# EXPORT CLEANED FILE
# =============================================================================
write_csv(df_clean, "Sales_cleaned.csv")
cat("\n✓ Cleaned dataset saved to: Sales_cleaned.csv\n")