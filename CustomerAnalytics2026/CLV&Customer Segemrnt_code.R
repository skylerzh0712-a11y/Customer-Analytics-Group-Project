library(data.table)
library(dplyr)
library(lubridate)
library(ggplot2)
library(scales)

# Read data
df <- fread("group_assignment_2026.csv")

# ================================
# Initial data inspection
# ================================

dim(df)
names(df)
str(df)
head(df)
summary(df)

# Check duplicates
sum(duplicated(df))
sum(duplicated(df$OrderID))
# No duplicate orders are found

# Check missing values
colSums(is.na(df))
colMeans(is.na(df))

# Convert timestamp
df <- df %>%
  mutate(
    DeliveryTimestamp_raw = DeliveryTimestamp,
    DeliveryTimestamp = ymd_hms(DeliveryTimestamp, tz = "UTC")
  )
df <- df %>%
  filter(!is.na(DeliveryTimestamp))

df <- df %>%
  mutate(
    order_date = as.Date(DeliveryTimestamp),
    order_year = year(DeliveryTimestamp),
    order_month = floor_date(DeliveryTimestamp, unit = "month")
  )

sum(is.na(df$DeliveryTimestamp))

# Check abnormal values
sum(df$PriceIncVat <= 0, na.rm = TRUE)
sum(df$PriceExcVat <= 0, na.rm = TRUE)
# 98 transactions with non-positive order values. 
# These observations are likely associated with refunds, cancellations, or data entry errors, 
# and need to removed from the dataset to avoid distorting customer value calculations.

summary(df$PriceIncVat)
# Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
# 0.00   29.30   39.95   44.27   52.34 1211.85 
quantile(df$PriceIncVat, probs = c(0.5, 0.8, 0.9, 0.95, 0.99), na.rm = TRUE)
# 50%    80%    90%    95%    99% 
# 39.95  55.95  69.85  82.95 119.90 

summary(df$PriceExcVat)
# Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
# 0.00   26.87   36.65   40.59   47.98 1111.79 
quantile(df$PriceExcVat, probs = c(0.5, 0.8, 0.9, 0.95, 0.99), na.rm = TRUE)
# 50%      80%      90%      95%      99% 
# 36.6514  51.2844  64.0825  76.0552 110.0000 

# order values indicate a clear right-skewed distribution.
# Specifically, 95% of orders are below approximately 83, and 99% are below 120, 
# while the maximum value reaches 1211, indicating a long-tail distribution.

# ================================
# Data cleaning
# ================================
df_clean <- df %>%
  filter(PriceIncVat > 0, PriceExcVat > 0) %>%
  mutate(
    City = ifelse(is.na(City) | City == "", "Unknown", City),
    ZipCode = ifelse(is.na(ZipCode) | ZipCode == "", "Unknown", ZipCode)
  )

summary(df_clean$PriceIncVat)
sum(df_clean$PriceIncVat <= 0)

#  Visual checks
ggplot(df_clean, aes(x = PriceIncVat)) +
  geom_histogram(bins = 100) +
  labs(title = "Distribution of Order Value", x = "PriceIncVat", y = "Count") +
  theme_minimal()

df_clean %>% count(Channel, sort = TRUE)
df_clean %>% count(StoreName, sort = TRUE) %>% head(10)


monthly_orders <- df_clean %>% count(order_month)

ggplot(monthly_orders, aes(x = order_month, y = n)) +
  geom_line() +
  labs(title = "Monthly Order Trend", x = "Month", y = "Orders") +
  theme_minimal()

# =======
# CLV 
# =======
#  Create customer-level table
customer_df <- df_clean %>%
  group_by(CustomerID) %>%
  summarise(
    first_order = min(DeliveryTimestamp, na.rm = TRUE),
    last_order = max(DeliveryTimestamp, na.rm = TRUE),
    orders = n(),
    revenue = sum(PriceIncVat, na.rm = TRUE),
    avg_order_value = mean(PriceIncVat, na.rm = TRUE),
    stores_used = n_distinct(StoreName),
    channels_used = n_distinct(Channel),
    .groups = "drop"
  )


# Build lifecycle variables
snapshot_date <- max(df_clean$DeliveryTimestamp, na.rm = TRUE) + days(1)

customer_df <- customer_df %>%
  mutate(
    recency_days = as.numeric(difftime(snapshot_date, last_order, units = "days")),
    tenure_days = as.numeric(difftime(last_order, first_order, units = "days")),
    clv_proxy = revenue
  )

# Customer overview
customer_df %>%
  summarise(
    n_customers = n(),
    avg_orders = mean(orders),
    median_orders = median(orders),
    avg_revenue = mean(revenue),
    median_revenue = median(revenue),
    avg_aov = mean(avg_order_value),
    median_aov = median(avg_order_value),
    avg_recency = mean(recency_days),
    avg_tenure = mean(tenure_days),
    one_time_customer_ratio = mean(orders == 1)
  )
# n_customers = 875,558
# avg_orders = 2.22
# median_orders = 1
# avg_revenue = 98.3
# median_revenue = 56.2
# avg_aov = 46.2


## CLV Visualizations
# Distribution of Customer Revenue (CLV)
ggplot(customer_df, aes(x = revenue)) +
  geom_histogram(binwidth = 50, fill = "#2C7FB8", color = "black") +  
  coord_cartesian(xlim = c(0, 2000)) + 
  scale_y_continuous(labels = scales::label_comma()) +
  labs(
    title = "Distribution of Customer Revenue (CLV)",
    subtitle = "Most customers generate relatively low cumulative revenue",
    x = "Revenue",
    y = "Customer Count"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold"),
    plot.subtitle = element_text(color = "grey40"),
    axis.title = element_text(face = "bold"),
    axis.text = element_text(size = 10)
  ) -> p1

# Save the updated plot as an image
ggsave("clv_distribution.png", p1, width = 8, height = 5, dpi = 300)

pareto_df <- customer_df %>%
  arrange(desc(revenue)) %>%
  mutate(
    customer_rank = row_number(),
    customer_pct = customer_rank / n(),
    cum_revenue = cumsum(revenue),
    cum_revenue_pct = cum_revenue / sum(revenue)
  )

p_pareto <- ggplot(pareto_df, aes(x = customer_pct, y = cum_revenue_pct)) +
  geom_line(size = 1) +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "grey50") +
  scale_x_continuous(labels = percent_format()) +
  scale_y_continuous(labels = percent_format()) +
  labs(
    title = "Cumulative Revenue Contribution by Customers",
    subtitle = "A small share of customers contributes a disproportionate share of revenue",
    x = "Cumulative Share of Customers",
    y = "Cumulative Share of Revenue"
  ) +
  theme_minimal(base_size = 13)

ggsave("pareto_revenue_curve.png", p_pareto, width = 8, height = 5, dpi = 300)

orders_dist <- customer_df %>%
  mutate(order_bucket = ifelse(orders >= 10, "10+", as.character(orders))) %>%
  count(order_bucket) %>%
  mutate(order_bucket = factor(order_bucket, levels = c(as.character(1:9), "10+")))

p_orders <- ggplot(orders_dist, aes(x = order_bucket, y = n)) +
  geom_col(fill = "#4C78A8", color = "black") +
  scale_y_continuous(labels = label_comma()) +
  labs(
    title = "Distribution of Orders per Customer",
    subtitle = "Most customers place only one order",
    x = "Number of Orders",
    y = "Number of Customers"
  ) +
  theme_minimal(base_size = 13)

ggsave("orders_per_customer_distribution.png", p_orders, width = 8, height = 5, dpi = 300)

customer_recency_bucket <- customer_df %>%
  mutate(
    recency_bucket = case_when(
      recency_days <= 30 ~ "0-30 days",
      recency_days <= 60 ~ "31-60 days",
      recency_days <= 90 ~ "61-90 days",
      recency_days <= 180 ~ "91-180 days",
      TRUE ~ "180+ days"
    ),
    recency_bucket = factor(recency_bucket, 
                            levels = c("0-30 days", "31-60 days", "61-90 days", "91-180 days", "180+ days"),
                            ordered = TRUE)
  ) %>%
  group_by(recency_bucket) %>%
  summarise(
    customers = n(),
    avg_revenue = mean(revenue),
    median_revenue = median(revenue),
    avg_orders = mean(orders),
    .groups = "drop"
  )

p_recency_bucket <- ggplot(customer_recency_bucket, aes(x = recency_bucket, y = avg_revenue)) +
  geom_col(fill = "#4C78A8", color = "black") +
  scale_y_continuous(labels = scales::label_comma()) +
  labs(
    title = "Average Revenue by Recency Group",
    subtitle = "Recently active customers tend to be more valuable",
    x = "Days Since Last Order",
    y = "Average Revenue"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold"),
    plot.subtitle = element_text(color = "grey40"),
    axis.title = element_text(face = "bold")
  )

ggsave("avg_revenue_by_recency_bucket.png", p_recency_bucket, width = 8, height = 5, dpi = 300)

# ================================
# Customer Segments
# ================================
## Build RFM Model & RFM scoring
# CLV proxy = f(Recency, Frequency, Monetary)
customer_df <- customer_df %>%
  mutate(
    R_score = ntile(-recency_days, 5),
    F_score = ntile(orders, 5),
    M_score = ntile(revenue, 5),
    RFM_score = R_score + F_score + M_score,
    RFM_code = paste0(R_score, F_score, M_score)
  )

# Create RFM-based customer scores:
# - Recency: how recently the customer purchased
# - Frequency: how often the customer purchased
# - Monetary: how much the customer spent
customer_df <- customer_df %>%
  mutate(
    R_segment = case_when(
      recency_days <= 30  ~ "Very Active",
      recency_days <= 90  ~ "Active",
      recency_days <= 180 ~ "Warm",
      recency_days <= 365 ~ "At Risk",
      TRUE                ~ "Churned"
    ),
    
    segment = case_when(
      R_segment %in% c("Very Active", "Active") & orders >= 3 & M_score >= 4 ~ "Core High-Value",
      R_segment %in% c("Very Active", "Active") & orders >= 2 ~ "Loyal Customers",  # 合并了 orders == 2
      R_segment == "At Risk" & orders >= 2 ~ "At Risk",
      R_segment == "Churned" & orders == 1 ~ "Dormant One-time",
      TRUE ~ "Regular Customers"
    )
  )

# Segment summary
segment_summary <- customer_df %>%
  group_by(segment) %>%
  summarise(
    customers = n(),
    customer_share = n() / nrow(customer_df),
    total_revenue = sum(revenue, na.rm = TRUE),
    revenue_share = sum(revenue, na.rm = TRUE) / sum(customer_df$revenue, na.rm = TRUE),
    avg_orders = mean(orders, na.rm = TRUE),
    avg_revenue = mean(revenue, na.rm = TRUE),
    avg_aov = mean(avg_order_value, na.rm = TRUE),
    avg_recency = mean(recency_days, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(total_revenue))

segment_summary

