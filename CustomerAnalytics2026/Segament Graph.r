# ===============================================================
library(data.table)
library(dplyr)
library(lubridate)
library(ggplot2)
library(scales)
library(tidyr)
library(forcats)
# ===============================================================
segment_colors <- c(
  "Core High-Value"    = "#2C7FB8",
  "Loyal Customers"    = "#41B6C4",
  "Potential Loyalists"= "#7FCDBB",
  "At Risk"            = "#FD8D3C",
  "Dormant One-time"   = "#BD0026",
  "Regular Customers"  = "#A8A8A8"
)

blue_color <- "#2C7FB8"
# ===============================================================

# ================================
# Lifecycle curve by segment 
# ================================

# 1: Join segment + first_order to transaction level
df_segmented <- df_clean %>%
  left_join(
    customer_df %>% select(CustomerID, segment, first_order),
    by = "CustomerID"
  )

# 2: Calculate lifecycle month for each transaction
# (how many months since the customer's first order)
df_segmented <- df_segmented %>%
  mutate(
    first_order_month = floor_date(as.Date(first_order), unit = "month"),
    tx_month          = floor_date(as.Date(DeliveryTimestamp), unit = "month"),
    lifecycle_month   = as.integer(
      interval(first_order_month, tx_month) %/% months(1)
    )
  )

# 3: Aggregate total revenue per segment × customer × lifecycle month
revenue_by_customer_month <- df_segmented %>%
  group_by(segment, CustomerID, lifecycle_month) %>%
  summarise(monthly_revenue = sum(PriceIncVat, na.rm = TRUE), .groups = "drop")

# 4: Average across all original customers in each segment
# Denominator = total customers in segment (including those inactive in month N)
segment_size <- customer_df %>%
  count(segment, name = "total_customers")

avg_revenue_lifecycle <- revenue_by_customer_month %>%
  group_by(segment, lifecycle_month) %>%
  summarise(total_revenue = sum(monthly_revenue), .groups = "drop") %>%
  left_join(segment_size, by = "segment") %>%
  mutate(avg_revenue_per_customer = total_revenue / total_customers)

segment_colors <- c(
  "Core High-Value"     = "#1a6faf",
  "Loyal Customers"     = "#2ca25f",
  "Potential Loyalists" = "#f0a500",
  "At Risk"             = "#d7301f",
  "Dormant One-time"    = "#a0a0a0",
  "Regular Customers"   = "#756bb1"
)

# 5: Plot (trim to first 24 lifecycle months for readability)
p_lifecycle <- ggplot(
  avg_revenue_lifecycle %>% filter(lifecycle_month > 0, lifecycle_month <= 24),
  aes(x = lifecycle_month, y = avg_revenue_per_customer, color = segment)
) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 1.8) +
  scale_color_manual(values = segment_colors) +
  scale_x_continuous(breaks = seq(0, 24, by = 3)) +
  scale_y_continuous(labels = scales::label_comma()) +
  labs(
    title    = "Average Revenue per Original Customer by Lifecycle Month",
    subtitle = "Denominator = all customers in segment (incl. inactive); month 0 = acquisition month",
    x        = "Lifecycle Month (0 = first purchase month)",
    y        = "Avg Revenue per Customer",
    color    = "Segment"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title    = element_text(face = "bold"),
    plot.subtitle = element_text(color = "grey40"),
    axis.title    = element_text(face = "bold"),
    legend.position = "right"
  )

p_lifecycle

ggsave("clv_lifecycle_avg_revenue_per_customer.png", p_lifecycle,
       width = 10, height = 6, dpi = 300)

# ================================================================
# 1. Channel × Segment  distribution
# ================================================================

# 1a. channel share of each segment
channel_segment <- df_clean %>%
  left_join(customer_df %>% select(CustomerID, segment), by = "CustomerID") %>%
  filter(!is.na(segment), !is.na(Channel), Channel != "") %>%
  group_by(segment, Channel) %>%
  summarise(orders = n(), .groups = "drop") %>%
  group_by(segment) %>%
  mutate(
    pct = orders / sum(orders),
    segment = factor(segment, levels = names(segment_colors))
  ) %>%
  ungroup()

p_channel <- ggplot(channel_segment, aes(x = segment, y = pct, fill = Channel)) +
  geom_col(position = "fill", width = 0.7) +
  scale_y_continuous(labels = percent_format()) +
  scale_x_discrete(guide = guide_axis(angle = 30)) +
  labs(
    title = "Channel Mix by Customer Segment",
    subtitle = "Share of orders placed via each channel, per segment",
    x = NULL,
    y = "Share of Orders",
    fill = "Channel"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title    = element_text(face = "bold"),
    plot.subtitle = element_text(color = "grey40"),
    legend.position = "right"
  )

# 1b. Heatmap ( order volumn absolute)
channel_segment_abs <- df_clean %>%
  left_join(customer_df %>% select(CustomerID, segment), by = "CustomerID") %>%
  filter(!is.na(segment), !is.na(Channel), Channel != "") %>%
  count(segment, Channel) %>%
  mutate(segment = factor(segment, levels = names(segment_colors)))

p_channel_heatmap <- ggplot(channel_segment_abs, aes(x = Channel, y = segment, fill = n)) +
  geom_tile(color = "white", linewidth = 0.5) +
  geom_text(aes(label = scales::comma(n)), size = 3.5, color = "white", fontface = "bold") +
  scale_fill_gradient(low = "#C6DBEF", high = "#084594", labels = label_comma()) +
  labs(
    title = "Order Volume: Channel × Segment",
    subtitle = "Absolute number of orders per channel–segment combination",
    x = "Channel", y = NULL, fill = "Orders"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title    = element_text(face = "bold"),
    plot.subtitle = element_text(color = "grey40"),
    axis.text.x   = element_text(angle = 30, hjust = 1)
  )

ggsave("channel_segment_mix.png",      p_channel,         width = 10, height = 6, dpi = 300)
ggsave("channel_segment_heatmap.png",  p_channel_heatmap, width = 9,  height = 5, dpi = 300)


# ================================================================
# 2. Top cities per segment
# ================================================================

# 2a. Top 8 cities within each segment（customer n.）
top_cities_by_segment <- customer_df %>%
  filter(!is.na(segment)) %>%
  left_join(
    df_clean %>%
      filter(!is.na(City), City != "Unknown") %>%
      group_by(CustomerID) %>%
      summarise(City = names(sort(table(City), decreasing = TRUE))[1],
                .groups = "drop"),
    by = "CustomerID"
  ) %>%
  filter(!is.na(City)) %>%
  count(segment, City) %>%
  group_by(segment) %>%
  slice_max(n, n = 8, with_ties = FALSE) %>%
  mutate(
    segment = factor(segment, levels = names(segment_colors)),
    City_ordered = paste(segment, City, sep = "___")
  ) %>%
  ungroup() %>%
  mutate(City_ordered = reorder(City_ordered, n))

p_top_cities <- ggplot(top_cities_by_segment,
                       aes(x = City_ordered, y = n, fill = segment)) +
  geom_col(show.legend = FALSE) +
  facet_wrap(~ segment, scales = "free", ncol = 2) +
  scale_x_discrete(labels = function(x) sub(".*___", "", x)) +
  scale_y_continuous(labels = label_comma()) +
  scale_fill_manual(values = segment_colors) +
  coord_flip() +
  labs(
    title = "Top 8 Cities per Customer Segment",
    subtitle = "Number of customers assigned their most-used city",
    x = NULL, y = "Customers"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title    = element_text(face = "bold"),
    plot.subtitle = element_text(color = "grey40"),
    strip.text    = element_text(face = "bold", size = 11)
  )

# 2b. Composition of segments in cities (Top 15 cities by total customer n.)
top15_cities <- customer_df %>%
  left_join(
    df_clean %>%
      filter(!is.na(City), City != "Unknown") %>%
      group_by(CustomerID) %>%
      summarise(City = names(sort(table(City), decreasing = TRUE))[1], .groups = "drop"),
    by = "CustomerID"
  ) %>%
  filter(!is.na(City)) %>%
  count(City) %>%
  slice_max(n, n = 15) %>%
  pull(City)

city_segment_profile <- customer_df %>%
  left_join(
    df_clean %>%
      filter(!is.na(City), City != "Unknown") %>%
      group_by(CustomerID) %>%
      summarise(City = names(sort(table(City), decreasing = TRUE))[1], .groups = "drop"),
    by = "CustomerID"
  ) %>%
  filter(City %in% top15_cities) %>%
  count(City, segment) %>%
  group_by(City) %>%
  mutate(pct = n / sum(n)) %>%
  ungroup() %>%
  mutate(segment = factor(segment, levels = names(segment_colors)))

p_city_profile <- ggplot(city_segment_profile,
                         aes(x = reorder(City, n, sum), y = pct, fill = segment)) +
  geom_col(width = 0.7) +
  coord_flip() +
  scale_y_continuous(labels = percent_format()) +
  scale_fill_manual(values = segment_colors) +
  labs(
    title = "Customer Segment Mix — Top 15 Cities",
    subtitle = "Cities ordered by total customer count",
    x = NULL, y = "Share of Customers", fill = "Segment"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title    = element_text(face = "bold"),
    plot.subtitle = element_text(color = "grey40")
  )

ggsave("top_cities_by_segment.png",   p_top_cities,      width = 14, height = 12, dpi = 300)
ggsave("city_segment_profile.png",    p_city_profile,    width = 11, height = 7,  dpi = 300)


# ================================================================
# 3. Store × Segment
# ================================================================

# 3a. primary store
customer_primary_store <- df_clean %>%
  filter(!is.na(StoreName), StoreName != "") %>%
  group_by(CustomerID) %>%
  summarise(
    primary_store = names(sort(table(StoreName), decreasing = TRUE))[1],
    primary_city  = names(sort(table(City),      decreasing = TRUE))[1],
    .groups = "drop"
  )

store_segment <- customer_df %>%
  left_join(customer_primary_store, by = "CustomerID") %>%
  filter(!is.na(primary_store))

# 3b. Store performance
store_summary <- store_segment %>%
  group_by(primary_store, primary_city) %>%
  summarise(
    total_customers   = n(),
    core_hv_count     = sum(segment == "Core High-Value"),
    loyal_count       = sum(segment == "Loyal Customers"),
    potential_count   = sum(segment == "Potential Loyalists"),
    at_risk_count     = sum(segment == "At Risk"),
    dormant_count     = sum(segment == "Dormant One-time"),
    core_hv_pct       = core_hv_count / total_customers,
    at_risk_pct       = at_risk_count / total_customers,
    dormant_pct       = dormant_count / total_customers,
    avg_revenue       = mean(revenue, na.rm = TRUE),
    total_revenue     = sum(revenue, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  filter(total_customers >= 30) %>%   
  arrange(desc(core_hv_count))

# 3c. Core HV % vs At Risk % matrix
p_store_matrix <- store_summary %>%
  slice_max(total_customers, n = 40) %>%
  ggplot(aes(x = at_risk_pct, y = core_hv_pct,
             size = total_customers, color = avg_revenue)) +
  geom_point(alpha = 0.75) +
  geom_vline(xintercept = median(store_summary$at_risk_pct),
             linetype = "dashed", color = "grey60", linewidth = 0.5) +
  geom_hline(yintercept = median(store_summary$core_hv_pct),
             linetype = "dashed", color = "grey60", linewidth = 0.5) +
  scale_x_continuous(labels = percent_format()) +
  scale_y_continuous(labels = percent_format()) +
  scale_size_continuous(range = c(3, 12), labels = label_comma()) +
  scale_color_gradient(low = "#FDD49E", high = "#7F0000", labels = label_dollar(prefix = "€")) +
  annotate("text", x = -Inf, y = Inf,  label = "High Value\nLow Risk",  hjust = -0.1, vjust = 1.3,
           color = "#2C7FB8", fontface = "bold", size = 3.5) +
  annotate("text", x = Inf,  y = Inf,  label = "High Value\nHigh Risk", hjust = 1.1,  vjust = 1.3,
           color = "#FD8D3C", fontface = "bold", size = 3.5) +
  annotate("text", x = -Inf, y = -Inf, label = "Low Value\nLow Risk",   hjust = -0.1, vjust = -0.3,
           color = "grey50", size = 3.5) +
  annotate("text", x = Inf,  y = -Inf, label = "Low Value\nHigh Risk",  hjust = 1.1,  vjust = -0.3,
           color = "#BD0026", fontface = "bold", size = 3.5) +
  labs(
    title = "Store Health Matrix: Core High-Value % vs At Risk %",
    subtitle = "Top 40 stores by customer count | Bubble size = total customers | Color = avg revenue per customer",
    x = "At Risk Customer %", y = "Core High-Value %",
    size = "Customers", color = "Avg Revenue"
  ) +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"),
        plot.subtitle = element_text(color = "grey40"))

ggsave("store_health_matrix.png",   p_store_matrix, width = 11, height = 8, dpi = 300)


# ================================================================
# 4. Dormant One-time first purchase month distribution
# ================================================================

# 4a. first purchase month distribution
dormant_first_purchase <- customer_df %>%
  filter(segment == "Dormant One-time") %>%
  mutate(first_order_month = floor_date(as.Date(first_order), "month"))

p_dormant_time <- dormant_first_purchase %>%
  count(first_order_month) %>%
  ggplot(aes(x = first_order_month, y = n)) +
  geom_col(fill = "#BD0026", alpha = 0.8) +
  geom_smooth(method = "loess", se = FALSE, color = "grey30",
              linewidth = 0.8, linetype = "dashed") +
  scale_x_date(date_breaks = "3 months", date_labels = "%b %Y") +
  scale_y_continuous(labels = label_comma()) +
  labs(
    title = "When Did Dormant One-time Buyers Make Their Only Purchase?",
    subtitle = "Monthly count of first (and only) purchases — dashed line shows trend",
    x = NULL, y = "Number of One-time Buyers"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title    = element_text(face = "bold"),
    plot.subtitle = element_text(color = "grey40"),
    axis.text.x   = element_text(angle = 45, hjust = 1)
  )

# 4b. cohort season
p_dormant_seasonal <- dormant_first_purchase %>%
  mutate(month_of_year = month(first_order, label = TRUE, abbr = TRUE)) %>%
  count(month_of_year) %>%
  ggplot(aes(x = month_of_year, y = n, group = 1)) +
  geom_col(fill = "#BD0026", alpha = 0.75, width = 0.7) +
  geom_line(color = "grey30", linewidth = 0.8) +
  geom_point(color = "grey30", size = 2.5) +
  scale_y_continuous(labels = label_comma()) +
  labs(
    title = "Seasonal Pattern of One-time Buyer Acquisition",
    subtitle = "Aggregated across all years — reveals promotional or seasonal spikes",
    x = "Month", y = "Dormant One-time Buyers Acquired"
  ) +
  theme_minimal(base_size = 13) +
  theme(plot.title    = element_text(face = "bold"),
        plot.subtitle = element_text(color = "grey40"))

# 4c. first purchase AOV, analyze whether it is because of the promotion
p_dormant_aov <- dormant_first_purchase %>%
  ggplot(aes(x = avg_order_value)) +
  geom_histogram(binwidth = 5, fill = "#BD0026", color = "white", alpha = 0.8) +
  geom_vline(xintercept = mean(customer_df$avg_order_value, na.rm = TRUE),
             linetype = "dashed", color = "#2C7FB8", linewidth = 1) +
  annotate("text", x = mean(customer_df$avg_order_value) + 3, y = Inf,
           label = "Overall avg AOV", color = "#2C7FB8", hjust = 0, vjust = 2, size = 3.5) +
  coord_cartesian(xlim = c(0, 120)) +
  scale_x_continuous(labels = label_dollar(prefix = "€")) +
  scale_y_continuous(labels = label_comma()) +
  labs(
    title = "AOV Distribution of Dormant One-time Buyers",
    subtitle = "vs overall average — lower AOV suggests price-driven / promotional acquisition",
    x = "Average Order Value (€)", y = "Count"
  ) +
  theme_minimal(base_size = 13) +
  theme(plot.title    = element_text(face = "bold"),
        plot.subtitle = element_text(color = "grey40"))

ggsave("dormant_first_purchase_timeline.png", p_dormant_time,     width = 12, height = 5, dpi = 300)
ggsave("dormant_seasonal_pattern.png",        p_dormant_seasonal, width = 9,  height = 5, dpi = 300)
ggsave("dormant_aov_distribution.png",        p_dormant_aov,      width = 9,  height = 5, dpi = 300)


# ================================================================
# 5. Recency distribution（At Risk & Dormant One-time）
# ================================================================

# 5a. segment recency distribution
p_recency_all <- customer_df %>%
  filter(segment %in% c("At Risk", "Dormant One-time")) %>%
  mutate(segment = factor(segment, levels = names(segment_colors))) %>%
  ggplot(aes(x = recency_days, fill = segment)) +
  geom_histogram(binwidth = 30, color = "white", alpha = 0.85, position = "identity") +
  scale_fill_manual(values = segment_colors) +
  scale_x_continuous(breaks = c(90, 180, 365, 500, 730),
                     labels = c("90d", "180d", "1yr", "500d", "2yr")) +
  scale_y_continuous(labels = label_comma()) +
  geom_vline(xintercept = c(90, 180, 365), linetype = "dashed",
             color = "grey40", linewidth = 0.5) +
  facet_wrap(~ segment, scales = "free_y", ncol = 1) +
  labs(
    title = "Recency Distribution: At Risk & Dormant One-time Segments",
    subtitle = "Days since last purchase | Dashed lines at 90d, 180d, 1yr",
    x = "Days Since Last Purchase", y = "Number of Customers"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title      = element_text(face = "bold"),
    plot.subtitle   = element_text(color = "grey40"),
    strip.text      = element_text(face = "bold"),
    legend.position = "none"
  )

# 5b. Within At Risk：Just enter vs. Deep Sleep
at_risk_recency_bands <- customer_df %>%
  filter(segment == "At Risk") %>%
  mutate(
    recency_band = case_when(
      recency_days <= 120 ~ "Just entered (91–120d)\nHigh recovery potential",
      recency_days <= 180 ~ "Moderate risk (121–180d)\nStill reachable",
      recency_days <= 270 ~ "High risk (181–270d)\nDifficult to recover",
      TRUE                ~ "Critical (270–365d)\nLow recovery chance"
    ),
    recency_band = factor(recency_band, levels = c(
      "Just entered (91–120d)\nHigh recovery potential",
      "Moderate risk (121–180d)\nStill reachable",
      "High risk (181–270d)\nDifficult to recover",
      "Critical (270–365d)\nLow recovery chance"
    ))
  ) %>%
  count(recency_band) %>%
  mutate(pct = n / sum(n))

p_at_risk_bands <- ggplot(at_risk_recency_bands,
                          aes(x = recency_band, y = n, fill = recency_band)) +
  geom_col(width = 0.65) +
  geom_text(aes(label = paste0(comma(n), "\n(", percent(pct, 0.1), ")")),
            vjust = -0.4, size = 3.5, fontface = "bold") +
  scale_fill_manual(values = c("#FDCC8A", "#FC8D59", "#E34A33", "#B30000")) +
  scale_y_continuous(labels = label_comma(), expand = expansion(mult = c(0, 0.15))) +
  labs(
    title = "At Risk Customers: Recency Band Breakdown",
    subtitle = "How many are still recoverable vs deeply lapsed?",
    x = NULL, y = "Number of Customers"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title      = element_text(face = "bold"),
    plot.subtitle   = element_text(color = "grey40"),
    legend.position = "none",
    axis.text.x     = element_text(size = 10)
  )

ggsave("recency_at_risk_dormant.png",  p_recency_all,      width = 10, height = 8,  dpi = 300)
ggsave("at_risk_recency_bands.png",    p_at_risk_bands,    width = 10, height = 6,  dpi = 300)


# ================================================================
# 6. Multi-store vs Single-store behavior analysis
# ================================================================

customer_df <- customer_df %>%
  mutate(
    store_behavior = case_when(
      stores_used == 1 ~ "Single-store",
      stores_used == 2 ~ "2 stores",
      stores_used >= 3 ~ "3+ stores"
    ),
    store_behavior = factor(store_behavior,
                            levels = c("Single-store", "2 stores", "3+ stores"))
  )

multi_store_summary <- customer_df %>%
  group_by(store_behavior) %>%
  summarise(
    n           = n(),
    pct         = n() / nrow(customer_df),
    avg_orders  = mean(orders),
    avg_revenue = mean(revenue)
  )

print(multi_store_summary)


# ================================================================
# 7. Threshold Sanity Check
# ================================================================

# 7a. Orders distribution
cat("\n--- Orders distribution ---\n")
order_table <- table(customer_df$orders)
order_pct   <- prop.table(order_table)
order_cumul <- cumsum(order_pct)
print(data.frame(
  orders     = as.integer(names(order_table)),
  count      = as.integer(order_table),
  pct        = percent(as.numeric(order_pct),   0.1),
  cumulative = percent(as.numeric(order_cumul), 0.1)
) %>% filter(orders <= 15))

# 7b. recency density + threshold line
p_recency_density <- ggplot(customer_df, aes(x = recency_days)) +
  geom_density(fill = blue_color, alpha = 0.35, color = blue_color) +
  geom_vline(xintercept = c(30, 90, 180, 365),
             linetype = "dashed", color = "#BD0026", linewidth = 0.7) +
  annotate("text", x = c(30, 90, 180, 365) + 8,
           y = Inf,
           label = c("30d\nVery Active|Active",
                     "90d\nActive|Warm",
                     "180d\nWarm|At Risk",
                     "365d\nAt Risk|Churned"),
           vjust = 2, hjust = 0, size = 3, color = "#BD0026") +
  coord_cartesian(xlim = c(0, 800)) +
  scale_x_continuous(breaks = c(0, 30, 90, 180, 365, 500, 700)) +
  labs(
    title = "Recency Density with Segment Threshold Lines",
    subtitle = "Do thresholds align with natural breaks in the distribution?",
    x = "Days Since Last Purchase", y = "Density"
  ) +
  theme_minimal(base_size = 13) +
  theme(plot.title    = element_text(face = "bold"),
        plot.subtitle = element_text(color = "grey40"))

ggsave("recency_density_thresholds.png",  p_recency_density,   width = 11, height = 5, dpi = 300)
