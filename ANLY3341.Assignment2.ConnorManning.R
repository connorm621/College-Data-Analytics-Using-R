# Assignment 2
# Connor Manning
# 10/6/2024

library(tidyverse)
library(completejourney)
install.packages("tinytex")
tinytex::install_tinytex()

transactions <- transactions_sample
transactions
products
#question 1

transactions <- transactions_sample %>%
  mutate(
    regular_price = (sales_value + retail_disc + coupon_match_disc) / quantity,
    loyalty_price = (sales_value + coupon_match_disc) / quantity,
    coupon_price = (sales_value - coupon_disc) / quantity
  )

largest_loyalty_price <- transactions %>%
  arrange(desc(loyalty_price)) %>%
  slice_head()
largest_loyalty_price

largest_loyalty_price_2 <- transactions %>%
  filter(quantity > 0) %>%
  arrange(desc(loyalty_price)) %>%
  slice_head()
largest_loyalty_price_2

regular_price_1 <- transactions %>%
  filter(regular_price <= 1) %>%
  summarise(count = n_distinct(product_id))
print(regular_price_1)

loyalty_price_1 <- transactions %>%
  filter(loyalty_price <= 1) %>%
  summarise(count = n_distinct(product_id))
print(loyalty_price_1)

coupon_price_1 <- transactions %>%
  filter(coupon_price <= 1) %>%
  summarise(count = n_distinct(product_id))
print(coupon_price_1)

basket_totals <- transactions %>%
  group_by(basket_id) %>%
  summarise(total_sales = sum(sales_value), .groups = 'drop')

prop_over_10 <- basket_totals %>%
  summarise(proportion = mean(total_sales > 10))
print(prop_over_10)

prop_over_20 <- basket_totals %>%
  summarise(proportion = mean(total_sales > 20))
print(prop_over_20)

# Question 2
library(readxl)
library(dplyr)

sheets <- excel_sheets("C:/Users/conno/Downloads/mbta.xlsx")
print(sheets)

mbta <- read_excel("C:/Users/conno/Downloads/mbta.xlsx", na = "NA", skip = 1)

str(mbta)

head(mbta)

summary(mbta)

colSums(is.na(mbta))

mbta_cleaned <- mbta[-c(1, 7, 11), ]

mbta_cleaned <- mbta_cleaned[, -1]

dim(mbta_cleaned)

head(mbta_cleaned)

mbta_long <- mbta_cleaned %>%
  pivot_longer(
    cols = -mode,  # Pivot all columns except 'mode'
    names_to = "date",
    values_to = "thou_riders",
    values_transform = list(thou_riders = as.character)  # Convert all values to character
  )

dim(mbta_long)

mbta_long <- mbta_long %>%
  separate(date, into = c("year", "month"), sep = "-")

mbta_long %>%
  filter(is.na(thou_riders)) %>%
  select(mode, year, month, thou_riders)

head(mbta_long)

incorrect_row <- mbta_long %>%
  filter(mode == "BOAT", thou_riders > 30)
print(incorrect_row)

mbta_long <- mbta_long %>%
  mutate(thou_riders = as.numeric(thou_riders))

mbta_long <- mbta_long %>%
  mutate(thou_riders = ifelse(mode == "BOAT" & thou_riders > 30, 4, thou_riders))

avg_ridership_mode <- mbta_long %>%
  group_by(mode) %>%
  summarise(avg_ridership = mean(thou_riders, na.rm = TRUE))
print(avg_ridership_mode)

avg_ridership_january <- mbta_long %>%
  filter(month == "Jan") %>%
  group_by(mode) %>%
  summarise(avg_ridership = mean(thou_riders, na.rm = TRUE))
print(avg_ridership_january)

max_boat_year <- mbta_long %>%
  filter(mode == "BOAT") %>%
  group_by(year) %>%
  summarise(total_ridership = sum(thou_riders, na.rm = TRUE)) %>%
  arrange(desc(total_ridership)) %>%
  slice(1)
print(max_boat_year)

max_heavy_rail_month <- mbta_long %>%
  filter(mode == "HEAVY RAIL") %>%
  group_by(month) %>%
  summarise(avg_ridership = mean(thou_riders, na.rm = TRUE)) %>%
  arrange(desc(avg_ridership)) %>%
  slice(1)
print(max_heavy_rail_month)

