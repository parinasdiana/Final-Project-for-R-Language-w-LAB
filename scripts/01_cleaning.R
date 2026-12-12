# =============================================================================
# 01_cleaning.R  -  Part A: data acquisition, cleaning and joining
# PC25 Milestone 3 - Retail and E-commerce
#
# Input  (data/raw/, untouched downloads):
#   Olist Brazilian E-Commerce Public Dataset (Kaggle, CC BY-NC-SA 4.0)
#     olist_orders_dataset.csv, olist_order_items_dataset.csv,
#     olist_order_payments_dataset.csv, olist_order_reviews_dataset.csv,
#     olist_customers_dataset.csv, olist_products_dataset.csv,
#     olist_sellers_dataset.csv, product_category_name_translation.csv
#   PSA OpenSTAT Retail Prices of Agricultural Commodities (Cereals), monthly
#     any file named psa_*.csv (e.g. psa_retail_prices_cereals.csv)
#   The Olist CSVs may be loose in data/raw or still inside the Kaggle zip.
#
# Output (data/processed/):
#   analysis_data.csv / .rds    D1 + D2 joined, orders purchased in 2017
#   validation_data.csv / .rds  D4: same structure, orders purchased in 2018
#   psa_prices_monthly.csv / .rds     D3: tidy monthly time series
#   cleaning_log.csv            step, rows before, rows after, reason
#   na_report.csv, outlier_report.csv, join_checks.csv
#
# Run from the project root (open pc25-m3-retail.Rproj first).
# =============================================================================

library(tidyverse)
library(janitor)
library(lubridate)
library(here)

raw_dir  <- here("data", "raw")
proc_dir <- here("data", "processed")
dir.create(proc_dir, showWarnings = FALSE, recursive = TRUE)

# The Kaggle download is one zip (usually archive.zip). If the CSVs are not
# unzipped in data/raw, extract the zip to a temporary folder so that data/raw
# keeps the original download untouched.
olist_dir <- raw_dir
if (!file.exists(file.path(raw_dir, "olist_orders_dataset.csv"))) {
  zips <- list.files(raw_dir, pattern = "\\.zip$", full.names = TRUE)
  has_orders <- vapply(zips, function(z)
    "olist_orders_dataset.csv" %in% basename(unzip(z, list = TRUE)$Name), logical(1))
  if (!any(has_orders)) stop("Put the Olist zip from Kaggle (archive.zip) in data/raw")
  olist_dir <- file.path(tempdir(), "olist")
  unzip(zips[has_orders][1], exdir = olist_dir, junkpaths = TRUE)
}

read_raw <- function(file) {
  read_csv(file.path(olist_dir, file), show_col_types = FALSE,
           guess_max = 20000) |>
    clean_names()
}

# --- cleaning log helper -----------------------------------------------------
cleaning_log <- tibble(step = character(), dataset = character(),
                       rows_before = integer(), rows_after = integer(),
                       reason = character())
log_step <- function(step, dataset, before, after, reason) {
  cleaning_log <<- add_row(cleaning_log, step = step, dataset = dataset,
                           rows_before = as.integer(before),
                           rows_after = as.integer(after), reason = reason)
}

# =============================================================================
# 1. Import
# =============================================================================
orders    <- read_raw("olist_orders_dataset.csv")
items     <- read_raw("olist_order_items_dataset.csv")
payments  <- read_raw("olist_order_payments_dataset.csv")
reviews   <- read_raw("olist_order_reviews_dataset.csv")
customers <- read_raw("olist_customers_dataset.csv")
products  <- read_raw("olist_products_dataset.csv")
sellers   <- read_raw("olist_sellers_dataset.csv")
cat_tr    <- read_raw("product_category_name_translation.csv")

raw_tables <- list(orders = orders, items = items, payments = payments,
                   reviews = reviews, customers = customers,
                   products = products, sellers = sellers,
                   category_translation = cat_tr)

# Raw size of every table (used in the data inventory)
raw_sizes <- imap_dfr(raw_tables, \(df, nm)
  tibble(table = nm, rows = nrow(df), cols = ncol(df)))

# NA counts per variable for every raw table
na_report <- imap_dfr(raw_tables, \(df, nm)
  tibble(table = nm, variable = names(df),
         n_missing = colSums(is.na(df)),
         pct_missing = round(100 * colSums(is.na(df)) / nrow(df), 2))) |>
  filter(n_missing > 0)

# =============================================================================
# 2. Orders: status filter, types, duplicates, derived delivery variables
# =============================================================================
n0 <- nrow(orders)
orders <- distinct(orders)
log_step("Remove exact duplicate rows", "orders", n0, nrow(orders),
         "distinct() on all columns")

n0 <- nrow(orders)
orders <- orders |> filter(order_status == "delivered")
log_step("Keep delivered orders only", "orders", n0, nrow(orders),
         "Delivery time and lateness only exist for delivered orders")

# Make sure all timestamps are date-times (read_csv usually parses them)
ts_cols <- c("order_purchase_timestamp", "order_approved_at",
             "order_delivered_carrier_date", "order_delivered_customer_date",
             "order_estimated_delivery_date")
orders <- orders |> mutate(across(all_of(ts_cols), ~ as_datetime(.x)))

n0 <- nrow(orders)
orders <- orders |>
  filter(!is.na(order_delivered_customer_date), !is.na(order_purchase_timestamp))
log_step("Drop delivered orders with no delivery date", "orders", n0,
         nrow(orders), "Outcome (delivery days, late) cannot be computed")

orders <- orders |>
  mutate(
    delivery_days  = as.numeric(difftime(order_delivered_customer_date,
                                         order_purchase_timestamp,
                                         units = "days")),
    estimated_days = as.numeric(difftime(order_estimated_delivery_date,
                                         order_purchase_timestamp,
                                         units = "days")),
    late = as.integer(as_date(order_delivered_customer_date) >
                        as_date(order_estimated_delivery_date)),
    purchase_date  = as_date(order_purchase_timestamp),
    purchase_year  = year(order_purchase_timestamp),
    purchase_month = month(order_purchase_timestamp),
    peak_season    = factor(if_else(purchase_month %in% c(11, 12),
                                    "Nov-Dec", "Other months"),
                            levels = c("Other months", "Nov-Dec"))
  )

n0 <- nrow(orders)
orders <- orders |> filter(delivery_days >= 0, estimated_days > 0)
log_step("Drop impossible durations", "orders", n0, nrow(orders),
         "Negative delivery or estimate times are recording errors")

# =============================================================================
# 3. Order items -> one row per order (aggregate before joining)
# =============================================================================
n0 <- nrow(items)
items_order <- items |>
  group_by(order_id) |>
  arrange(desc(price), .by_group = TRUE) |>
  summarise(
    n_items        = n(),
    n_sellers      = n_distinct(seller_id),
    items_value    = sum(price),
    freight_value  = sum(freight_value),
    main_product_id = first(product_id),   # most expensive item in the order
    main_seller_id  = first(seller_id),
    .groups = "drop"
  )
log_step("Aggregate items to order level", "order_items", n0,
         nrow(items_order), "One row per order so the join key is unique")

# =============================================================================
# 4. Payments -> one row per order
# =============================================================================
n0 <- nrow(payments)
payments_order <- payments |>
  group_by(order_id) |>
  arrange(desc(payment_value), .by_group = TRUE) |>
  summarise(
    payment_type  = first(payment_type),          # method with largest amount
    installments  = max(payment_installments),
    payment_value = sum(payment_value),
    .groups = "drop"
  ) |>
  mutate(payment_type = na_if(payment_type, "not_defined"))
log_step("Aggregate payments to order level", "payments", n0,
         nrow(payments_order), "One row per order; main payment method kept")

# =============================================================================
# 5. Reviews -> latest review per order
# =============================================================================
n0 <- nrow(reviews)
reviews_order <- reviews |>
  mutate(review_answer_timestamp = as_datetime(review_answer_timestamp)) |>
  group_by(order_id) |>
  slice_max(review_answer_timestamp, n = 1, with_ties = FALSE) |>
  ungroup() |>
  select(order_id, review_score)
log_step("Keep latest review per order", "reviews", n0, nrow(reviews_order),
         "Some orders have more than one review")

# =============================================================================
# 6. D2 supplementary: products (+ English category names) and sellers
# =============================================================================
products_clean <- products |>
  left_join(cat_tr, by = "product_category_name") |>
  mutate(
    category    = coalesce(product_category_name_english,
                           product_category_name, "unknown"),
    volume_cm3  = product_length_cm * product_height_cm * product_width_cm
  ) |>
  select(product_id, category, product_weight_g, volume_cm3,
         product_photos_qty)

sellers_clean <- sellers |>
  mutate(seller_state = str_to_upper(str_trim(seller_state))) |>
  select(seller_id, seller_state)

customers_clean <- customers |>
  mutate(customer_state = str_to_upper(str_trim(customer_state))) |>
  select(customer_id, customer_unique_id, customer_state)

# Brazilian states -> 5 official macro-regions (IBGE)
region_lookup <- tribble(
  ~state, ~region,
  "AC","North","AP","North","AM","North","PA","North","RO","North",
  "RR","North","TO","North",
  "AL","Northeast","BA","Northeast","CE","Northeast","MA","Northeast",
  "PB","Northeast","PE","Northeast","PI","Northeast","RN","Northeast",
  "SE","Northeast",
  "DF","Central-West","GO","Central-West","MT","Central-West",
  "MS","Central-West",
  "ES","Southeast","MG","Southeast","RJ","Southeast","SP","Southeast",
  "PR","South","RS","South","SC","South"
)

# =============================================================================
# 7. Join everything, checking each join
# =============================================================================
join_checks <- tibble(join = character(), rows_before = integer(),
                      rows_after = integer(), unmatched = integer())
check_join <- function(name, before, after, unmatched) {
  join_checks <<- add_row(join_checks, join = name,
                          rows_before = as.integer(before),
                          rows_after = as.integer(after),
                          unmatched = as.integer(unmatched))
}

df <- orders
n0 <- nrow(df)
df <- df |> left_join(items_order, by = "order_id")
check_join("orders + items (order_id)", n0, nrow(df),
           nrow(anti_join(orders, items_order, by = "order_id")))

n0 <- nrow(df)
df <- df |> left_join(payments_order, by = "order_id")
check_join("+ payments (order_id)", n0, nrow(df),
           nrow(anti_join(orders, payments_order, by = "order_id")))

n0 <- nrow(df)
df <- df |> left_join(reviews_order, by = "order_id")
check_join("+ reviews (order_id)", n0, nrow(df),
           nrow(anti_join(orders, reviews_order, by = "order_id")))

n0 <- nrow(df)
df <- df |> left_join(customers_clean, by = "customer_id")
check_join("+ customers (customer_id)", n0, nrow(df),
           nrow(anti_join(orders, customers_clean, by = "customer_id")))

# D2 joins
n0 <- nrow(df)
df <- df |> left_join(products_clean, by = c("main_product_id" = "product_id"))
check_join("+ D2 products (product_id)", n0, nrow(df),
           nrow(anti_join(items_order, products_clean,
                          by = c("main_product_id" = "product_id"))))

n0 <- nrow(df)
df <- df |> left_join(sellers_clean, by = c("main_seller_id" = "seller_id"))
check_join("+ D2 sellers (seller_id)", n0, nrow(df),
           nrow(anti_join(items_order, sellers_clean,
                          by = c("main_seller_id" = "seller_id"))))

df <- df |>
  left_join(region_lookup, by = c("customer_state" = "state")) |>
  rename(customer_region = region) |>
  left_join(region_lookup, by = c("seller_state" = "state")) |>
  rename(seller_region = region) |>
  mutate(same_state = factor(if_else(customer_state == seller_state,
                                     "Same state", "Different state"),
                             levels = c("Same state", "Different state")))

# Row count must not grow through the joins
stopifnot(nrow(df) == nrow(orders))
log_step("Join orders, items, payments, reviews, customers, D2", "D1+D2",
         nrow(orders), nrow(df), "All left joins on unique keys; no row growth")

# =============================================================================
# 8. Missing values: decide per variable
# =============================================================================
n0 <- nrow(df)
df <- df |> filter(!is.na(items_value), !is.na(payment_type))
log_step("Drop orders with no items or no payment record", "D1+D2", n0,
         nrow(df), "Core order value / payment variables missing")

df <- df |>
  mutate(
    weight_imputed   = is.na(product_weight_g),
    product_weight_g = replace_na(product_weight_g,
                                  median(product_weight_g, na.rm = TRUE)),
    volume_cm3       = replace_na(volume_cm3, median(volume_cm3, na.rm = TRUE)),
    product_photos_qty = replace_na(product_photos_qty,
                                    median(product_photos_qty, na.rm = TRUE)),
    category         = replace_na(category, "unknown")
    # review_score: kept as NA (not imputed); review analyses drop those rows
  )

# =============================================================================
# 9. Outliers (IQR rule) - flagged, not removed
# =============================================================================
iqr_flag <- function(x) {
  q <- quantile(x, c(.25, .75), na.rm = TRUE); i <- q[2] - q[1]
  x < q[1] - 1.5 * i | x > q[2] + 1.5 * i
}
outlier_vars <- c("items_value", "freight_value", "delivery_days",
                  "estimated_days", "product_weight_g")
outlier_report <- map_dfr(outlier_vars, \(v) {
  x <- df[[v]]; q <- quantile(x, c(.25, .75), na.rm = TRUE); i <- q[2] - q[1]
  tibble(variable = v, q1 = q[1], q3 = q[2],
         lower_fence = q[1] - 1.5 * i, upper_fence = q[2] + 1.5 * i,
         n_outliers = sum(iqr_flag(x), na.rm = TRUE),
         pct_outliers = round(100 * mean(iqr_flag(x), na.rm = TRUE), 2))
})
df <- df |> mutate(delivery_outlier = iqr_flag(delivery_days))
# Decision coded here: keep all (they are real orders); skewed money / weight
# variables are log-transformed inside the models instead of being removed.

# =============================================================================
# 10. Types, final variable selection, D1 / D4 split by year
# =============================================================================
final <- df |>
  transmute(
    order_id, customer_unique_id, purchase_date, purchase_year,
    purchase_month, peak_season,
    customer_state, customer_region = factor(customer_region),
    seller_state, seller_region = factor(seller_region), same_state,
    payment_type = factor(payment_type), installments, payment_value,
    n_items, n_sellers, items_value, freight_value,
    category, product_weight_g, volume_cm3, product_photos_qty,
    weight_imputed, estimated_days, delivery_days, delivery_outlier,
    late, late_f = factor(if_else(late == 1, "Late", "On time"),
                          levels = c("On time", "Late")),
    review_score,
    low_review = as.integer(review_score <= 2)
  )

n0 <- nrow(final)
d1 <- final |> filter(purchase_year == 2017)
d4 <- final |> filter(purchase_year == 2018)
log_step("Split by purchase year: D1 = 2017, D4 = 2018", "D1 / D4", n0,
         nrow(d1) + nrow(d4),
         "2016 orders dropped: platform launch months, too few orders")

# =============================================================================
# 11. D3: PSA retail prices of agricultural commodities, monthly
# =============================================================================
source(here("scripts", "02_read_psa.R"))
psa_files <- list.files(raw_dir, pattern = "^psa_.*\\.csv$", full.names = TRUE)
if (length(psa_files) == 0) stop("Put the PSA OpenSTAT export (psa_*.csv) in data/raw")
psa_prices <- map_dfr(psa_files, read_psa_monthly) |>
  filter(!is.na(value)) |>
  distinct(file, series, date, .keep_all = TRUE)
log_step("Reshape PSA table wide -> long, drop non-numeric cells", "D3",
         NA, nrow(psa_prices), "pivot_longer(); '..' and blanks become NA")

# =============================================================================
# 12. Save
# =============================================================================
write_csv(d1, file.path(proc_dir, "analysis_data.csv"))
write_csv(d4, file.path(proc_dir, "validation_data.csv"))
write_csv(psa_prices, file.path(proc_dir, "psa_prices_monthly.csv"))
saveRDS(d1, file.path(proc_dir, "analysis_data.rds"))
saveRDS(d4, file.path(proc_dir, "validation_data.rds"))
saveRDS(psa_prices, file.path(proc_dir, "psa_prices_monthly.rds"))
write_csv(cleaning_log, file.path(proc_dir, "cleaning_log.csv"))
write_csv(na_report, file.path(proc_dir, "na_report.csv"))
write_csv(outlier_report, file.path(proc_dir, "outlier_report.csv"))
write_csv(join_checks, file.path(proc_dir, "join_checks.csv"))
write_csv(raw_sizes, file.path(proc_dir, "raw_table_sizes.csv"))

message("Cleaning done: D1 = ", nrow(d1), " orders, D4 = ", nrow(d4),
        " orders, D3 = ", nrow(psa_prices), " months.")
