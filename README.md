# PC25 Milestone 3: Industry Analytics & Predictive Dashboard
## Retail and E-commerce: late deliveries, freight costs and retail price

**Members:** Pariñas (leader), Diana D.; De Castro, Marwen C.; Froa, Jaymar C.; Mones, Vladimir L.; Onia, James L.
**School:** National Teachers College, School of Arts, Sciences and Technology

## Datasets

| ID | Dataset | Publisher | Link | Role |
|---|---|---|---|---|
| D1 | Olist orders, items, payments, reviews, customers: delivered orders purchased in 2017 | Olist via Kaggle | https://www.kaggle.com/datasets/olistbr/brazilian-ecommerce | Primary |
| D2 | Olist products, sellers and category translation tables | Olist via Kaggle | same as D1 | Supplementary (joined on product_id, seller_id) |
| D3 | Retail Prices of Agricultural Commodities (Cereals), 2018-based table, monthly 2018-2026; series used: NCR well-milled rice | Philippine Statistics Authority (OpenSTAT) | https://openstat.psa.gov.ph | Time series |
| D4 | Same Olist tables, orders purchased in 2018 | Olist via Kaggle | same as D1 | Validation |
| D5 | Retail Prices of Agricultural Commodities (Cereals), older table, monthly 2012-2021 | Philippine Statistics Authority (OpenSTAT) | https://openstat.psa.gov.ph | Comparison for D3 |

The Olist data is released under CC BY-NC-SA 4.0 (non-commercial use, which covers education). The PSA data is open government data.

## Getting the data (do this once)

1. **Olist:** download the zip from the Kaggle link above (you need a free Kaggle account). Unzip it and copy these files into `data/raw/`:
   - `olist_orders_dataset.csv`, `olist_order_items_dataset.csv`, `olist_order_payments_dataset.csv`,
     `olist_order_reviews_dataset.csv`, `olist_customers_dataset.csv`, `olist_products_dataset.csv`,
     `olist_sellers_dataset.csv`, `product_category_name_translation.csv`
   - You do not need `olist_geolocation_dataset.csv` (it is large and unused).
2. **PSA retail prices (two tables):** on OpenSTAT download both *Cereals: Retail Prices of Agricultural Commodities* tables (the 2018-based one, 2018 onwards, and the older one, 2012-2021) with NCR, well-milled rice and all months, saved as **Comma delimited (.csv)**. Put both in `data/raw/` with names starting with `psa_` (e.g. `psa_rice_prices_2018based.csv`, `psa_retail_prices_cereals.csv`). The table that reaches the latest month is used as D3, the other as D5. The Olist zip can stay zipped in `data/raw/`; the code extracts it.
3. Do not edit the files in `data/raw/`. Every change happens in code.

## How to run

1. Create a folder and put all the file in RStudio (this sets the working directory).
2. Install the packages once, in the Console:
   ```r
   install.packages(c("tidyverse", "janitor", "knitr", "rmarkdown", "car", "lmtest",
                      "effectsize", "emmeans", "caret", "pROC", "forecast",
                      "flexdashboard", "plotly", "DT", "here"))
   ```
3. Open `report.Rmd` and click **Knit or control shift K**. It runs `scripts/01_cleaning.R`, does Parts A to I, and saves `data/processed/dashboard_results.rds`.
4. Open `dashboard.Rmd` and click **Knit** (it needs the results file from step 3).

## Files

```
├── report.Rmd / report.html        technical report, Parts A to I
├── dashboard.Rmd / dashboard.html  executive dashboard (flexdashboard)
├── scripts/01_cleaning.R           Part A: import, clean, join, save
├── scripts/02_read_psa.R           reader for PSA OpenSTAT CSV exports
├── data/raw/                       original downloads (never edited)
├── data/processed/                 cleaned tables, logs and saved results
├── data/data_inventory.csv         dataset inventory
├── data/data_dictionary.csv        data dictionary
├── figures/                        charts saved when the report is knitted
└── slides/                         final presentation (PDF)
```

## Still to do by the group

Every box marked **✍️ GROUP TO WRITE** in `report.Rmd` (and the comments in `dashboard.Rmd`) is an interpretation, conclusion or recommendation. The course rules say these must be written by the group, not by an AI tool.
