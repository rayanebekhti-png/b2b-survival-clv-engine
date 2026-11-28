# 01_clean.R -----------------------------------------------------------------
# Load UCI Online Retail II, clean it, aggregate to customer-day level and
# derive the shared parameters (study end date, churn gap, landmark, holdout).
# Output: data/daily_tx.rds, data/cust_meta.rds, data/params.rds
# -----------------------------------------------------------------------------
suppressPackageStartupMessages({
  library(readxl)
  library(dplyr)
  library(stringr)
})

dir.create("data", showWarnings = FALSE)
dir.create("outputs", showWarnings = FALSE)

# Path to the Excel file: override with Sys.setenv(RETAIL_XLSX = "C:/.../online_retail_II.xlsx")
xlsx_path <- Sys.getenv("RETAIL_XLSX", unset = "data/online_retail_II.xlsx")
if (!file.exists(xlsx_path)) {
  stop("Dataset not found at '", xlsx_path, "'.\n",
       "Put online_retail_II.xlsx in data/ or run: Sys.setenv(RETAIL_XLSX = 'full/path/to/file.xlsx')")
}

# ---- 1. Load both sheets and remove the overlap between them -----------------
# The two sheets overlap (1-9 Dec 2010). Invoices already in sheet 1 are dropped
# from sheet 2, otherwise those orders are counted twice.
cat("Loading Excel sheets...\n")
s1 <- read_excel(xlsx_path, sheet = "Year 2009-2010") %>%
  mutate(Invoice = as.character(Invoice), StockCode = as.character(StockCode))
s2 <- read_excel(xlsx_path, sheet = "Year 2010-2011") %>%
  mutate(Invoice = as.character(Invoice), StockCode = as.character(StockCode))

n_overlap <- nrow(semi_join(s2, distinct(s1, Invoice), by = "Invoice"))
s2 <- anti_join(s2, distinct(s1, Invoice), by = "Invoice")

raw <- bind_rows(s1, s2) %>%
  rename(CustomerID = `Customer ID`)

# ---- 2. Clean ---------------------------------------------------------------
# Non-product stock codes (postage, manual adjustments, fees, test rows...)
non_product <- "^(POST|DOT|M|D|S|B|C2|CRUK|PADS|SAMPLES|BANK CHARGES|AMAZONFEE|ADJUST2?|TEST00\\d)$"

clean <- raw %>%
  filter(
    !is.na(CustomerID),                              # guest checkouts
    !str_starts(Invoice, "C"),                       # cancellations
    Quantity > 0,
    Price > 0,
    !str_detect(toupper(StockCode), non_product)     # fees, postage, adjustments
  ) %>%
  mutate(
    CustomerID = as.character(CustomerID),
    Date       = as.Date(InvoiceDate),
    Revenue    = Quantity * Price
  )

cat(sprintf("Rows: raw %s | overlap removed %s | after cleaning %s\n",
            format(nrow(s1) + nrow(s2) + n_overlap, big.mark = ","),
            format(n_overlap, big.mark = ","),
            format(nrow(clean), big.mark = ",")))

# ---- 3. Customer-day transactions (one row per customer per day) ------------
daily_tx <- clean %>%
  group_by(CustomerID, Date) %>%
  summarise(DailySpend = sum(Revenue), .groups = "drop")

# Region = most frequent country of the customer (UK vs International)
cust_region <- clean %>%
  count(CustomerID, Country, name = "lines") %>%
  group_by(CustomerID) %>%
  slice_max(lines, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  mutate(Region = if_else(Country == "United Kingdom", "Domestic (UK)", "International")) %>%
  select(CustomerID, Region)

# ---- 4. Shared parameters ---------------------------------------------------
study_end <- max(daily_tx$Date)

# Inter-purchase time -> churn gap at the 90th percentile (data-driven, not hard-coded)
ipt <- daily_tx %>%
  arrange(CustomerID, Date) %>%
  group_by(CustomerID) %>%
  mutate(Days = as.numeric(Date - lag(Date))) %>%
  ungroup() %>%
  filter(!is.na(Days), Days > 0) %>%
  pull(Days)

cat("\nInter-purchase time quantiles (days):\n")
print(quantile(ipt, c(0.5, 0.75, 0.9, 0.95)))

params <- list(
  study_end     = study_end,
  gap_days      = as.integer(ceiling(quantile(ipt, 0.90))),  # churn = silent longer than this
  landmark_days = 90L,                                       # covariates measured in first 90 days
  holdout_weeks = 26L                                        # CLV validation window = prediction horizon
)
cat("\nParameters:\n"); str(params)

# ---- 5. Customer-level table ------------------------------------------------
cust_meta <- daily_tx %>%
  group_by(CustomerID) %>%
  summarise(
    FirstPurchase = min(Date),
    LastPurchase  = max(Date),
    Frequency     = n(),
    TotalSpend    = sum(DailySpend),
    .groups = "drop"
  ) %>%
  left_join(cust_region, by = "CustomerID") %>%
  mutate(DaysSinceLast = as.numeric(study_end - LastPurchase))

saveRDS(daily_tx,  "data/daily_tx.rds")
saveRDS(cust_meta, "data/cust_meta.rds")
saveRDS(params,    "data/params.rds")

cat(sprintf("\nDone: %s customers, %s customer-day transactions, %s to %s\n",
            format(nrow(cust_meta), big.mark = ","),
            format(nrow(daily_tx), big.mark = ","),
            min(daily_tx$Date), study_end))
