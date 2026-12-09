# prep_cube.R
#
# Builds the data behind the dashboard.
#
# The idea: instead of querying PUDL every time someone moves a filter, we
# aggregate ONCE into a summary table grouped by every dimension we want to
# filter on. The app then slices that table in memory. Filtering is instant and
# the app never holds a raw row, so RAM is a non-issue at runtime.
#
# Each quarter is processed separately and written to parts/ as it finishes, so
# the job is resumable. If it dies at quarter 40, rerun it and it picks up at 40.
#
# ---------------------------------------------------------------------------
# CONFIGURE THESE TWO LINES
# ---------------------------------------------------------------------------
# Laptop trial  : QUARTERS <- TRIAL_Q   MEM <- "4GB"    (~15 min)
# Full PC run   : QUARTERS <- ALL_Q     MEM <- "12GB"   (2-3 hours)

library(duckdb); library(DBI); library(dplyr)

ALL_Q   <- c("2013q3", "2013q4",
             paste0(rep(2014:2025, each = 4), "q", 1:4),
             "2026q1", "2026q2")
TRIAL_Q <- c("2015q1", "2019q1", "2022q1", "2024q1")   # one per era

QUARTERS <- ALL_Q       # TRIAL_Q for a quick 4-quarter run
MEM      <- "16GB"      # "4GB" on a laptop
# ---------------------------------------------------------------------------

con <- dbConnect(duckdb())
invisible(dbExecute(con, "INSTALL httpfs;"))
invisible(dbExecute(con, "LOAD httpfs;"))
invisible(dbExecute(con, sprintf("SET memory_limit='%s';", MEM)))
invisible(dbExecute(con, "SET preserve_insertion_order=false;"))

BASE <- "https://s3.us-west-2.amazonaws.com/pudl.catalyst.coop/ferceqr"
eqr  <- function(tb, yq) sprintf("%s/%s/%s.parquet", BASE, tb, yq)

dir.create("Dashboard/parts", recursive = TRUE, showWarnings = FALSE)
dir.create("Dashboard/data",  recursive = TRUE, showWarnings = FALSE)

# A NULL in a grouping column would vanish from the filters, so every
# categorical gets coalesced to an explicit label first.
NR <- function(col) sprintf("coalesce(%s, 'NOT REPORTED')", col)

# ---------------------------------------------------------------------------
# Transactions: one row per quarter / region / market type / product / class
# / term. Every measure here is ADDITIVE, which is what lets the app sum them
# back up over any combination of filters and still be correct.
#
# standardized_quantity is not actually standardized. It holds whatever unit
# the filer used, and rate_units is what says which. Rows filed in $/KWH are
# therefore a thousand times too large, and their price a thousand times too
# small, so the CTE below converts both before anything is aggregated. In
# 2019 Q1 those rows are 0.03% of the table and 92% of the reported energy.
# pos_mwh_raw keeps the uncorrected total so the app can show both.
# ---------------------------------------------------------------------------
tx_query <- function(q) sprintf("
  WITH t AS (
    SELECT %s AS ba,
           %s AS market_type,
           %s AS product,
           %s AS class,
           %s AS term,
           standardized_quantity AS raw_qty,
           CASE WHEN rate_units = '$/KWH' THEN standardized_quantity / 1000.0
                ELSE standardized_quantity END AS qty,
           CASE WHEN rate_units = '$/KWH' THEN standardized_price * 1000.0
                ELSE standardized_price END AS px
      FROM read_parquet('%s')
  )
  SELECT '%s' AS year_quarter, ba, market_type, product, class, term,
         count(*)                                             AS n_rows,
         sum(CASE WHEN qty > 0 THEN qty ELSE 0 END)           AS pos_mwh,
         sum(CASE WHEN qty < 0 THEN -qty ELSE 0 END)          AS neg_mwh,
         sum(CASE WHEN raw_qty > 0 THEN raw_qty ELSE 0 END)   AS pos_mwh_raw,
         sum(CASE WHEN qty > 0 AND px BETWEEN 0 AND 1000
                  THEN qty * px ELSE 0 END)                   AS rev,
         sum(CASE WHEN qty > 0 AND px BETWEEN 0 AND 1000
                  THEN qty ELSE 0 END)                        AS priced_mwh
    FROM t
   GROUP BY 1, 2, 3, 4, 5, 6",
                                NR("point_of_delivery_balancing_authority"), NR("type_of_rate"),
                                NR("product_name"), NR("class_name"), NR("term_name"),
                                eqr("core_ferceqr__transactions", q),
                                q)

# ---------------------------------------------------------------------------
# Contracts: same idea, minus market type, which contracts do not record.
# n_contracts is a DISTINCT count, so it is NOT additive across groups. The
# app only ever shows it at the quarter level, where it is correct.
# ---------------------------------------------------------------------------
ct_query <- function(q) sprintf("
  SELECT '%s' AS year_quarter,
         %s AS ba,
         %s AS product,
         %s AS class,
         %s AS term,
         count(*) AS n_rows,
         sum(CASE WHEN rate_units = '$/MWH' AND rate > 0
                  THEN 1 ELSE 0 END)                       AS n_priced,
         sum(CASE WHEN rate_units = '$/MWH' AND rate > 0
                  THEN rate ELSE 0 END)                    AS rate_sum
    FROM read_parquet('%s')
   GROUP BY 1, 2, 3, 4, 5",
  q, NR("point_of_delivery_balancing_authority"), NR("product_name"),
  NR("class_name"), NR("term_name"),
  eqr("core_ferceqr__contracts", q))

# Distinct contract and seller counts, per quarter only.
cq_query <- function(q) sprintf("
  SELECT '%s' AS year_quarter,
         count(DISTINCT concat_ws('|',
                 CAST(seller_company_id_ferc AS VARCHAR),
                 contract_service_agreement_id))        AS n_contracts,
         count(DISTINCT seller_company_name)            AS n_sellers
    FROM read_parquet('%s')",
  q, eqr("core_ferceqr__contracts", q))

# ---------------------------------------------------------------------------
# Main loop. One quarter at a time, saved as it goes.
# ---------------------------------------------------------------------------
for (i in seq_along(QUARTERS)) {
  q    <- QUARTERS[i]
  dest <- sprintf("Dashboard/parts/%s.rds", q)

  if (file.exists(dest)) {
    message(sprintf("[%2d/%2d] %s  already done, skipping", i, length(QUARTERS), q))
    next
  }

  message(sprintf("[%2d/%2d] %s  ...", i, length(QUARTERS), q))
  t0 <- Sys.time()

  part <- list(
    tx = dbGetQuery(con, tx_query(q)),
    ct = dbGetQuery(con, ct_query(q)),
    cq = dbGetQuery(con, cq_query(q)))

  saveRDS(part, dest)

  message(sprintf("        %.0f sec, %s transaction groups",
                  as.numeric(difftime(Sys.time(), t0, units = "secs")),
                  format(nrow(part$tx), big.mark = ",")))
}

# ---------------------------------------------------------------------------
# Combine whatever parts exist into the four files the app reads.
# ---------------------------------------------------------------------------
message("combining parts ...")

parts <- lapply(sprintf("Dashboard/parts/%s.rds", QUARTERS), function(p)
  if (file.exists(p)) readRDS(p) else NULL)
parts <- Filter(Negate(is.null), parts)

add_year <- function(d) d |>
  mutate(year = as.numeric(substr(year_quarter, 1, 4)) +
                (as.numeric(substr(year_quarter, 6, 6)) - 1) / 4)

# Filers write codes inconsistently (CISO, ciso, CPLe), which splits one region
# across several filter entries. Normalize the case, then re-aggregate so the
# duplicates merge back into one row.
tidy_codes <- function(d, measures) {
  keys <- setdiff(names(d), measures)
  cats <- intersect(keys, c("ba", "market_type", "product", "class", "term"))
  d |>
    mutate(across(all_of(cats), \(x) toupper(trimws(x)))) |>
    group_by(across(all_of(keys))) |>
    summarise(across(all_of(measures), sum), .groups = "drop")
}

tx_cube <- bind_rows(lapply(parts, `[[`, "tx")) |>
  tidy_codes(c("n_rows", "pos_mwh", "neg_mwh", "pos_mwh_raw",
               "rev", "priced_mwh")) |> add_year()
ct_cube <- bind_rows(lapply(parts, `[[`, "ct")) |>
  tidy_codes(c("n_rows", "n_priced", "rate_sum")) |> add_year()
ct_q    <- bind_rows(lapply(parts, `[[`, "cq")) |> add_year()

write.csv(tx_cube, "Dashboard/data/tx_cube.csv",     row.names = FALSE)
write.csv(ct_cube, "Dashboard/data/ct_cube.csv",     row.names = FALSE)
write.csv(ct_q,    "Dashboard/data/contracts_q.csv", row.names = FALSE)

# Seller list for the explorer tab, from the most recent quarter processed.
last_q <- tail(sort(unique(tx_cube$year_quarter)), 1)
message(sprintf("seller summary for %s ...", last_q))

sellers <- dbGetQuery(con, sprintf("
  SELECT seller_company_name                                 AS seller,
         count(DISTINCT concat_ws('|',
                 CAST(seller_company_id_ferc AS VARCHAR),
                 contract_service_agreement_id))             AS contracts,
         count(DISTINCT customer_company_name)               AS buyers,
         mode(product_name)                                  AS top_product,
         mode(point_of_delivery_balancing_authority)         AS top_region,
         round(median(CASE WHEN rate_units = '$/MWH' AND rate > 0
                           THEN rate END), 2)                AS median_rate
    FROM read_parquet('%s')
   WHERE seller_company_name IS NOT NULL
   GROUP BY 1 ORDER BY contracts DESC",
  eqr("core_ferceqr__contracts", last_q)))
sellers$top_region <- toupper(sellers$top_region)

write.csv(sellers, "Dashboard/data/sellers.csv",     row.names = FALSE)

dbDisconnect(con, shutdown = TRUE)

message(sprintf("done. %d quarters, %s transaction groups, %.1f MB on disk.",
        length(parts), format(nrow(tx_cube), big.mark = ","),
        sum(file.size(list.files("Dashboard/data", full.names = TRUE))) / 1e6))
