# ---- Setup ----
setwd("~/Documents/UCLA/STAT 420/Finance - Final Project")
library(DBI); library(duckdb)
con <- dbConnect(duckdb())
dbExecute(con, "INSTALL icu; LOAD icu;")
ev <- read.csv("event-definitions.csv")
duckdb_register(con, "ev", ev)

# One-time conversion (already done; don't rerun)
# dbExecute(con, "COPY (SELECT * FROM read_csv_auto('export.csv')) TO 'events.parquet' (FORMAT PARQUET)")

# ---- 1. Daily promotion share around the blasts (Jan 31 and Feb 11, 2022) ----
dy <- dbGetQuery(con, "
  SELECT CAST(event_timestamp AS DATE) AS day,
         COUNT(DISTINCT account_id) AS active_accounts,
         COUNT(DISTINCT CASE WHEN event_name = 'promotion_created' THEN account_id END) AS promo_accounts
  FROM 'events.parquet'
  WHERE event_timestamp BETWEEN '2022-01-15' AND '2022-03-01'
  GROUP BY 1 ORDER BY 1")
dy$share <- round(dy$promo_accounts / dy$active_accounts, 2)
dy

# ---- 2. Blast rate by furthest milestone reached before Jan 31 ----
dbGetQuery(con, "
  WITH acc AS (
    SELECT p.account_id,
      MAX(CASE WHEN p.event_timestamp < '2022-01-31' THEN p.event_timestamp END) AS last_before,
      MAX(CASE WHEN p.event_timestamp < '2022-01-31' THEN ev.milestone_number END) AS max_milestone,
      MAX(CASE WHEN p.event_name = 'promotion_created'
               AND CAST(p.event_timestamp AS DATE) = '2022-01-31' THEN 1 ELSE 0 END) AS got_blast
    FROM 'events.parquet' p LEFT JOIN ev ON p.ed_id = ev.event_definition_id
    GROUP BY p.account_id)
  SELECT COALESCE(CAST(max_milestone AS VARCHAR), 'none') AS milestone_before,
         COUNT(*) AS accounts, ROUND(AVG(got_blast), 3) AS share_got_blast
  FROM acc WHERE last_before IS NOT NULL
  GROUP BY 1 ORDER BY 1")

# ---- 3. Blast rate by journey start day, approved-no-order accounts (cutoff ~ Mar 1, 2021) ----
dbGetQuery(con, "
  WITH acc AS (
    SELECT p.account_id, MIN(p.event_timestamp) AS first_ts,
      MAX(CASE WHEN p.event_timestamp < '2022-01-31' THEN ev.milestone_number END) AS max_milestone,
      MAX(CASE WHEN p.event_name = 'promotion_created'
               AND CAST(p.event_timestamp AS DATE) = '2022-01-31' THEN 1 ELSE 0 END) AS got_blast
    FROM 'events.parquet' p LEFT JOIN ev ON p.ed_id = ev.event_definition_id
    GROUP BY p.account_id)
  SELECT CAST(first_ts AS DATE) AS start_day,
         COUNT(*) AS accounts, ROUND(AVG(got_blast), 3) AS share_got_blast
  FROM acc
  WHERE max_milestone = 1 AND first_ts BETWEEN '2021-02-15' AND '2021-03-15'
  GROUP BY 1 ORDER BY 1")

# ---- 4. (Step 9) Eligible accounts: blast rate by months inactive before Jan 31 ----
dbGetQuery(con, "
  WITH acc AS (
    SELECT p.account_id, MIN(p.event_timestamp) AS first_ts,
      MAX(CASE WHEN p.event_timestamp < '2022-01-31' THEN p.event_timestamp END) AS last_before,
      MAX(CASE WHEN p.event_timestamp < '2022-01-31' THEN ev.milestone_number END) AS max_milestone,
      MAX(CASE WHEN p.event_name = 'promotion_created'
               AND CAST(p.event_timestamp AS DATE) = '2022-01-31' THEN 1 ELSE 0 END) AS got_blast
    FROM 'events.parquet' p LEFT JOIN ev ON p.ed_id = ev.event_definition_id
    GROUP BY p.account_id)
  SELECT date_diff('day', last_before, TIMESTAMP '2022-01-31') // 30 AS months_inactive,
         COUNT(*) AS accounts, ROUND(AVG(got_blast), 3) AS share_got_blast
  FROM acc
  WHERE max_milestone = 1 AND first_ts >= '2021-03-01'
  GROUP BY 1 ORDER BY 1")

# ---- 5. Same as 4, but "last active" uses customer actions only ----
dbGetQuery(con, "
  WITH acc AS (
    SELECT p.account_id, MIN(p.event_timestamp) AS first_ts,
      MAX(CASE WHEN p.event_timestamp < '2022-01-31'
               AND p.event_name NOT IN ('promotion_created', 'catalog_(mail)',
                                        'catalog_(email)_(experian)')
               THEN p.event_timestamp END) AS last_cust_before,
      MAX(CASE WHEN p.event_timestamp < '2022-01-31' THEN ev.milestone_number END) AS max_milestone,
      MAX(CASE WHEN p.event_name = 'promotion_created'
               AND CAST(p.event_timestamp AS DATE) = '2022-01-31' THEN 1 ELSE 0 END) AS got_blast
    FROM 'events.parquet' p LEFT JOIN ev ON p.ed_id = ev.event_definition_id
    GROUP BY p.account_id)
  SELECT date_diff('day', last_cust_before, TIMESTAMP '2022-01-31') // 30 AS months_inactive,
         COUNT(*) AS accounts, ROUND(AVG(got_blast), 3) AS share_got_blast
  FROM acc
  WHERE max_milestone = 1 AND first_ts >= '2021-03-01'
  GROUP BY 1 ORDER BY 1")


# ---- 6. Eligible accounts: recipients vs non-recipients, pre-blast comparison ----
dbGetQuery(con, "
  WITH acc AS (
    SELECT p.account_id, MIN(p.event_timestamp) AS first_ts,
      MAX(CASE WHEN p.event_timestamp < '2022-01-31' THEN ev.milestone_number END) AS max_milestone,
      SUM(CASE WHEN p.event_timestamp < '2022-01-31'
               AND p.event_name NOT IN ('promotion_created', 'catalog_(mail)',
                                        'catalog_(email)_(experian)')
               THEN 1 ELSE 0 END) AS n_cust_events_before,
      SUM(CASE WHEN p.event_name = 'promotion_created'
               AND p.event_timestamp < '2022-01-31' THEN 1 ELSE 0 END) AS n_promos_before,
      MAX(CASE WHEN p.event_name = 'promotion_created'
               AND CAST(p.event_timestamp AS DATE) = '2022-01-31' THEN 1 ELSE 0 END) AS got_blast,
      MAX(CASE WHEN p.event_name = 'promotion_created'
               AND CAST(p.event_timestamp AS DATE) = '2022-02-11' THEN 1 ELSE 0 END) AS got_feb11
    FROM 'events.parquet' p LEFT JOIN ev ON p.ed_id = ev.event_definition_id
    GROUP BY p.account_id)
  SELECT got_blast,
         COUNT(*) AS accounts,
         ROUND(AVG(date_diff('day', first_ts, TIMESTAMP '2022-01-31')), 1) AS avg_days_since_start,
         ROUND(AVG(n_cust_events_before), 2) AS avg_cust_events_before,
         ROUND(AVG(n_promos_before), 2) AS avg_promos_before,
         ROUND(AVG(CASE WHEN n_promos_before = 0 THEN 1 ELSE 0 END), 3) AS share_never_promoted_before,
         ROUND(AVG(got_feb11), 3) AS share_got_feb11
  FROM acc
  WHERE max_milestone = 1 AND first_ts >= '2021-03-01'
  GROUP BY 1 ORDER BY 1")

# ---- 7. Why were eligible accounts skipped? ----
dbGetQuery(con, "
  WITH acc AS (
    SELECT p.account_id, ANY_VALUE(p.customer_id) AS customer_id,
      MIN(p.event_timestamp) AS first_ts,
      MAX(CASE WHEN p.event_timestamp < '2022-01-31' THEN ev.milestone_number END) AS max_milestone,
      SUM(CASE WHEN p.event_timestamp < '2022-01-31'
               AND p.event_name NOT IN ('promotion_created', 'catalog_(mail)',
                                        'catalog_(email)_(experian)')
               THEN 1 ELSE 0 END) AS n_cust_events_before,
      SUM(CASE WHEN p.event_timestamp >= '2022-01-24' AND p.event_timestamp < '2022-01-31'
               AND p.event_name NOT IN ('promotion_created', 'catalog_(mail)',
                                        'catalog_(email)_(experian)')
               THEN 1 ELSE 0 END) AS n_events_last7,
      MAX(CASE WHEN p.event_timestamp < '2022-01-31'
               AND p.event_name IN ('add_to_cart', 'begin_checkout') THEN 1 ELSE 0 END) AS ever_cart,
      MAX(CASE WHEN p.event_name = 'promotion_created'
               AND CAST(p.event_timestamp AS DATE) = '2022-01-31' THEN 1 ELSE 0 END) AS got_blast
    FROM 'events.parquet' p LEFT JOIN ev ON p.ed_id = ev.event_definition_id
    GROUP BY p.account_id),
  cust AS (
    SELECT customer_id, COUNT(*) AS n_accounts, MAX(got_blast) AS customer_got_blast
    FROM acc GROUP BY customer_id)
  SELECT a.got_blast,
         COUNT(*) AS accounts,
         MEDIAN(a.n_cust_events_before) AS median_events_before,
         ROUND(AVG(CASE WHEN a.n_events_last7 > 0 THEN 1 ELSE 0 END), 3) AS share_active_last7,
         ROUND(AVG(a.ever_cart), 3) AS share_ever_cart,
         ROUND(AVG(CASE WHEN c.n_accounts > 1 THEN 1 ELSE 0 END), 3) AS share_multi_account,
         ROUND(AVG(CASE WHEN a.got_blast = 0 AND c.customer_got_blast = 1 THEN 1 ELSE 0 END), 3)
           AS share_other_account_got_it
  FROM acc a JOIN cust c USING (customer_id)
  WHERE a.max_milestone = 1 AND a.first_ts >= '2021-03-01'
  GROUP BY 1 ORDER BY 1")

# ---- 8. Build account-level dataset (one row per account, approved & no order before Jan 31) ----
dbExecute(con, "
  CREATE OR REPLACE TABLE acc AS
  WITH base AS (
    SELECT p.*, ev.milestone_number,
           p.event_name NOT IN ('promotion_created', 'catalog_(mail)',
                                'catalog_(email)_(experian)') AS is_cust
    FROM 'events.parquet' p LEFT JOIN ev ON p.ed_id = ev.event_definition_id),
  a AS (
    SELECT account_id, ANY_VALUE(customer_id) AS customer_id,
      MIN(event_timestamp) AS first_ts,
      MAX(CASE WHEN event_timestamp < '2022-01-31' THEN milestone_number END) AS max_milestone,
      -- pre-blast covariates
      SUM(CASE WHEN event_timestamp < '2022-01-31' AND is_cust THEN 1 ELSE 0 END) AS n_cust_events_before,
      SUM(CASE WHEN event_timestamp >= '2022-01-01' AND event_timestamp < '2022-01-31' AND is_cust
               THEN 1 ELSE 0 END) AS n_cust_events_last30,
      MAX(CASE WHEN event_timestamp < '2022-01-31' AND is_cust THEN event_timestamp END) AS last_cust_before,
      SUM(CASE WHEN event_timestamp < '2022-01-31' AND event_name = 'promotion_created'
               THEN 1 ELSE 0 END) AS n_promos_before,
      SUM(CASE WHEN event_timestamp < '2022-01-31' AND event_name LIKE 'catalog%'
               THEN 1 ELSE 0 END) AS n_catalogs_before,
      MAX(CASE WHEN event_timestamp < '2022-01-31'
               AND event_name IN ('add_to_cart', 'begin_checkout') THEN 1 ELSE 0 END) AS ever_cart,
      MAX(CASE WHEN event_name = 'application_phone_approved' THEN 1 ELSE 0 END) AS phone_approved,
      -- treatment(s)
      MAX(CASE WHEN event_name = 'promotion_created'
               AND CAST(event_timestamp AS DATE) = '2022-01-31' THEN 1 ELSE 0 END) AS got_blast,
      MAX(CASE WHEN event_name = 'promotion_created'
               AND CAST(event_timestamp AS DATE) = '2022-02-11' THEN 1 ELSE 0 END) AS got_feb11,
      -- raw outcome ingredients (after the blast)
      MIN(CASE WHEN event_name = 'order_shipped' AND event_timestamp >= '2022-01-31'
               THEN event_timestamp END) AS shipped_ts,
      MIN(CASE WHEN event_name IN ('place_order_web', 'place_order_phone')
               AND event_timestamp >= '2022-01-31' THEN event_timestamp END) AS order_ts,
      MAX(CASE WHEN event_timestamp >= '2022-01-31' AND is_cust THEN event_timestamp END) AS last_cust_after
    FROM base GROUP BY account_id),
  c AS (SELECT customer_id, COUNT(*) AS n_accounts_customer FROM a GROUP BY customer_id)
  SELECT a.*, c.n_accounts_customer,
    date_diff('day', a.first_ts, TIMESTAMP '2022-01-31') AS days_since_start,
    date_diff('day', a.last_cust_before, TIMESTAMP '2022-01-31') AS days_inactive_before,
    (a.first_ts >= '2021-03-01') AS started_after_cutoff,
    date_diff('day', TIMESTAMP '2022-01-31', a.shipped_ts) AS days_to_ship
  FROM a JOIN c USING (customer_id)
  WHERE a.max_milestone = 1 AND a.first_ts < '2022-01-31'")

dbExecute(con, "COPY acc TO 'accounts.parquet' (FORMAT PARQUET)")

# quick look
dbGetQuery(con, "
  SELECT started_after_cutoff, got_blast, COUNT(*) AS accounts,
         ROUND(AVG(CASE WHEN days_to_ship <= 30 THEN 1 ELSE 0 END), 4) AS ship_30d,
         ROUND(AVG(CASE WHEN days_to_ship <= 90 THEN 1 ELSE 0 END), 4) AS ship_90d,
         ROUND(AVG(CASE WHEN shipped_ts IS NOT NULL THEN 1 ELSE 0 END), 4) AS ship_ever
  FROM acc GROUP BY 1, 2 ORDER BY 1, 2")