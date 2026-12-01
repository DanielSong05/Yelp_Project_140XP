# 04_response_bias_and_age.R
# Two checks that came out of the meeting with the professor:
#   A. Response bias (Q1): do the category differences survive if we account for
#      how each reviewer tends to rate?
#   B. Business age (Q2): older businesses have had more time to collect
#      reviews. Does the spread still shrink with review count once age is
#      taken into account?
# It also fits the price comparison on businesses that list a price.
#
# Run 01_prepare_data.R first. Run from the project root. Takes a few minutes.

library(DBI)
library(duckdb)
library(dplyr)
library(tidyr)

raw_dir <- "code/data/raw"          # same folder as in 01_prepare_data.R
out_dir <- "code/output"

yelp_file <- function(name) {
  file.path(raw_dir, paste0("yelp_academic_dataset_", name, ".json"))
}

biz <- read.csv("code/data/business_clean.csv")

con <- dbConnect(duckdb(), "code/data/report_checks.duckdb")
invisible(dbExecute(con, "SET memory_limit = '4GB'"))
invisible(dbExecute(con, "SET preserve_insertion_order = false"))

invisible(dbExecute(con, paste0("
  CREATE OR REPLACE TABLE reviews AS
  SELECT review_id, business_id, user_id, stars, CAST(date AS TIMESTAMP) AS date
  FROM read_json_auto('", yelp_file("review"), "')
")))


# ---- A. Response bias ----

# For every review we describe its author using only that author's OTHER reviews
# (leave-one-out), so a review never helps to adjust itself:
#   other_mean    = average stars the reviewer gave elsewhere
#   other_extreme = share of the reviewer's other reviews that are 1 or 5 stars
# Only reviewers with at least 5 reviews in the file are used.
invisible(dbExecute(con, "
  CREATE OR REPLACE TABLE reviewer AS
  SELECT user_id,
         COUNT(*) AS n,
         SUM(stars) AS total,
         SUM(CASE WHEN stars IN (1, 5) THEN 1 ELSE 0 END) AS n_extreme
  FROM reviews
  GROUP BY user_id
"))

overall_review_mean <- dbGetQuery(con, "SELECT AVG(stars) AS m FROM reviews")$m

# One row per business:
#   all_mean      every review
#   exp_mean      reviews by reviewers with 5+ reviews, unadjusted
#   adj_mean      the same reviews, with each reviewer's usual level removed
#   moderate_mean reviews by 5+ reviewers who use 1 or 5 stars at most half the time
biz_bias <- dbGetQuery(con, paste0("
  WITH x AS (
    SELECT r.business_id, r.stars, u.n,
           (u.total - r.stars) / NULLIF(u.n - 1, 0) AS other_mean,
           (u.n_extreme - CASE WHEN r.stars IN (1, 5) THEN 1 ELSE 0 END)
             / NULLIF(u.n - 1, 0) AS other_extreme
    FROM reviews r JOIN reviewer u USING (user_id)
  )
  SELECT business_id,
         AVG(stars) AS all_mean,
         COUNT(*) AS n_all,
         AVG(stars) FILTER (WHERE n >= 5) AS exp_mean,
         AVG(stars - other_mean + ", overall_review_mean, ") FILTER (WHERE n >= 5) AS adj_mean,
         COUNT(*) FILTER (WHERE n >= 5) AS n_exp,
         AVG(stars) FILTER (WHERE n >= 5 AND other_extreme <= 0.5) AS moderate_mean,
         COUNT(*) FILTER (WHERE n >= 5 AND other_extreme <= 0.5) AS n_moderate
  FROM x
  GROUP BY business_id
"))

bias <- biz |>
  select(business_id, category_group, price) |>
  inner_join(biz_bias, by = "business_id")

# Compare category means on the SAME businesses under every definition:
# those with at least 3 reviews from each restricted group of reviewers
same <- bias |> filter(n_exp >= 3, n_moderate >= 3)

bias_by_category <- same |>
  group_by(category_group) |>
  summarise(businesses = n(),
            all_reviews = mean(all_mean),
            experienced = mean(exp_mean),
            reviewer_adjusted = mean(adj_mean),
            moderate_reviewers = mean(moderate_mean)) |>
  arrange(desc(all_reviews))
print(bias_by_category)

definitions <- c("all_reviews", "experienced", "reviewer_adjusted",
                 "moderate_reviewers")
bias_summary <- data.frame(
  definition = definitions,
  gap_highest_lowest = sapply(definitions, function(d)
    diff(range(bias_by_category[[d]]))),
  rank_correlation_with_all = sapply(definitions, function(d)
    cor(bias_by_category$all_reviews, bias_by_category[[d]], method = "spearman")),
  r_squared_category = sapply(c("all_mean", "exp_mean", "adj_mean", "moderate_mean"),
    function(v) summary(lm(reformulate("category_group", v), data = same))$r.squared),
  row.names = NULL
)
print(bias_summary)

# How much of the data each restriction keeps
coverage <- data.frame(
  businesses_total = nrow(bias),
  businesses_compared = nrow(same),
  share_reviews_experienced = sum(bias$n_exp) / sum(bias$n_all),
  share_reviews_moderate = sum(bias$n_moderate) / sum(bias$n_all)
)
print(coverage)

write.csv(bias_by_category, file.path(out_dir, "q1_bias_by_category.csv"), row.names = FALSE)
write.csv(bias_summary, file.path(out_dir, "q1_bias_summary.csv"), row.names = FALSE)
write.csv(coverage, file.path(out_dir, "q1_bias_coverage.csv"), row.names = FALSE)


# ---- Price, among businesses that list one ----

priced <- biz |>
  filter(price != "Not listed") |>
  mutate(price = factor(price, levels = c("$", "$$", "$$$", "$$$$")),
         category_group = relevel(factor(category_group), ref = "Restaurants & Food"))
m_priced <- lm(stars ~ category_group + price, data = priced)
co <- summary(m_priced)$coefficients
price_rows <- grep("^price", rownames(co))
price_coef <- data.frame(price = sub("^price", "", rownames(co)[price_rows]),
                         difference_from_one_dollar = co[price_rows, 1],
                         se = co[price_rows, 2],
                         businesses = nrow(priced),
                         row.names = NULL)
print(price_coef)
write.csv(price_coef, file.path(out_dir, "q1_price_adjusted.csv"), row.names = FALSE)


# ---- B. Business age ----

# The data have no opening date. Our stand-in for age is the time from a
# business's first review in the file to the end of the data (19 Jan 2022).
# It is a lower bound on how long the business has existed.
first_review <- dbGetQuery(con, "
  SELECT business_id,
         date_diff('day', MIN(date), TIMESTAMP '2022-01-19') / 365.25 AS age_years
  FROM reviews
  GROUP BY business_id
")

aged <- biz |>
  inner_join(first_review, by = "business_id") |>
  mutate(age_group = cut(age_years, c(-Inf, 3, 6, 10, Inf), right = FALSE,
                         labels = c("under 3", "3 to 6", "6 to 10", "10+")),
         review_group = factor(review_group,
                               levels = c("5-9", "10-24", "25-99", "100-499", "500+")))

age_by_volume <- aged |>
  group_by(review_group) |>
  summarise(businesses = n(), median_age_years = median(age_years))
print(age_by_volume)
age_cor <- cor(aged$age_years, aged$review_count, method = "spearman")
cat("Spearman correlation, age and review count:", round(age_cor, 3), "\n")

# Spread of stars by review count WITHIN each age group
spread_by_age <- aged |>
  group_by(age_group, review_group) |>
  summarise(businesses = n(), sd_stars = sd(stars), .groups = "drop")
print(spread_by_age, n = 20)

# Regression version: how does a business's distance from the overall median
# rating change with review count, before and after adding age?
aged$abs_dev <- abs(aged$stars - median(aged$stars))
m_vol <- lm(abs_dev ~ log2(review_count), data = aged)
m_vol_age <- lm(abs_dev ~ log2(review_count) + age_years, data = aged)
spread_model <- data.frame(
  model = c("reviews only", "reviews + age", "reviews + age"),
  term = c("doubling of reviews", "doubling of reviews", "one more year of age"),
  estimate = c(coef(m_vol)[2], coef(m_vol_age)[2], coef(m_vol_age)[3]),
  se = c(summary(m_vol)$coefficients[2, 2], summary(m_vol_age)$coefficients[2:3, 2]),
  row.names = NULL
)
print(spread_model)

# Same businesses, different amounts of information: take only businesses with
# 100+ reviews and compute each one's rating from its first k reviews. Age and
# survival are then identical at every k, because the set of businesses is.
first_k <- dbGetQuery(con, "
  WITH ordered AS (
    SELECT business_id, stars,
           ROW_NUMBER() OVER (PARTITION BY business_id ORDER BY date, review_id) AS i,
           COUNT(*) OVER (PARTITION BY business_id) AS n,
           AVG(stars) OVER (PARTITION BY business_id) AS final_mean
    FROM reviews
  ),
  per_business AS (
    SELECT k.k, o.business_id, AVG(o.stars) AS mean_k, ANY_VALUE(o.final_mean) AS final_mean
    FROM ordered o
    JOIN (VALUES (5), (10), (25), (50), (100)) AS k(k) ON o.i <= k.k
    WHERE o.n >= 100
    GROUP BY k.k, o.business_id
  )
  SELECT k AS first_k_reviews,
         COUNT(*) AS businesses,
         AVG(mean_k) AS mean_rating,
         STDDEV(mean_k) AS sd_rating,
         AVG(ABS(mean_k - final_mean)) AS mean_distance_from_final
  FROM per_business
  GROUP BY k
  ORDER BY k
")
print(first_k)

write.csv(age_by_volume, file.path(out_dir, "q2_age_by_volume.csv"), row.names = FALSE)
write.csv(data.frame(spearman_age_reviews = age_cor),
          file.path(out_dir, "q2_age_correlation.csv"), row.names = FALSE)
write.csv(spread_by_age, file.path(out_dir, "q2_spread_by_age.csv"), row.names = FALSE)
write.csv(spread_model, file.path(out_dir, "q2_spread_model.csv"), row.names = FALSE)
write.csv(first_k, file.path(out_dir, "q2_first_k.csv"), row.names = FALSE)

dbDisconnect(con, shutdown = TRUE)
unlink("code/data/report_checks.duckdb")
