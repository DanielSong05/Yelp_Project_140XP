# 01_prepare_data.R
# Raw Yelp JSON files -> small clean tables that the other scripts load.
#
# Run from the project root (open Yelp_Project_140XP.Rproj first).
# The raw files are about 9 GB, too big to read into R. DuckDB runs SQL
# directly on the JSON files, so only the summaries come back into R.

library(DBI)
library(duckdb)
library(dplyr)

# Folder that holds the five Yelp JSON files. Change this if yours are elsewhere.
raw_dir <- "code/data/raw"

yelp_file <- function(name) {
  file.path(raw_dir, paste0("yelp_academic_dataset_", name, ".json"))
}

con <- dbConnect(duckdb())
invisible(dbExecute(con, "SET memory_limit = '4GB'"))


# ---- 1. How many records are in each file? ----

files <- c("business", "review", "user", "tip", "checkin")
record_counts <- data.frame(file = files, records = NA)

for (i in 1:5) {
  record_counts$records[i] <- dbGetQuery(con, paste0(
    "SELECT COUNT(*) AS n FROM read_json_auto('", yelp_file(files[i]), "')"
  ))$n
}
print(record_counts)


# ---- 2. Business table (150,346 rows, small enough for R) ----

biz <- dbGetQuery(con, paste0("
  SELECT business_id, name, city, state, stars, review_count, is_open,
         categories,
         attributes.RestaurantsPriceRange2 AS price_range
  FROM read_json_auto('", yelp_file("business"), "')
"))


# ---- 3. Review summaries (computed inside DuckDB) ----

# Keep only the three review columns we need
invisible(dbExecute(con, paste0("
  CREATE TABLE reviews AS
  SELECT business_id, stars, year(date) AS year
  FROM read_json_auto('", yelp_file("review"), "')
")))

# Number of reviews at each star level in each year
review_stars <- dbGetQuery(con, "
  SELECT year, stars, COUNT(*) AS n
  FROM reviews
  GROUP BY year, stars
  ORDER BY year, stars
")

# For each business: reviews in the file, and how many are 1 or 5 stars
biz_reviews <- dbGetQuery(con, "
  SELECT business_id,
         COUNT(*) AS n_reviews,
         SUM(CASE WHEN stars IN (1, 5) THEN 1 ELSE 0 END) AS n_extreme
  FROM reviews
  GROUP BY business_id
")

dbDisconnect(con, shutdown = TRUE)


# ---- 4. Clean the business table ----

# One category group per business. A business can list many categories, so we
# check the groups in this order and keep the first one that matches.
cats <- ifelse(is.na(biz$categories), "", biz$categories)

biz$category_group <- case_when(
  grepl("Fast Food", cats)                  ~ "Fast Food",
  grepl("Restaurants|Food|Nightlife", cats) ~ "Restaurants & Food",
  grepl("Beauty & Spas", cats)              ~ "Beauty & Spas",
  grepl("Health & Medical", cats)           ~ "Health & Medical",
  grepl("Active Life|Fitness", cats)        ~ "Active Life",
  grepl("Pets", cats)                       ~ "Pets",
  grepl("Automotive", cats)                 ~ "Automotive",
  grepl("Home Services", cats)              ~ "Home Services",
  grepl("Shopping", cats)                   ~ "Shopping",
  TRUE                                      ~ "Other / unknown"
)

# The six states with the most businesses keep their own group
big_states <- c("PA", "FL", "TN", "IN", "MO", "LA")

biz <- biz |>
  left_join(biz_reviews, by = "business_id") |>
  mutate(
    # Price is missing by design for most non-restaurants, so it gets its own
    # group instead of being imputed
    price = case_when(
      price_range == "1" ~ "$",
      price_range == "2" ~ "$$",
      price_range == "3" ~ "$$$",
      price_range == "4" ~ "$$$$",
      TRUE               ~ "Not listed"
    ),
    review_group = cut(
      review_count,
      breaks = c(5, 10, 25, 100, 500, Inf),
      labels = c("5-9", "10-24", "25-99", "100-499", "500+"),
      right = FALSE
    ),
    # Review counts are very right-skewed, so we use a log scale.
    # Base 2 means one unit = a doubling of reviews.
    log2_reviews = log2(review_count),
    state_group = ifelse(state %in% big_states, state, "Other")
  ) |>
  select(business_id, name, city, state, state_group, stars, review_count,
         log2_reviews, review_group, is_open, category_group, price,
         n_reviews, n_extreme)


# ---- 5. Save ----

dir.create("code/data", showWarnings = FALSE)
write.csv(biz, "code/data/business_clean.csv", row.names = FALSE)
write.csv(review_stars, "code/data/review_stars_by_year.csv", row.names = FALSE)
write.csv(record_counts, "code/output/record_counts.csv", row.names = FALSE)

cat("Saved", nrow(biz), "businesses and summaries of",
    sum(review_stars$n), "reviews\n")
