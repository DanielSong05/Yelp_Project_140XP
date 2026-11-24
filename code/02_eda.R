# 02_eda.R
# Exploratory analysis behind the proposal: the numbers quoted in its
# introduction, research questions and methods. Saves plots to code/output.
#
# Run 01_prepare_data.R first. Run from the project root.

library(dplyr)
library(ggplot2)

biz <- read.csv("code/data/business_clean.csv")
review_stars <- read.csv("code/data/review_stars_by_year.csv")

out_dir <- "code/output"
navy <- "#1F3A5F"
theme_set(theme_minimal(base_size = 13))

biz$price <- factor(biz$price,
                    levels = c("$", "$$", "$$$", "$$$$", "Not listed"))
biz$review_group <- factor(biz$review_group,
                           levels = c("5-9", "10-24", "25-99", "100-499", "500+"))


# ---- Size of the data ----

nrow(biz)             # businesses
sum(review_stars$n)   # reviews


# ---- Review stars: the J shape ----

star_counts <- review_stars |>
  group_by(stars) |>
  summarise(n = sum(n)) |>
  mutate(share = round(n / sum(n), 3))
print(star_counts)

ggplot(star_counts, aes(factor(stars), share)) +
  geom_col(fill = navy) +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "Individual review ratings are J-shaped",
       x = "Review stars", y = "Share of reviews")
ggsave(file.path(out_dir, "eda_review_stars.png"), width = 6, height = 4)


# ---- Business stars ----

summary(biz$stars)

ggplot(biz, aes(factor(stars))) +
  geom_bar(fill = navy) +
  labs(title = "Business ratings (rounded to half stars)",
       x = "Business stars", y = "Number of businesses")
ggsave(file.path(out_dir, "eda_business_stars.png"), width = 6, height = 4)


# ---- Review counts are strongly right-skewed ----

summary(biz$review_count)

# Businesses more than 3 standard deviations above the mean
cutoff <- mean(biz$review_count) + 3 * sd(biz$review_count)
sum(biz$review_count > cutoff)

ggplot(biz, aes(review_count)) +
  geom_histogram(bins = 50, fill = navy, color = "white") +
  scale_x_log10() +
  labs(title = "Reviews per business",
       x = "Number of reviews (log scale)", y = "Number of businesses")
ggsave(file.path(out_dir, "eda_review_count.png"), width = 6, height = 4)


# ---- Question 1: category and price ----

biz |>
  group_by(category_group) |>
  summarise(businesses = n(), mean_stars = round(mean(stars), 2)) |>
  arrange(mean_stars)

# Share of 4 to 5 star businesses within each price range
biz |>
  group_by(price) |>
  summarise(businesses = n(),
            mean_stars = round(mean(stars), 2),
            share_4_to_5 = round(mean(stars >= 4), 3))

# Price is missing by design: mostly restaurants list one
biz |>
  group_by(category_group) |>
  summarise(lists_price = round(mean(price != "Not listed"), 2)) |>
  arrange(desc(lists_price))


# ---- Question 2: review volume ----

biz |>
  group_by(review_group) |>
  summarise(businesses = n(),
            lowest = min(stars),
            q1 = quantile(stars, 0.25),
            median = median(stars),
            q3 = quantile(stars, 0.75),
            highest = max(stars))

ggplot(biz, aes(review_group, stars)) +
  geom_boxplot(fill = navy, alpha = 0.5) +
  labs(title = "Ratings spread out less as reviews accumulate",
       x = "Number of reviews", y = "Business stars")
ggsave(file.path(out_dir, "eda_stars_by_review_group.png"),
       width = 6, height = 4)


# ---- Question 3: open and closed businesses ----

biz |>
  group_by(is_open) |>
  summarise(businesses = n(), mean_stars = round(mean(stars), 2))


# ---- Where and when ----

# Businesses by state (the data cover 11 metro areas)
biz |>
  count(state, sort = TRUE) |>
  head(14)

# Reviews per year, and the drop from 2019 to 2020
reviews_by_year <- review_stars |>
  group_by(year) |>
  summarise(reviews = sum(n))
print(reviews_by_year, n = 20)

n_2019 <- reviews_by_year$reviews[reviews_by_year$year == 2019]
n_2020 <- reviews_by_year$reviews[reviews_by_year$year == 2020]
round(1 - n_2020 / n_2019, 3)

ggplot(filter(reviews_by_year, year < 2022), aes(year, reviews)) +
  geom_line(color = navy, linewidth = 1) +
  geom_point(color = navy, size = 2) +
  scale_y_continuous(labels = scales::comma) +
  labs(title = "Reviews per year (2022 left out: January only)",
       x = "Year", y = "Number of reviews")
ggsave(file.path(out_dir, "eda_reviews_by_year.png"), width = 6, height = 4)
