# 03_analysis.R
# Tests and models for the three research questions, plus the extreme-review
# check. Prints the numbers used on the poster, saves the result tables to
# code/output and the poster figures to poster/figures.
#
# Run 01_prepare_data.R first. Run from the project root.

library(dplyr)
library(ggplot2)
library(car)   # leveneTest()

biz <- read.csv("code/data/business_clean.csv")
review_stars <- read.csv("code/data/review_stars_by_year.csv")

fig_dir <- "poster/figures"
out_dir <- "code/output"

navy <- "#1F3A5F"
red  <- "#C8102E"
theme_set(theme_minimal(base_size = 14))

# Put the groups in a sensible order. Restaurants & Food is the largest
# category, so it is the comparison group in the models.
biz$price <- factor(biz$price,
                    levels = c("$", "$$", "$$$", "$$$$", "Not listed"))
biz$review_group <- factor(biz$review_group,
                           levels = c("5-9", "10-24", "25-99", "100-499", "500+"))
biz$category_group <- relevel(factor(biz$category_group),
                              ref = "Restaurants & Food")


# ---- Extreme reviews: how many reviews are 1 or 5 stars? ----

star_counts <- review_stars |>
  group_by(stars) |>
  summarise(n = sum(n)) |>
  mutate(share = n / sum(n))
print(star_counts)

extreme_overall <- sum(biz$n_extreme) / sum(biz$n_reviews)
cat("Share of reviews that are 1 or 5 stars:", round(extreme_overall, 3), "\n")

extreme_by_category <- biz |>
  group_by(category_group) |>
  summarise(reviews = sum(n_reviews),
            extreme_share = sum(n_extreme) / sum(n_reviews)) |>
  arrange(desc(extreme_share))
print(extreme_by_category)

extreme_by_volume <- biz |>
  group_by(review_group) |>
  summarise(reviews = sum(n_reviews),
            extreme_share = sum(n_extreme) / sum(n_reviews))
print(extreme_by_volume)

write.csv(extreme_by_category, file.path(out_dir, "extreme_by_category.csv"),
          row.names = FALSE)
write.csv(extreme_by_volume, file.path(out_dir, "extreme_by_review_group.csv"),
          row.names = FALSE)


# ---- Q1. Do ratings differ by category and price? ----

category_means <- biz |>
  group_by(category_group) |>
  summarise(businesses = n(),
            mean_stars = mean(stars),
            se = sd(stars) / sqrt(n())) |>
  mutate(low = mean_stars - 1.96 * se, high = mean_stars + 1.96 * se) |>
  arrange(desc(mean_stars))
print(category_means)

price_means <- biz |>
  group_by(price) |>
  summarise(businesses = n(),
            mean_stars = mean(stars),
            se = sd(stars) / sqrt(n())) |>
  mutate(low = mean_stars - 1.96 * se, high = mean_stars + 1.96 * se)
print(price_means)
cat("Share of businesses that list a price:",
    round(mean(biz$price != "Not listed"), 3), "\n")

# Linear models. Price keeps "Not listed" as its own group.
m_category <- lm(stars ~ category_group, data = biz)
m_price    <- lm(stars ~ price, data = biz)
m_both     <- lm(stars ~ category_group + price, data = biz)
m_interact <- lm(stars ~ category_group * price, data = biz)

r_squared <- data.frame(
  model = c("category only", "price only", "category + price",
            "category x price"),
  r_squared = c(summary(m_category)$r.squared, summary(m_price)$r.squared,
                summary(m_both)$r.squared, summary(m_interact)$r.squared)
)
print(r_squared)

# F tests (ANOVA) comparing nested models
anova(m_price, m_both)      # category, after accounting for price
anova(m_category, m_both)   # price, after accounting for category
anova(m_both, m_interact)   # category x price interaction

write.csv(category_means, file.path(out_dir, "q1_category_means.csv"),
          row.names = FALSE)
write.csv(price_means, file.path(out_dir, "q1_price_means.csv"),
          row.names = FALSE)
write.csv(r_squared, file.path(out_dir, "q1_r_squared.csv"), row.names = FALSE)

# Figure: mean rating by category group
ggplot(category_means,
       aes(reorder(category_group, mean_stars), mean_stars)) +
  geom_hline(yintercept = mean(biz$stars), linetype = "dashed",
             color = "grey50") +
  geom_errorbar(aes(ymin = low, ymax = high), width = 0.2, color = navy) +
  geom_point(color = red, size = 4) +
  coord_flip() +
  labs(title = "Average rating by category group",
       x = NULL, y = "Mean business stars (95% CI)",
       caption = "dashed line = overall mean")
ggsave(file.path(fig_dir, "q1_category.pdf"), width = 6, height = 4.5)

# Figure: mean rating by price range (businesses that list a price)
ggplot(filter(price_means, price != "Not listed"),
       aes(price, mean_stars, group = 1)) +
  geom_line(color = "grey50") +
  geom_errorbar(aes(ymin = low, ymax = high), width = 0.1, color = navy) +
  geom_point(color = red, size = 4) +
  labs(title = "Mid-priced businesses rate highest",
       x = "Price range (businesses that list one)",
       y = "Mean business stars (95% CI)")
ggsave(file.path(fig_dir, "q1_price.pdf"), width = 6, height = 4.5)


# ---- Q2. Is the spread of ratings smaller with more reviews? ----

# If every business were equally good, a business's rating would only differ
# from the overall mean by chance, and 95% of ratings would fall within
#   overall mean +/- 1.96 * (SD of single reviews) / sqrt(number of reviews)
overall_mean <- mean(biz$stars)
review_sd <- sd(rep(star_counts$stars, star_counts$n))

biz$outside_funnel <-
  abs(biz$stars - overall_mean) > 1.96 * review_sd / sqrt(biz$review_count)

volume_table <- biz |>
  group_by(review_group) |>
  summarise(businesses = n(),
            sd_stars = sd(stars),
            mean_stars = mean(stars),
            outside_funnel = mean(outside_funnel))
print(volume_table)

# Levene's test of equal spread (Brown-Forsythe version, centered at median)
leveneTest(stars ~ review_group, data = biz, center = median)

write.csv(volume_table, file.path(out_dir, "q2_review_groups.csv"),
          row.names = FALSE)

# Figure: funnel plot (a random 30,000 businesses so the points are readable)
set.seed(140)
biz_sample <- biz[sample(nrow(biz), 30000), ]

funnel <- data.frame(review_count = 5:5000)
funnel$low  <- overall_mean - 1.96 * review_sd / sqrt(funnel$review_count)
funnel$high <- overall_mean + 1.96 * review_sd / sqrt(funnel$review_count)

ggplot(biz_sample, aes(review_count, stars)) +
  geom_jitter(height = 0.08, width = 0, size = 0.4, alpha = 0.3, color = navy) +
  geom_line(data = funnel, aes(y = low), color = red, linewidth = 0.8) +
  geom_line(data = funnel, aes(y = high), color = red, linewidth = 0.8) +
  scale_x_log10(breaks = c(5, 10, 50, 100, 500, 2000)) +
  labs(title = "Ratings narrow as reviews accumulate",
       x = "Number of reviews (log scale)", y = "Business stars",
       caption = "red = 95% funnel if all businesses were equally good")
ggsave(file.path(fig_dir, "q2_funnel.png"), width = 8, height = 4.5, dpi = 300)


# ---- Q3. Is a higher rating associated with still being open? ----

open_by_stars <- biz |>
  group_by(stars) |>
  summarise(businesses = n(), share_open = mean(is_open))
print(open_by_stars)

# Logistic regressions (outcome: 1 = open, 0 = closed)
m_simple <- glm(is_open ~ stars, data = biz, family = binomial)
m_adjusted <- glm(is_open ~ stars + log2_reviews + category_group + state_group,
                  data = biz, family = binomial)

# Odds ratios with 95% confidence intervals
odds_ratio <- function(model, term) {
  ci <- confint.default(model)
  round(exp(c(OR = coef(model)[[term]], ci[term, ])), 3)
}
odds_ratio(m_simple, "stars")           # per extra star, no controls
odds_ratio(m_adjusted, "stars")         # per extra star, with controls
odds_ratio(m_adjusted, "log2_reviews")  # per doubling of review count

# Is the relationship curved? Add a squared term and compare the models.
m_curved <- glm(is_open ~ stars + I(stars^2) + log2_reviews + category_group +
                  state_group, data = biz, family = binomial)
anova(m_adjusted, m_curved, test = "Chisq")

b <- coef(m_curved)
lowest_point <- -b[["stars"]] / (2 * b[["I(stars^2)"]])
cat("Stars where the chance of being open is lowest:",
    round(lowest_point, 2), "\n")

# Robustness check: the main model groups the smaller states as "Other".
# Do the answers change if every state with 1,000+ businesses has its own
# group? (14 states; the 21 businesses with stray state codes stay "Other")
biz <- biz |>
  group_by(state) |>
  mutate(state_all = ifelse(n() >= 1000, state, "Other")) |>
  ungroup()

m_all_states <- glm(is_open ~ stars + log2_reviews + category_group + state_all,
                    data = biz, family = binomial)
odds_ratio(m_all_states, "stars")
odds_ratio(m_all_states, "log2_reviews")

m_all_states_curved <- update(m_all_states, . ~ . + I(stars^2))
anova(m_all_states, m_all_states_curved, test = "Chisq")

# Does the dip show up in every review-count group?
open_by_volume <- biz |>
  mutate(star_level = cut(stars, c(0, 2, 3.5, 5),
                          labels = c("1-2", "2.5-3.5", "4-5"))) |>
  group_by(review_group, star_level) |>
  summarise(businesses = n(), share_open = mean(is_open), .groups = "drop")
print(open_by_volume, n = 15)

or_table <- rbind(
  "stars (no controls)"        = odds_ratio(m_simple, "stars"),
  "stars (adjusted)"           = odds_ratio(m_adjusted, "stars"),
  "doubling of review count"   = odds_ratio(m_adjusted, "log2_reviews"),
  "check, all states: stars"   = odds_ratio(m_all_states, "stars"),
  "check, all states: doubling of review count" =
    odds_ratio(m_all_states, "log2_reviews")
)
write.csv(or_table, file.path(out_dir, "q3_odds_ratios.csv"))
write.csv(open_by_stars, file.path(out_dir, "q3_open_by_stars.csv"),
          row.names = FALSE)
write.csv(open_by_volume, file.path(out_dir, "q3_open_by_review_group.csv"),
          row.names = FALSE)

# Figure: share open at each star level, with the curved model's prediction
biz$predicted <- fitted(m_curved)
open_plot <- biz |>
  group_by(stars) |>
  summarise(observed = mean(is_open), model = mean(predicted))

ggplot(open_plot, aes(stars)) +
  geom_line(aes(y = model, color = "adjusted model"), linewidth = 1) +
  geom_point(aes(y = observed, color = "observed"), size = 4) +
  scale_color_manual(values = c("adjusted model" = red, "observed" = navy)) +
  scale_y_continuous(labels = scales::percent, limits = c(0.4, 1)) +
  labs(title = "Share still open, by star rating",
       x = "Business stars", y = "Share of businesses still open",
       color = NULL) +
  theme(legend.position = "bottom")
ggsave(file.path(fig_dir, "q3_open_by_stars.pdf"), width = 7, height = 4.5)
