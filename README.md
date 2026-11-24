# Yelp_Project_140XP

Stats 140XP final project. We ask what is associated with a business's Yelp star rating: category, price, review volume, and whether the business is still open.

## Folders

| folder | what is in it |
|---|---|
| `poster/` | The poster (LaTeX, synced with Overleaf). Main file is `poster/poster.tex`. |
| `code/` | R scripts that produce every number and figure we report. |
| `reference/` | The proposal and the draft poster as PDFs. |

## Running the code

1. Download the Yelp Open Dataset (January 2022) from <https://www.yelp.com/dataset>. Put the five JSON files in `code/data/raw/`, or change `raw_dir` at the top of `code/01_prepare_data.R`. The data is not on GitHub: it is 9 GB and Yelp's terms do not allow sharing it.
2. Open `Yelp_Project_140XP.Rproj` in RStudio. This sets the working directory to the project root, which the scripts expect.
3. Install the packages once:

   ```r
   install.packages(c("DBI", "duckdb", "dplyr", "ggplot2", "car"))
   ```

4. Run the scripts in order.

| script | what it does | time |
|---|---|---|
| `code/01_prepare_data.R` | Reads the raw JSON with DuckDB and saves two small tables in `code/data/`: one row per business, and review counts by year and star level. | about 1.5 minutes |
| `code/02_eda.R` | Exploratory numbers and plots quoted in the proposal. | seconds |
| `code/03_analysis.R` | The extreme-review check and the tests and models for research questions 1 to 3. | about 30 seconds |

## Where the results go

- `code/output/` has the result tables (CSV), the EDA plots, and the printed output of scripts 2 and 3 (`02_eda_output.txt`, `03_analysis_output.txt`). To check that your run reproduces ours, compare your console output with those two files.
- `poster/figures/` gets the four poster figures: `q1_category.pdf`, `q1_price.pdf`, `q2_funnel.png`, `q3_open_by_stars.pdf`.

## Choices made in the code

- **Category group.** A business can list many categories, so each one gets a single group: the first match in this order. Fast Food; Restaurants & Food (also Nightlife); Beauty & Spas; Health & Medical; Active Life (also Fitness); Pets; Automotive; Home Services; Shopping; everything else is "Other / unknown".
- **Price.** 43% of businesses list no price range, mostly non-restaurants. They are kept as their own group, "Not listed", and are not imputed.
- **Review count.** Groups are 5-9, 10-24, 25-99, 100-499 and 500+. Models use log base 2, so one unit is a doubling of reviews.
- **State.** The six states with the most businesses (PA, FL, TN, IN, MO, LA) each have their own group. The rest are "Other". As a robustness check, `03_analysis.R` also fits the Q3 model with all 14 states as separate groups. The odds ratio per star moves from 1.19 (95% CI 1.17 to 1.20) to 1.20 (1.18 to 1.22), and the conclusions are the same.
- **Funnel.** The limits are the overall mean plus or minus 1.96 times the standard deviation of single review stars, divided by the square root of the number of reviews.
