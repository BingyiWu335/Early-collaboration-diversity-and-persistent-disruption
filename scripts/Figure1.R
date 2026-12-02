# Figure 1b–e. Early-career collaboration diversity
library(arrow)
library(data.table)

data_dir <- "model-data"
dist <- fread(file.path(data_dir, "descriptives/diversity_distribution.csv"))
dist[, percent := 100 * n / sum(n)]
print(dist)

authors <- as.data.table(read_parquet(file.path(data_dir, "authors.parquet")))
# Use the nearest observed values for the boxplot percentiles.
probs <- c(.05, .25, .50, .75, .95)
by_domain <- authors[, {
    values <- sort(rao)
    q <- values[floor((.N - 1) * probs + .5) + 1]
    .(n = .N, p5 = q[1], p25 = q[2], median = q[3], p75 = q[4], p95 = q[5])
}, by = domain_id]
print(by_domain[order(domain_id)])

# Pearson's r uses all authors with a valid early-career paper measure.
m <- fread(file.path(data_dir, "descriptives/early_diversity_and_interdisciplinarity.csv"))
print(m[, .(authors = I_n,
            pearson_r = (I_times_d_sum - I_sum * d_sum / I_n) /
                sqrt((I_sum_sq - I_sum^2 / I_n) * (d_sum_sq - d_sum^2 / I_n)))])

wilson <- function(p, n) {
    z <- qnorm(.975)
    scale <- 1 + z^2 / n
    center <- (p + z^2 / (2 * n)) / scale
    radius <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / scale
    data.table(percent = 100 * p,
               lower = 100 * pmax(0, center - radius),
               upper = 100 * pmin(1, center + radius))
}

bins <- fread(file.path(data_dir, "descriptives/early_interdisciplinarity_bins.csv"))
bins[, total := sum(n), by = ibin]
shown <- bins[total >= 1000]
shown[, c("percent", "lower", "upper") := wilson(n / total, total)]
print(c(authors_shown_in_panel_d = sum(shown$n)))
print(shown)

cohorts <- fread(file.path(data_dir, "descriptives/diversity_by_cohort.csv"))
cohorts[, total := sum(n), by = first_publication_year]
cohorts[, c("percent", "lower", "upper") := wilson(n / total, total)]
print(cohorts[first_publication_year %in% c(1950, 2010)])
