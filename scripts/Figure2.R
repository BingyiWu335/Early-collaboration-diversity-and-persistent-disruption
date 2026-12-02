# Figure 2. Paper interdisciplinarity by career age and career length by entry year
library(data.table)

data_dir <- "model-data"
trajectory <- fread(file.path(data_dir, "descriptives/career_interdisciplinarity.csv"))
# Each author contributes one mean per career age with valid papers.
trajectory[, mean_I := I_sum / I_n]
trajectory[, margin := qt(.975, I_n - 1) *
    sqrt((I_sum_sq - I_sum^2 / I_n) / (I_n - 1) / I_n)]
trajectory[, ':='(lower = mean_I - margin, upper = mean_I + margin)]

social <- trajectory[domain_id == 4]
ends <- social[career_age == 20 & group %in% c(0, 4), .(group, mean_I)]
gap <- ends[group == 4, mean_I] - ends[group == 0, mean_I]
social_mean <- social[, sum(I_sum) / sum(I_n)]
print(ends)
print(c(gap_at_age_20 = gap, social_mean = social_mean,
        percent_of_social_mean = 100 * gap / social_mean))

# Career length includes the first and last publication years.
lengths <- fread(file.path(data_dir, "descriptives/career_length.csv"))
lengths[, mean_years := span_sum / span_n]
lengths[, margin := qt(.975, span_n - 1) *
    sqrt((span_sum_sq - span_sum^2 / span_n) / (span_n - 1) / span_n)]
lengths[, ':='(lower = pmax(1, mean_years - margin),
              upper = pmin(2026 - first_publication_year, mean_years + margin))]
print(lengths[first_publication_year %in% c(1950, 1980, 2010)])
