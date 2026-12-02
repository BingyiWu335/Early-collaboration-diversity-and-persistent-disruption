# Figure 3. Reference disruption and citation persistence
library(data.table)

data_dir <- "model-data"
trajectory <- fread(file.path(data_dir, "descriptives/career_disruption.csv"))
trajectory[, ':='(Dr = Dr_sum / Dr_n, persistence = 1 - Dc_sum / Dc_n)]
trajectory[, ':='(
    Dr_margin = qt(.975, Dr_n - 1) *
        sqrt((Dr_sum_sq - Dr_sum^2 / Dr_n) / (Dr_n - 1) / Dr_n),
    persistence_margin = qt(.975, Dc_n - 1) *
        sqrt((Dc_sum_sq - Dc_sum^2 / Dc_n) / (Dc_n - 1) / Dc_n))]
trajectory[, ':='(Dr_lower = Dr - Dr_margin, Dr_upper = Dr + Dr_margin,
                 persistence_lower = persistence - persistence_margin,
                 persistence_upper = persistence + persistence_margin)]

# For the career means, take each author's mean across papers before averaging authors.
careers <- fread(file.path(data_dir, "descriptives/lifetime_disruption.csv"))
careers[, ':='(Dr = Dr_sum / Dr_n, persistence = 1 - Dc_sum / Dc_n)]
print(careers[, .(domain_id, group, Dr_n, Dc_n, Dr, persistence)])
