# Table S2. Main interaction, pooled and by domain
library(arrow)
library(data.table)
library(fixest)

data_dir <- "model-data"  # Change this to the folder containing the extracted data.
setDTthreads(8)
arrow::set_cpu_count(8)

files <- list.files(file.path(data_dir, "main"), "[.]parquet$", full.names = TRUE)
papers <- rbindlist(lapply(files, read_parquet))
stopifnot(nrow(papers) == 100304404L)
papers[, `:=`(author_id = as.numeric(author_id), work_id = as.numeric(work_id))]
authors <- as.data.table(read_parquet(file.path(data_dir, "authors.parquet")))
author_row <- match(papers$author_id, as.numeric(authors$author_id))
stopifnot(!anyNA(author_row))
papers[, domain_id := authors$domain_id[author_row]]
rm(author_row)

# Weights come from the analysis data. Standard errors cluster by author and paper.
adjustment <- ssc(K.adj = FALSE, G.adj = FALSE, t.df = "min")
cluster <- vcov_cluster(~ author_id + work_id, ssc = adjustment, vcov_fix = FALSE)

estimate <- function(formula, data) {
    model <- feols(formula, data = data, weights = ~ paper_weight, vcov = cluster,
                   ssc = adjustment, fixef.rm = "none", fixef.tol = 1e-9,
                   fixef.iter = 10000L, mem.clean = TRUE, nthreads = 8L, lean = TRUE)
    stopifnot(nobs(model) == nrow(data), all(is.finite(se(model))))
    model
}

domains <- c(Pooled = NA, Physical = 1L, Life = 2L, Health = 3L, Social = 4L)
models <- list()
sample_sizes <- list()
for (label in names(domains)) {
    id <- domains[[label]]
    sample <- if (is.na(id)) papers else papers[domain_id == id]
    sample_sizes[[label]] <- c(observations = nrow(sample), authors = uniqueN(sample$author_id), papers = uniqueN(sample$work_id))

    # idr_rao_c is the interaction of paper interdisciplinarity and early diversity.
    models[[label]] <- estimate(outcome ~ idr_c + idr_rao_c + log_refs + log_team_h + age2
                               | author_id + paper_year, sample)
    rm(sample)
}
print(models)
print(do.call(rbind, sample_sizes))

# Figure 4. The five lines use the author mean within each diversity group.
cuts <- c(0.002835837268295671, 0.017090628509381846,
          0.03338824532905888, 0.05587396864968282)
authors[, group := findInterval(rao, cuts, left.open = TRUE)]
# Centers carried over from the reference sample.
d_center <- 0.0408484598325962
I_reference <- 0.413069100167677
terms <- c("idr_c", "idr_rao_c")

slopes <- list()
zero_slopes <- list()
for (label in names(domains)) {
    id <- domains[[label]]
    roster <- if (is.na(id)) authors else authors[domain_id == id]
    model <- models[[label]]
    b <- coef(model)[terms]
    V <- vcov(model)[terms, terms]
    crossing <- d_center - b[1] / b[2]
    zero_slopes[[label]] <- data.table(
        domain = label, d_at_zero = unname(crossing),
        authors_above = sum(roster$rao > crossing),
        percent_above = 100 * mean(roster$rao > crossing)
    )

    group_means <- roster[, .(authors = .N, mean_d = mean(rao)), by = group]
    contrasts <- cbind(1, group_means$mean_d - d_center)
    # Changes in predicted probability, in percentage points per 0.10 increase in I.
    slope <- drop(10 * contrasts %*% b)
    se <- 10 * sqrt(rowSums((contrasts %*% V) * contrasts))
    df <- sample_sizes[[label]][["authors"]] - 1
    margin <- qt(.975, df) * se
    slopes[[label]] <- cbind(
        domain = label, group_means,
        data.table(slope_pp = slope, lower = slope - margin,
                   upper = slope + margin, p = 2 * pt(-abs(slope / se), df))
    )
}
print(rbindlist(zero_slopes))
print(rbindlist(slopes)[order(domain, group)])
print(c(I_reference = I_reference))
