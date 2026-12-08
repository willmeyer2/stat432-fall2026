# Usage: Rscript project/analysis.R /path/to/dataset.csv /path/to/output-directory
# Dependencies: data.table, RLT, rpart, ggplot2, cluster and digest.
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 2L) stop("Supply the CSV path and an output directory.")
out <- args[2]
dir.create(out, recursive = TRUE, showWarnings = FALSE)

suppressPackageStartupMessages({
  library(data.table)
  library(ggplot2)
  library(RLT)
})
set.seed(432)
raw <- fread(args[1], na.strings = c("", "NA"), encoding = "UTF-8")
input_sha256 <- digest::digest(file = args[1], algo = "sha256")
unit_features <- c("danceability", "energy", "speechiness", "acousticness",
                   "instrumentalness", "liveness", "valence")
features <- c(unit_features, "loudness", "tempo", "duration_ms")
stopifnot(all(c(features, "track_id", "popularity", "artists", "track_name") %in% names(raw)))
missing <- data.table(field = names(raw),
                      missing = vapply(raw, function(x) sum(is.na(x)), integer(1)))
audit_id <- raw[, .(rows = .N, scores = uniqueN(popularity, na.rm = TRUE),
                    score_range = diff(range(popularity, na.rm = TRUE))), by = track_id]
audio_versions <- unique(raw[, c("track_id", features), with = FALSE])[, .N, by = track_id]
identity <- as.list(raw[, .(rows = .N, columns = ncol(raw), genres = uniqueN(track_genre),
                           exact_repeat_rows = sum(duplicated(.SD))) ,
                        .SDcols = setdiff(names(raw), names(raw)[1])])
identity <- c(identity, list(ids = nrow(audit_id), repeated_ids = sum(audit_id$rows > 1),
                            conflicting_ids = sum(audit_id$scores > 1),
                            conflicting_audio = sum(audio_versions$N > 1),
                            median_conflict_range = median(audit_id[scores > 1, score_range]),
                            max_conflict_range = max(audit_id$score_range)))
in_range <- function(x, low, high) is.finite(x) & x >= low & x <= high
valid <- c(list(track_id = !is.na(raw$track_id) & grepl("^[A-Za-z0-9]{22}$", raw$track_id),
                popularity = in_range(raw$popularity, 0, 100),
                duration_ms = is.finite(raw$duration_ms) & raw$duration_ms > 0,
                tempo = is.finite(raw$tempo) & raw$tempo > 0,
                loudness = is.finite(raw$loudness)),
           lapply(raw[, ..unit_features], in_range, low = 0, high = 1))
validity <- data.table(field = names(valid), rejected = vapply(valid, function(x) sum(!x), integer(1)))
eligible <- raw[Reduce(`&`, valid)]
identity$excluded_rows <- nrow(raw) - nrow(eligible)
identity$zero_pop_rows <- sum(raw$popularity == 0, na.rm = TRUE)
identity$zero_meter_rows <- sum(raw$time_signature == 0, na.rm = TRUE)
# Choose a measured audio vector without using popularity or averaging audio across versions.
tracks <- eligible[!duplicated(track_id)]
labels <- eligible[, .(score = as.numeric(median(unique(popularity))),
                       conflict = uniqueN(popularity) > 1), by = track_id]
tracks[labels, on = "track_id", `:=`(score = i.score, conflict = i.conflict)]
setorder(tracks, track_id)
stopifnot(!anyDuplicated(tracks$track_id), all(is.finite(tracks$score)))
identity$analysis_tracks <- nrow(tracks)
identity$analysis_zero <- sum(tracks$score == 0)
identity$analysis_conflicts <- sum(tracks$conflict)

# Link IDs by normalized full artist credit + title or identical raw audio inputs.
# Use all valid versions when constructing links, including ones not chosen above.
normalize <- function(x) tolower(gsub("[[:space:]]+", " ", trimws(x)))
versions <- unique(eligible[, c("track_id", "artists", "track_name", features), with = FALSE])
versions[, index := match(track_id, tracks$track_id)]
versions[, audio_key := .GRP, by = features]
versions[!is.na(artists) & !is.na(track_name),
         name_key := .GRP, by = .(normalize(artists), normalize(track_name))]
# Propagate minimum ID index until connected groups agree across both links.
group <- seq_len(nrow(tracks))
repeat {
  versions[, tag := group[index]]
  versions[, tag := min(tag), by = audio_key]
  versions[!is.na(name_key), tag := min(tag), by = name_key]
  updated <- versions[, .(tag = min(tag)), by = index]
  next_group <- updated$tag[match(seq_along(group), updated$index)]
  if (identical(group, next_group)) break
  group <- next_group
}
stopifnot(versions[, all(uniqueN(group[index]) == 1L), by = audio_key]$V1,
          versions[!is.na(name_key), all(uniqueN(group[index]) == 1L), by = name_key]$V1)
tracks[, group := group]
groups <- unique(group)
test_groups <- sample(groups, floor(0.2 * length(groups)))
test <- which(group %in% test_groups)
dev <- which(!group %in% test_groups)
dev_groups <- unique(group[dev])
fold_map <- setNames(sample(rep(1:3, length.out = length(dev_groups))), dev_groups)
fold <- unname(fold_map[as.character(group[dev])])
stopifnot(!any(group[dev] %in% group[test]),
          all(vapply(1:3, function(k) !any(group[dev[fold != k]] %in% group[dev[fold == k]]),
                     logical(1))))
splits <- rbind(data.table(split = "Holdout", tracks = length(test), groups = length(test_groups)),
                data.table(split = "Development", tracks = length(dev), groups = length(dev_groups)),
                rbindlist(lapply(1:3, function(k) {
                  data.table(split = paste("CV assessment", k), tracks = sum(fold == k),
                             groups = uniqueN(group[dev[fold == k]]))
                })))
identity$linked_groups <- length(groups)
identity$multi_id_groups <- sum(table(group) > 1)
identity$max_group <- max(table(group))

x <- as.data.frame(tracks[, ..features])
x$duration_ms <- log(x$duration_ms / 1000)
names(x)[names(x) == "duration_ms"] <- "log_duration"
y <- tracks$score
feature_summary <- rbindlist(lapply(seq_along(x), function(j) {
  v <- x[dev, j]
  data.table(feature = names(x)[j], mean = mean(v), sd = sd(v),
             p05 = as.numeric(quantile(v, .05)), median = median(v),
             p95 = as.numeric(quantile(v, .95)))
}))

# PCA and K-means fit using development predictors only.
pca <- prcomp(x[dev, ], center = TRUE, scale. = TRUE)
# Orient the first axis so its energy loading is positive.
pca$rotation[, 1] <- pca$rotation[, 1] * sign(pca$rotation["energy", 1])
z_dev <- scale(x[dev, ], pca$center, pca$scale)
z_test <- scale(x[test, ], pca$center, pca$scale)
variance <- pca$sdev^2 / sum(pca$sdev^2)
set.seed(433)
selection <- sample(seq_len(nrow(z_dev)), 5000)
sil_rows <- sample(selection, 1800)
sil_dist <- dist(z_dev[sil_rows, ])
nearest <- function(z, centers) {
  squared <- outer(rowSums(z^2), rowSums(centers^2), `+`) - 2 * tcrossprod(z, centers)
  max.col(-squared, ties.method = "first")
}
candidates <- lapply(2:8, function(k) {
  fit <- kmeans(z_dev[selection, ], k, nstart = 20, iter.max = 100)
  membership <- nearest(z_dev[sil_rows, ], fit$centers)
  data.table(k = k, silhouette = mean(cluster::silhouette(membership, sil_dist)[, 3]),
             within_fraction = fit$tot.withinss / fit$totss, min_share = min(fit$size) / length(selection))
})
cluster_fit <- rbindlist(candidates)
best_k <- cluster_fit$k[which.max(cluster_fit$silhouette)]
km <- kmeans(z_dev, best_k, nstart = 20, iter.max = 150, algorithm = "Lloyd")
centers <- km$centers[order(km$centers[, "acousticness"]), , drop = FALSE]
cluster_dev <- nearest(z_dev, centers)
cluster_test <- nearest(z_test, centers)
cluster_summary <- data.table(cluster = cluster_test, y = y[test],
                              group = group[test])[, .(tracks = .N, mean = mean(y),
                               sd = sd(y), q25 = as.numeric(quantile(y, .25)),
                               median = median(y), q75 = as.numeric(quantile(y, .75)),
                               zero_share = mean(y == 0)), by = cluster][order(cluster)]
cluster_summary[, dev_tracks := tabulate(cluster_dev, nbins = best_k)]
cluster_r2 <- sum(cluster_summary$tracks * (cluster_summary$mean - mean(y[test]))^2) /
  sum((y[test] - mean(y[test]))^2)

# Validation. All models use identical analysis/assessment rows at each split.
forest_grid <- CJ(mtry = c(3L, 7L), nmin = c(10L, 45L))
boost_grid <- CJ(depth = c(2L, 4L), trees = c(60L, 150L))
forest_fit <- function(a, mtry, nmin, seed) {
  set.seed(seed)
  RLT::RLT(x[a, ], y[a], ntrees = 180L, mtry = mtry, nmin = nmin,
           split.gen = "rank", nsplit = 12L, resample.prob = 1,
           replacement = TRUE, reinforcement = FALSE, importance = FALSE,
           use.cores = 1)
}
forest_predict <- function(model, new_x) predict(model, new_x)$Prediction
boost_path <- function(a, b, depth, checkpoints) {
  # Squared-error gradients are residuals. Subsampling is confined to fitting rows.
  set.seed(434 + depth)
  train <- x[a, ]
  validation <- x[b, ]
  intercept <- mean(y[a])
  train_pred <- rep(intercept, length(a))
  val_pred <- rep(intercept, length(b))
  train$.residual <- y[a] - train_pred
  result <- matrix(NA_real_, length(b), length(checkpoints))
  for (i in seq_len(max(checkpoints))) {
    train$.residual <- y[a] - train_pred
    sample_rows <- sample.int(nrow(train), floor(0.7 * nrow(train)))
    tree <- rpart::rpart(.residual ~ ., data = train[sample_rows, ], method = "anova",
                         control = rpart::rpart.control(maxdepth = depth, cp = 0,
                                                        minbucket = 25, xval = 0))
    train_pred <- train_pred + 0.08 * predict(tree, train)
    val_pred <- val_pred + 0.08 * predict(tree, validation)
    if (i %in% checkpoints) result[, match(i, checkpoints)] <- val_pred
  }
  result
}

linear_fit <- function(a, b) {
  fit <- lm(.response ~ ., data = transform(x[a, ], .response = y[a]))
  predict(fit, x[b, ])
}
clip <- function(v) pmin(100, pmax(0, v))
score_model <- function(observed, prediction) {
  prediction <- clip(prediction)
  c(rmse = sqrt(mean((observed - prediction)^2)),
    mae = mean(abs(observed - prediction)),
    r2 = 1 - sum((observed - prediction)^2) / sum((observed - mean(observed))^2))
}
record <- function(fold_id, family, tuning, observed, prediction) {
  stopifnot(length(observed) == length(prediction), all(is.finite(prediction)))
  metrics <- as.list(score_model(observed, prediction))
  as.data.table(c(list(fold = fold_id, model = family, setting = tuning, n = length(observed)),
                  metrics))
}
rf_label <- with(forest_grid, paste0("mtry=", mtry, ", nmin=", nmin))
gb_label <- with(boost_grid, paste0("depth=", depth, ", trees=", trees))
validate_fold <- function(k) {
  cv_rows <- list()
  stability <- list()
  a <- dev[fold != k]
  b <- dev[fold == k]
  cv_rows <- c(cv_rows, list(record(k, "Mean baseline", "Mean", y[b], rep(mean(y[a]), length(b))),
                            record(k, "Linear regression", "OLS", y[b], linear_fit(a, b))))
  for (i in seq_len(nrow(forest_grid))) {
    message("CV fold ", k, ", forest ", rf_label[i])
    fit <- forest_fit(a, forest_grid$mtry[i], forest_grid$nmin[i], 500 + k)
    validation <- predict(fit, x[b, ])
    cv_rows[[length(cv_rows) + 1L]] <- record(k, "Random forest", rf_label[i],
                                               y[b], validation$Prediction)
    half <- rowMeans(validation$AllPrediction[, 1:90, drop = FALSE])
    stability[[i]] <- record(k, "Random forest", rf_label[i], y[b], half)
  }
  for (depth in unique(boost_grid$depth)) {
    message("CV fold ", k, ", boosting depth ", depth)
    i <- which(boost_grid$depth == depth)
    p <- boost_path(a, b, depth, boost_grid$trees[i])
    for (j in seq_along(i)) {
      cv_rows <- c(cv_rows, list(record(k, "Gradient boosting", gb_label[i[j]], y[b], p[, j])))
    }
  }
  list(scores = rbindlist(cv_rows), stability = rbindlist(stability))
}
workers <- as.integer(Sys.getenv("STAT432_CV_WORKERS", "1"))
stopifnot(length(workers) == 1L, !is.na(workers), workers >= 1L)
by_fold <- if (.Platform$OS.type == "unix" && workers > 1L) {
  parallel::mclapply(1:3, validate_fold, mc.cores = min(workers, 3L), mc.set.seed = FALSE)
} else {
  lapply(1:3, validate_fold)
}
stopifnot(all(vapply(by_fold, is.list, logical(1))))
cv_detail <- rbindlist(lapply(by_fold, "[[", "scores"))
stability <- rbindlist(lapply(by_fold, "[[", "stability"))[
  , .(rmse_90 = sqrt(weighted.mean(rmse^2, n))), by = setting]
cv <- cv_detail[, .(rmse = sqrt(weighted.mean(rmse^2, n)), mae = weighted.mean(mae, n)),
                by = .(model, setting)][order(rmse)]
winners <- cv[, .SD[1], by = model]
champion <- winners[model != "Mean baseline"][1, model]
rf_best <- match(winners[model == "Random forest", setting], rf_label)
gb_best <- match(winners[model == "Gradient boosting", setting], gb_label)
forest <- forest_fit(dev, forest_grid$mtry[rf_best], forest_grid$nmin[rf_best], 699)
predictions <- list("Mean baseline" = rep(mean(y[dev]), length(test)),
                    "Linear regression" = linear_fit(dev, test),
                    "Random forest" = forest_predict(forest, x[test, ]),
                    "Gradient boosting" = boost_path(dev, test, boost_grid$depth[gb_best],
                                                     boost_grid$trees[gb_best])[, 1])
predictions <- lapply(predictions, clip)
holdout <- rbindlist(lapply(names(predictions), function(name) {
  as.data.table(c(list(model = name), as.list(score_model(y[test], predictions[[name]]))))
}))
holdout <- merge(holdout, winners[, .(model, setting, cv_rmse = rmse)], by = "model")
setorder(holdout, cv_rmse)

zero_ids <- eligible[, .(has_zero = any(popularity == 0),
                         has_positive = any(popularity > 0)), by = track_id]
zero_conflicts <- zero_ids[has_zero & has_positive, .N]
zero_diag <- data.table(actual = y[test], prediction = predictions[["Random forest"]],
                        baseline = predictions[["Mean baseline"]])
zero_diag[, label := fifelse(actual == 0, "Zero", "Positive")]
zero_errors <- zero_diag[, .(tracks = .N, forest_mae = mean(abs(actual - prediction)),
                             baseline_mae = mean(abs(actual - baseline)),
                             squared_error = sum((actual - prediction)^2)), by = label]
zero_errors[, squared_error_share := squared_error / sum(squared_error)]
fwrite(zero_errors, file.path(out, "zero-score-errors.csv"))
writeLines(as.character(zero_conflicts), file.path(out, "mixed-zero-ids.txt"))

# Paired uncertainty resamples recording groups in the holdout, conditional on the fits.
group_loss <- data.table(group = group[test],
                         base = (y[test] - predictions[["Mean baseline"]])^2,
                         best = (y[test] - predictions[[champion]])^2
                         )[, .(n = .N, base = sum(base), best = sum(best)), by = group]
set.seed(701)
delta <- replicate(800, {
  j <- sample.int(nrow(group_loss), replace = TRUE)
  sqrt(sum(group_loss$base[j]) / sum(group_loss$n[j])) -
    sqrt(sum(group_loss$best[j]) / sum(group_loss$n[j]))
})
delta_ci <- quantile(delta, c(.025, .975))
sensitivity <- rbindlist(lapply(names(predictions), function(name) {
  keep <- !tracks$conflict[test]
  as.data.table(c(list(model = name), as.list(score_model(y[test][keep], predictions[[name]][keep]))))
}))
set.seed(702)
importance <- data.table(feature = names(x), delta_rmse = vapply(names(x), function(feature) {
  permuted <- x[test, ]
  permuted[[feature]] <- sample(permuted[[feature]])
  sqrt(mean((y[test] - clip(forest_predict(forest, permuted)))^2)) -
    holdout[model == "Random forest", rmse]
}, numeric(1)))[order(-delta_rmse)]
diagnostic <- data.table(actual = y[test], predicted = predictions[[champion]])
diagnostic[, score_band := cut(actual, c(-1, 0, 20, 40, 60, 80, 100), include.lowest = TRUE)]
bands <- diagnostic[, .(n = .N, observed = mean(actual), predicted = mean(predicted),
                        bias = mean(predicted - actual)), by = score_band][order(score_band)]
baseline_rmse <- holdout[model == "Mean baseline", rmse]
champion_rmse <- holdout[model == champion, rmse]

theme_set(theme_minimal(base_size = 12) + theme(panel.grid.minor = element_blank()))
save_plot <- function(name, plot, height = 3.5) {
  ggsave(file.path(out, paste0(name, ".png")), plot, width = 7, height = height, dpi = 150)
}
save_plot("popularity", ggplot(data.table(popularity = y[dev]), aes(popularity)) +
            geom_histogram(binwidth = 5, boundary = 0, closed = "left", fill = "#256C70") +
            labs(x = "Popularity score", y = "Development tracks"))
display_scores <- as.data.table((z_test %*% pca$rotation)[, 1:2])
display_scores[, cluster := factor(cluster_test)]
set.seed(703)
save_plot("clusters", ggplot(display_scores[sample.int(.N, min(.N, 4500))],
                             aes(PC1, PC2, colour = cluster)) +
            geom_point(alpha = .38, size = .75) +
            scale_colour_viridis_d(end = .85) +
            labs(x = sprintf("PC1 (%.1f%%)", 100 * variance[1]),
                 y = sprintf("PC2 (%.1f%%)", 100 * variance[2]), colour = "Cluster"))
save_plot("cluster_scores", ggplot(data.table(cluster = factor(cluster_test), popularity = y[test]),
                                  aes(cluster, popularity)) +
            geom_boxplot(fill = "#B4DAD5", outlier.alpha = .2) +
            stat_summary(fun = mean, geom = "point", colour = "#AA3E1B", size = 2) +
            labs(x = "Audio cluster", y = "Holdout popularity score"))
save_plot("predictions", ggplot(diagnostic, aes(actual, predicted)) +
            geom_bin_2d(binwidth = c(4, 4)) + scale_fill_viridis_c(trans = "log10") +
            geom_abline(slope = 1, intercept = 0, colour = "#D85F29", linetype = 2) +
            coord_equal(xlim = c(0,100), ylim = c(0,100)) +
            labs(x = "Observed popularity", y = "Predicted popularity", fill = "Tracks"), 4.7)

result <- list(identity = identity, missing = missing, validity = validity, splits = splits,
               feature_summary = feature_summary, variance = variance, rotation = pca$rotation,
               cluster_fit = cluster_fit, cluster_summary = cluster_summary, centers = centers,
               cluster_r2 = cluster_r2, cv_detail = cv_detail, cv = cv, stability = stability, holdout = holdout,
               champion = champion, delta_ci = delta_ci, delta = baseline_rmse - champion_rmse,
               sensitivity = sensitivity, importance = importance, bands = bands,
               input_sha256 = input_sha256, session = capture.output(sessionInfo()))
saveRDS(result, file.path(out, "analysis-results.rds"))
print(identity)
print(holdout)
print(cluster_summary)

# Development summaries use the transformed predictors supplied to the models.
summarize_variable <- function(values) {
  c(mean = mean(values), sd = sd(values), q25 = unname(quantile(values, .25)),
    median = median(values), q75 = unname(quantile(values, .75)))
}
descriptive <- as.data.frame(t(vapply(c(list(popularity = y[dev]), x[dev, ]),
                                      summarize_variable, numeric(5))))
fwrite(data.table(variable = rownames(descriptive), descriptive),
       file.path(out, "descriptive.csv"))
correlations <- cor(x[dev, ])
cells <- as.data.table(as.table(correlations))
setnames(cells, c("horizontal", "vertical", "r"))
cells[, horizontal := factor(horizontal, levels = names(x))]
cells[, vertical := factor(vertical, levels = rev(names(x)))]
heatmap <- ggplot(cells, aes(horizontal, vertical, fill = r)) +
  geom_tile(colour = "white") +
  geom_text(aes(label = sprintf("%.2f", r)), size = 2.6) +
  scale_fill_gradient2(low = "#c58263", mid = "white", high = "#6da8ac",
                       limits = c(-1, 1), name = "Pearson r") +
  coord_equal() + labs(x = NULL, y = NULL) +
  theme_minimal(base_size = 10) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), panel.grid = element_blank())
ggsave(file.path(out, "correlation.png"), heatmap, width = 8.3, height = 6, dpi = 150)
fwrite(cells, file.path(out, "correlations.csv"))

# Sensitivity to conditioning on a positive recorded response. Keep the original
# recording groups and selected hyperparameters fixed to isolate the training change.
positive_dev <- dev[y[dev] > 0]
positive_test <- test[y[test] > 0]
positive_forest <- forest_fit(positive_dev, forest_grid$mtry[rf_best],
                              forest_grid$nmin[rf_best], 699)
positive_predictions <- list(
  original_mean = predictions[["Mean baseline"]][y[test] > 0],
  original_forest = predictions[["Random forest"]][y[test] > 0],
  positive_mean = rep(mean(y[positive_dev]), length(positive_test)),
  positive_forest = clip(forest_predict(positive_forest, x[positive_test, ]))
)
positive_scores <- rbindlist(lapply(names(positive_predictions), function(model) {
  pred <- positive_predictions[[model]]
  stopifnot(length(pred) == length(positive_test), all(is.finite(pred)))
  as.data.table(c(list(model = model, development = if (startsWith(model, "positive"))
    length(positive_dev) else length(dev), assessment = length(positive_test)),
    as.list(score_model(y[positive_test], pred))))
}))
fwrite(positive_scores, file.path(out, "positive-sensitivity.csv"))
