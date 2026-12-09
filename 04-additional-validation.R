# ---
# Script: 04-additional-validation.R
# Purpose: Additional validation and robustness checks requested in peer review.
#
# IMPORTANT -- this script is strictly ADDITIVE:
#   * It only READS the outputs of 00-03 (model data, final models,
#     final_predictions.csv). It does not refit or overwrite the final models,
#     the predictions, the Bayesian trend model or any existing table/figure.
#   * All outputs are written with the prefix "val_" into the same versioned
#     results directory, so no existing file is touched.
#
# Checks:
#   A. Hold-out validation by mine and by mining-system class
#        A1 random mine-years (reference; reproduces the nested-CV setting)
#        A2 whole mines held out (mine-grouped 5-fold x 5 repeats)
#        A3 leave-one-class-out: process route, ore body group, mine type
#        A4 leave-one-class-out: ore grade / precipitation / production terciles
#        A5 leave-one-cluster-out: k-means clusters of mining systems
#      Same protocol as the LORO/LOCO audit in 01-train-models.R: fixed
#      consensus features and best algorithm, recipe refitted on each
#      training set, no re-selection.
#   B. Predictor ablation: uniform intensity coefficient -> production + ore
#      grade -> + operational/geological -> + climate, for a linear model and
#      a random forest on identical folds. Separates the contribution of the
#      additional predictors from that of model complexity.
#   C. Partial dependence of the final raw water model (physical direction and
#      magnitude of each predictor's effect).
#   D. Coverage of the prediction domain by the training data.
#   E. Robustness of the global level: share of reported data, reported-only
#      intensity, bounding scenarios against the literature coefficient, the
#      global total under a much simpler model specification, and the
#      hold-out accuracy for the largest water users.
#   F. Robustness of site-level trends and the quadrant analysis: directional
#      probabilities, probability-weighted quadrant shares.
#   G. Reporting coverage over time and its effect on the aggregate series.
#
# Usage:
#   Rscript 04-additional-validation.R [results_dir] [model_data_dir]
#   Without arguments the most recent versioned directories are used, as in
#   scripts 02 and 03.
# ---

source("utils.R")

# ---------------------------------------------------------------------------
# Directories
# ---------------------------------------------------------------------------
args       <- commandArgs(trailingOnly = TRUE)
ts_pattern <- "\\d{8}_\\d{6}$"
latest_dir <- function(root) {
  tail(sort(Filter(function(x) grepl(ts_pattern, x),
                   list.dirs(root, recursive = FALSE))), 1)
}
results_dir    <- if (length(args) >= 1) args[1] else latest_dir("./results")
model_data_dir <- if (length(args) >= 2) args[2] else latest_dir("./model_data")
stopifnot(dir.exists(results_dir), dir.exists(model_data_dir),
          file.exists(file.path(results_dir, "rw_final_model.rds")),
          file.exists(file.path(results_dir, "final_predictions.csv")))
message("Results dir : ", results_dir)
message("Model data  : ", model_data_dir)

out_file <- function(name) file.path(results_dir, paste0("val_", name))

# ---------------------------------------------------------------------------
# Inputs (read-only)
# ---------------------------------------------------------------------------
rw_final <- read_rds(file.path(results_dir, "rw_final_model.rds"))
tw_final <- read_rds(file.path(results_dir, "tw_final_model.rds"))

model_data <- read_csv2(file.path(model_data_dir, "ts_model_data.csv"),
                        show_col_types = FALSE) |>
  mutate_if(is.character, as.factor)

final_preds <- read_csv2(file.path(results_dir, "final_predictions.csv"),
                         show_col_types = FALSE)

# Predictor sets -- must mirror 01-train-models.R
rw_predictors <- c("production", "ore_grade", "mine_type", "process_route",
                   "annual_ppt_mm", "annual_aet_mm", "ore_body_group",
                   "byproduct_production")
tw_predictors <- c("raw_water", "ore_grade", "mine_type", "process_route",
                   "annual_ppt_mm", "annual_aet_mm", "ore_body_group",
                   "byproduct_production")

rw_all <- model_data |>
  select(id, id_mine, target = raw_water, all_of(rw_predictors)) |>
  filter(production > 0, ore_grade > 0) |>
  drop_na()
tw_all <- model_data |>
  select(id, id_mine, target = total_water, all_of(tw_predictors)) |>
  filter(raw_water > 0, ore_grade > 0) |>
  drop_na()

message(sprintf("RW: %d mine-years from %d mines | TW: %d mine-years from %d mines",
                nrow(rw_all), n_distinct(rw_all$id_mine),
                nrow(tw_all), n_distinct(tw_all$id_mine)))

# Preprocessing recipe -- same steps as 01-train-models.R. `interact` is the
# numeric predictor interacted with process route (production for RW,
# raw_water for TW); the interaction is only added when both are present.
make_recipe <- function(df, interact = NULL) {
  rec <- recipe(target ~ ., data = df) |>
    step_log(all_numeric(), base = 10) |>
    step_center(all_numeric_predictors()) |>
    step_scale(all_numeric_predictors())
  if (any(vapply(df, is.factor, logical(1)))) {
    rec <- rec |>
      step_unknown(all_nominal_predictors()) |>
      step_dummy(all_nominal_predictors())
  }
  if (!is.null(interact) && all(c(interact, "process_route") %in% names(df))) {
    rec <- rec |>
      step_interact(terms = as.formula(sprintf(
        "~ starts_with('%s') * starts_with('process_route')", interact)))
  }
  rec |> step_nzv(all_predictors())
}

################################################################################
####
####  A. HOLD-OUT VALIDATION BY MINE AND BY MINING-SYSTEM CLASS
####
################################################################################

# Metrics. obs/pred are in log10 space.
#   Log10RMSE, MAPE, Rsquared : as in 01-train-models.R
#   bias_log10    : mean(obs - pred); > 0 means the model under-predicts
#   pred_obs_sum  : sum(pred) / sum(obs) on the original scale, i.e. how the
#                   summed volume of the held-out set is reproduced (< 1 means
#                   the aggregate is under-estimated)
holdout_metrics <- function(obs_log, pred_log) {
  obs  <- 10^obs_log
  pred <- 10^pred_log
  tibble(
    Log10RMSE    = sqrt(mean((obs_log - pred_log)^2)),
    mult_error   = 10^Log10RMSE,
    MAPE         = mean(abs(obs - pred) / obs) * 100,
    Rsquared     = suppressWarnings(cor(obs, pred)^2),
    bias_log10   = mean(obs_log - pred_log),
    pred_obs_sum = sum(pred) / sum(obs)
  )
}

# Fit on df[-test_idx, ], predict df[test_idx, ]. Mirrors run_geographic_cv()
# in 01-train-models.R. `features = NULL` uses every column of the baked data.
holdout_fold <- function(df, test_idx, base_recipe, features, method,
                         seed = 9867L) {
  train_df <- df[-test_idx, , drop = FALSE]
  test_df  <- df[ test_idx, , drop = FALSE]
  prepped  <- prep(base_recipe, training = train_df)
  tr <- bake(prepped, new_data = NULL)
  te <- bake(prepped, new_data = test_df)
  avail <- if (is.null(features)) setdiff(names(tr), "target") else
    intersect(features, names(tr))
  set.seed(seed)
  model <- train(x = as.data.frame(tr[, avail, drop = FALSE]), y = tr$target,
                 method = method, trControl = trainControl(method = "none"))
  tibble(row      = test_idx,
         obs_log  = te$target,
         pred_log = as.numeric(predict(
           model, newdata = as.data.frame(te[, avail, drop = FALSE]))))
}

# Run a list of folds (each a vector of test row indices) and stack results.
run_folds <- function(df, folds, base_recipe, features, method) {
  bind_rows(lapply(names(folds), function(f) {
    holdout_fold(df, folds[[f]], base_recipe, features, method) |>
      mutate(fold = f)
  }))
}

# ---- Fold constructors ------------------------------------------------------
# Random mine-years: stratified 5-fold x 5 repeats, as in the nested CV.
folds_random <- function(strata, k = 5L, times = 5L, seed = 9867L) {
  set.seed(seed)
  tr <- createMultiFolds(strata, k = k, times = times)
  lapply(tr, function(i) setdiff(seq_along(strata), i))
}

# Whole mines: every mine-year of a mine is in the same fold.
folds_by_mine <- function(id_mine, k = 5L, times = 5L, seed = 9867L) {
  set.seed(seed)
  mines <- unique(id_mine)
  out <- list()
  for (r in seq_len(times)) {
    assign <- setNames(sample(rep(seq_len(k), length.out = length(mines))),
                       mines)
    for (f in seq_len(k)) {
      out[[sprintf("Fold%d.Rep%d", f, r)]] <-
        which(assign[as.character(id_mine)] == f)
    }
  }
  out
}

# Leave-one-class-out; classes that are too small to test, or that would
# leave too few training rows, are skipped.
folds_by_class <- function(class_vec, min_test = 5L, min_train = 30L) {
  lv <- sort(unique(as.character(class_vec)))
  out <- lapply(setNames(lv, lv), function(g) which(class_vec == g))
  Filter(function(i) length(i) >= min_test &&
           (length(class_vec) - length(i)) >= min_train, out)
}

# Mine-level tercile of a numeric predictor (so a mine is never split).
mine_tercile <- function(df, var) {
  m <- df |>
    group_by(id_mine) |>
    summarise(v = mean(.data[[var]]), .groups = "drop") |>
    mutate(cls = c("low", "medium", "high")[ntile(v, 3)])
  factor(m$cls[match(df$id_mine, m$id_mine)],
         levels = c("low", "medium", "high"))
}

# Mine-level k-means clusters of mining systems, from the standardised numeric
# predictors (log10 mine means) and one-hot categorical predictors.
mine_clusters <- function(df, num_vars, cat_vars, k = 5L, seed = 9867L) {
  mode_chr <- function(x) names(which.max(table(as.character(x))))
  m <- df |>
    group_by(id_mine) |>
    summarise(across(all_of(num_vars), ~ mean(log10(.x + 1e-6))),
              across(all_of(cat_vars), mode_chr), .groups = "drop")
  x <- cbind(scale(as.matrix(m[, num_vars])),
             model.matrix(~ . - 1, data = mutate(m[, cat_vars],
                                                 across(everything(), factor))))
  set.seed(seed)
  km <- kmeans(x, centers = k, nstart = 50)
  m$cluster <- paste0("C", km$cluster)
  profile <- m |>
    group_by(cluster) |>
    summarise(n_mines = n(),
              across(all_of(num_vars), ~ round(10^median(.x), 2),
                     .names = "median_{.col}"),
              across(all_of(cat_vars), mode_chr, .names = "main_{.col}"),
              .groups = "drop")
  list(cluster = m$cluster[match(df$id_mine, m$id_mine)], profile = profile)
}

# ---- Full audit for one outcome ---------------------------------------------
run_holdout_audit <- function(df_all, predictors, interact, final_obj,
                              strata_var, label) {
  ids      <- select(df_all, id, id_mine)
  df       <- select(df_all, target, all_of(predictors))
  rec      <- make_recipe(df, interact = interact)
  features <- final_obj$features
  method   <- final_obj$model$method

  num_for_clusters <- intersect(c("production", "raw_water", "ore_grade",
                                  "annual_ppt_mm", "annual_aet_mm"), predictors)
  cl <- mine_clusters(df_all, num_for_clusters,
                      c("process_route", "ore_body_group", "mine_type"))

  schemes <- list(
    "Random mine-years (reference)" = folds_random(df[[strata_var]]),
    "Whole mines"                   = folds_by_mine(ids$id_mine),
    "Process route"                 = folds_by_class(df$process_route),
    "Ore body group"                = folds_by_class(df$ore_body_group),
    "Mine type"                     = folds_by_class(df$mine_type),
    "Ore grade tercile"             = folds_by_class(mine_tercile(df_all, "ore_grade")),
    "Precipitation tercile"         = folds_by_class(mine_tercile(df_all, "annual_ppt_mm")),
    "Mining-system cluster"         = folds_by_class(cl$cluster)
  )
  if ("production" %in% predictors) {
    schemes[["Production tercile"]] <-
      folds_by_class(mine_tercile(df_all, "production"))
  }

  preds <- bind_rows(lapply(names(schemes), function(s) {
    message(sprintf("  [%s] %s: %d hold-out sets", label, s, length(schemes[[s]])))
    run_folds(df, schemes[[s]], rec, features, method) |>
      mutate(scheme = s)
  })) |>
    mutate(model = label, id = ids$id[row], id_mine = ids$id_mine[row])

  repeated <- c("Random mine-years (reference)", "Whole mines")

  # Repeated schemes: pooled metrics + mean/SD across the 25 folds.
  smry_rep <- preds |>
    filter(scheme %in% repeated) |>
    group_by(model, scheme) |>
    group_modify(~ {
      fold_rmse <- .x |>
        group_by(fold) |>
        summarise(r = sqrt(mean((obs_log - pred_log)^2)), .groups = "drop")
      bind_cols(
        tibble(held_out = "5-fold x 5 repeats",
               n_test = n_distinct(.x$id), n_mines_test = n_distinct(.x$id_mine)),
        holdout_metrics(.x$obs_log, .x$pred_log),
        tibble(Log10RMSE_fold_mean = mean(fold_rmse$r),
               Log10RMSE_fold_sd   = sd(fold_rmse$r)))
    }) |>
    ungroup()

  # Class schemes: one row per held-out class.
  smry_cls <- preds |>
    filter(!scheme %in% repeated) |>
    group_by(model, scheme, held_out = fold) |>
    group_modify(~ bind_cols(
      tibble(n_test = n_distinct(.x$id), n_mines_test = n_distinct(.x$id_mine)),
      holdout_metrics(.x$obs_log, .x$pred_log))) |>
    ungroup()

  list(summary = bind_rows(smry_rep, smry_cls) |>
         mutate(scheme = factor(scheme, levels = names(schemes))) |>
         arrange(scheme) |>
         mutate(scheme = as.character(scheme)),
       preds   = preds,
       profile = mutate(cl$profile, model = label, .before = 1))
}

message("\n=== A. Hold-out validation by mine and mining-system class ===")
rw_audit <- run_holdout_audit(rw_all, rw_predictors, "production", rw_final,
                              strata_var = "process_route", label = "Raw water")
tw_audit <- run_holdout_audit(tw_all, tw_predictors, "raw_water", tw_final,
                              strata_var = "mine_type", label = "Total water")

holdout_summary <- bind_rows(rw_audit$summary, tw_audit$summary)
write_csv(holdout_summary, out_file("holdout_summary.csv"))
write_csv(bind_rows(rw_audit$preds, tw_audit$preds) |>
            select(model, scheme, fold, id, id_mine, obs_log, pred_log),
          out_file("holdout_predictions.csv"))
write_csv(bind_rows(rw_audit$profile, tw_audit$profile),
          out_file("holdout_cluster_profiles.csv"))

message("Hold-out summary:")
print(as.data.frame(holdout_summary |>
        mutate(across(where(is.numeric), ~ round(.x, 3)))), row.names = FALSE)

# ---- Figure: Log10RMSE by hold-out scheme ----
plot_holdout <- function(smry, title) {
  ref <- smry$Log10RMSE[smry$scheme == "Random mine-years (reference)"]
  smry |>
    mutate(label  = ifelse(held_out == "5-fold x 5 repeats", scheme,
                           paste0(scheme, ": ", held_out)),
           label  = factor(label, levels = rev(label)),
           kind   = case_when(
             scheme == "Random mine-years (reference)" ~ "Reference",
             scheme == "Whole mines"                   ~ "Whole mines",
             TRUE                                      ~ "Class held out")) |>
    ggplot(aes(x = label, y = Log10RMSE, fill = kind)) +
    geom_col() +
    geom_hline(yintercept = ref, linetype = "dashed", colour = "grey40") +
    geom_text(aes(label = paste0("n=", n_test)), hjust = -0.15, size = 3) +
    coord_flip() +
    scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
    scale_fill_manual(values = c("Reference" = "grey60",
                                 "Whole mines" = "firebrick",
                                 "Class held out" = "steelblue"), name = NULL) +
    labs(x = NULL, y = "Log10RMSE (held-out data)", title = title) +
    theme_minimal() +
    theme(legend.position = "bottom")
}

# Each figure is written as PNG (300 dpi) and as vector PDF.
save_figure <- function(plot, name, width, height) {
  png(out_file(paste0(name, ".png")), width = width, height = height,
      units = "mm", pointsize = 12, res = 300, bg = "white")
  print(plot)
  dev.off()
  pdf(out_file(paste0(name, ".pdf")), width = width / 25.4,
      height = height / 25.4, bg = "white")
  print(plot)
  dev.off()
  invisible(NULL)
}

# "Raw water" is called "new water" in the manuscript and its supplement.
save_figure((plot_holdout(rw_audit$summary, "New water") |
               plot_holdout(tw_audit$summary, "Total water")) +
              plot_layout(guides = "collect") &
              theme(legend.position = "bottom"),
            "holdout", width = 240, height = 165)

################################################################################
####
####  B. PREDICTOR ABLATION  (raw water)
####
################################################################################
# Does the gain over an ore-grade-based approach come from the additional
# predictors or from the more flexible algorithm? Every predictor set is
# fitted with a linear model (lm, log-log) and with the random forest, on the
# SAME folds, for random mine-years and for whole mines.
message("\n=== B. Predictor ablation (raw water) ===")

predictor_sets <- list(
  "1 Production + ore grade" =
    c("production", "ore_grade"),
  "2 + process route, mine type, ore body, by-product" =
    c("production", "ore_grade", "process_route", "mine_type",
      "ore_body_group", "byproduct_production"),
  "3 + climate (precipitation, AET) = full set" = rw_predictors
)

abl_ids   <- select(rw_all, id, id_mine)
abl_folds <- list(
  "Random mine-years" = folds_random(rw_all$process_route),
  "Whole mines"       = folds_by_mine(rw_all$id_mine)
)

# Baseline 0: a single average intensity coefficient (production-weighted mean
# of the training folds) multiplied by production -- the approach of studies
# relying on uniform water-use coefficients.
uniform_coefficient <- function(df_all, folds) {
  bind_rows(lapply(names(folds), function(f) {
    te <- folds[[f]]
    k  <- sum(df_all$target[-te]) / sum(df_all$production[-te])
    tibble(row = te, fold = f,
           obs_log  = log10(df_all$target[te]),
           pred_log = log10(k * df_all$production[te]))
  }))
}

ablation <- bind_rows(lapply(names(abl_folds), function(sch) {
  base <- uniform_coefficient(rw_all, abl_folds[[sch]]) |>
    mutate(predictors = "0 Uniform intensity coefficient", algorithm = "none")
  sets <- bind_rows(lapply(names(predictor_sets), function(ps) {
    df  <- select(rw_all, target, all_of(predictor_sets[[ps]]))
    rec <- make_recipe(df, interact = "production")
    bind_rows(lapply(c("lm", "rf"), function(alg) {
      message(sprintf("  %s | %s | %s", sch, ps, alg))
      run_folds(df, abl_folds[[sch]], rec, NULL, alg) |>
        mutate(predictors = ps, algorithm = alg)
    }))
  }))
  bind_rows(base, sets) |> mutate(scheme = sch)
}))

ablation_summary <- ablation |>
  group_by(scheme, predictors, algorithm) |>
  group_modify(~ {
    fold_rmse <- .x |>
      group_by(fold) |>
      summarise(r = sqrt(mean((obs_log - pred_log)^2)), .groups = "drop")
    bind_cols(holdout_metrics(.x$obs_log, .x$pred_log),
              tibble(Log10RMSE_fold_sd = sd(fold_rmse$r)))
  }) |>
  ungroup() |>
  arrange(scheme, predictors, algorithm)

write_csv(ablation_summary, out_file("predictor_ablation.csv"))
message("Predictor ablation:")
print(as.data.frame(ablation_summary |>
        mutate(across(where(is.numeric), ~ round(.x, 3)))), row.names = FALSE)

################################################################################
####
####  C. PARTIAL DEPENDENCE OF THE FINAL RAW WATER MODEL
####
################################################################################
# For each predictor, every training mine-year is set to a common value, the
# FINAL model (unchanged) predicts, and predictions are averaged. This shows
# the direction and magnitude of each effect with all other predictors held at
# their observed values.
message("\n=== C. Partial dependence (final raw water model) ===")

rw_train_raw <- select(rw_all, target, all_of(rw_predictors))

predict_final <- function(final_obj, df) {
  baked <- bake(final_obj$recipe, new_data = df)
  as.numeric(predict(final_obj$model,
                     newdata = as.data.frame(baked[, final_obj$features,
                                                   drop = FALSE])))
}

pd_numeric <- function(var, n_grid = 25L) {
  rng  <- quantile(rw_train_raw[[var]], c(0.05, 0.95))
  grid <- 10^seq(log10(max(rng[1], 1e-3)), log10(rng[2]), length.out = n_grid)
  bind_rows(lapply(grid, function(v) {
    d <- rw_train_raw
    d[[var]] <- v
    tibble(variable = var, type = "numeric", value = v, level = NA_character_,
           pred_log10 = mean(predict_final(rw_final, d)))
  }))
}
pd_factor <- function(var) {
  bind_rows(lapply(levels(droplevels(rw_train_raw[[var]])), function(l) {
    d <- rw_train_raw
    d[[var]] <- factor(l, levels = levels(rw_train_raw[[var]]))
    tibble(variable = var, type = "factor", value = NA_real_, level = l,
           pred_log10 = mean(predict_final(rw_final, d)))
  }))
}

num_vars <- c("production", "ore_grade", "annual_ppt_mm", "annual_aet_mm")
cat_vars <- c("process_route", "ore_body_group", "mine_type",
              "byproduct_production")
pd <- bind_rows(lapply(num_vars, pd_numeric), lapply(cat_vars, pd_factor)) |>
  mutate(pred_ML = 10^pred_log10)

# Model data prepared before the label fix of 11 June 2026 (commit 8e2f53a in
# 00-prepare-data.R) code byproduct_production the wrong way round: "yes"
# marks the copper-only sites. The models do not depend on how the two levels
# are named, so only the level names written to the outputs below are swapped,
# such that "yes" means that the site has by-products.
byproduct_label_inverted <- basename(normalizePath(model_data_dir)) < "20260611"
if (byproduct_label_inverted) {
  message("By-product levels relabelled for output (model data predates the label fix).")
  pd <- pd |>
    mutate(level = ifelse(variable == "byproduct_production",
                          c(yes = "no", no = "yes")[level], level)) |>
    arrange(match(variable, c(num_vars, cat_vars)), value, level)
}
write_csv(pd, out_file("rw_partial_dependence.csv"))

# Elasticity = slope of log10(predicted water) on log10(predictor) over the
# 5th-95th percentile range; range_factor = max/min of the averaged prediction.
pd_effects <- bind_rows(
  pd |>
    filter(type == "numeric") |>
    group_by(variable) |>
    summarise(elasticity   = coef(lm(pred_log10 ~ log10(value)))[2],
              range_factor = 10^(max(pred_log10) - min(pred_log10)),
              detail = sprintf("%.3g to %.3g", min(value), max(value)),
              .groups = "drop"),
  pd |>
    filter(type == "factor") |>
    group_by(variable) |>
    summarise(elasticity   = NA_real_,
              range_factor = 10^(max(pred_log10) - min(pred_log10)),
              detail = paste(sprintf("%s: %.0f ML", level, pred_ML),
                             collapse = "; "),
              .groups = "drop")
)
write_csv(pd_effects, out_file("rw_partial_dependence_effects.csv"))
message("Partial dependence effects:")
print(as.data.frame(pd_effects |> mutate(across(where(is.numeric), ~ round(.x, 3)))),
      row.names = FALSE)

pd_labels <- c(production = "Production (t Cu)", ore_grade = "Ore grade (%)",
               annual_ppt_mm = "Precipitation (mm/yr)",
               annual_aet_mm = "Actual ET (mm/yr)",
               process_route = "Process route", ore_body_group = "Ore body group",
               mine_type = "Mine type", byproduct_production = "By-product")
p_num <- pd |>
  filter(type == "numeric") |>
  mutate(variable = factor(pd_labels[variable], levels = pd_labels[num_vars])) |>
  ggplot(aes(x = value, y = pred_ML * 1e-3)) +
  geom_line(linewidth = 0.8) +
  scale_x_log10() + scale_y_log10() +
  facet_wrap(~ variable, scales = "free_x", nrow = 1) +
  labs(x = NULL, y = expression("Predicted new water (Million " * m^3 * ")")) +
  theme_minimal()
p_cat <- pd |>
  filter(type == "factor") |>
  mutate(variable = factor(pd_labels[variable], levels = pd_labels[cat_vars])) |>
  ggplot(aes(x = level, y = pred_ML * 1e-3)) +
  geom_col(fill = "grey40") +
  facet_wrap(~ variable, scales = "free_x", nrow = 1) +
  labs(x = NULL, y = expression("Predicted new water (Million " * m^3 * ")")) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))

save_figure(p_num / p_cat, "rw_partial_dependence", width = 240, height = 150)

################################################################################
####
####  D. COVERAGE OF THE PREDICTION DOMAIN BY THE TRAINING DATA
####
################################################################################
message("\n=== D. Training coverage of the prediction domain ===")

fp <- final_preds |>
  mutate(reported = !is.na(raw_water),
         combo = paste(process_route, ore_body_group, mine_type, sep = " | "))

train_combo <- fp |>
  filter(reported, !is.na(rw_pred)) |>
  group_by(combo) |>
  summarise(train_mine_years = n(), train_mines = n_distinct(id_mine),
            .groups = "drop")
coverage <- fp |>
  filter(!reported, !is.na(rw_pred)) |>
  group_by(combo) |>
  summarise(pred_mine_years = n(), pred_mines = n_distinct(id_mine),
            pred_new_water_ML = sum(rw_pred), .groups = "drop") |>
  full_join(train_combo, by = "combo") |>
  mutate(across(where(is.numeric), ~ replace_na(.x, 0)),
         share_of_predicted_water = pred_new_water_ML / sum(pred_new_water_ML)) |>
  arrange(desc(share_of_predicted_water))
write_csv(coverage, out_file("training_coverage.csv"))

rng_out <- function(v) {
  tr <- fp[[v]][fp$reported & !is.na(fp$rw_pred)]
  pr <- fp[!fp$reported & !is.na(fp$rw_pred), ]
  out <- pr[[v]] < min(tr, na.rm = TRUE) | pr[[v]] > max(tr, na.rm = TRUE)
  sum(pr$rw_pred[out], na.rm = TRUE) / sum(pr$rw_pred)
}
coverage_summary <- tibble(
  metric = c("Share of predicted new water in class combinations absent from training",
             "Share of predicted new water in class combinations with < 3 training mines",
             "Share of predicted new water outside the training range of production",
             "Share of predicted new water outside the training range of ore grade",
             "Share of predicted new water outside the training range of precipitation"),
  value = c(sum(coverage$share_of_predicted_water[coverage$train_mines == 0]),
            sum(coverage$share_of_predicted_water[coverage$train_mines < 3]),
            rng_out("production"), rng_out("ore_grade"), rng_out("annual_ppt_mm"))
)
write_csv(coverage_summary, out_file("training_coverage_summary.csv"))
print(as.data.frame(coverage_summary |> mutate(value = round(value, 3))),
      row.names = FALSE)

################################################################################
####
####  E. ROBUSTNESS OF THE GLOBAL LEVEL
####
################################################################################
message("\n=== E. Robustness of the global level ===")

# Literature benchmark (Tost et al., 2018): average new water intensity of
# 69.2 l/kg Cu, reference year 2016.
lit_intensity_l_kg <- 69.2

# raw_water / rw_filled are in ML, production in t:  ML/t * 1000 = l/kg.
# Intensities are computed over mine-years with a production record, which is
# the definition behind the intensities quoted in the manuscript; water totals
# (new_water_all_GL) include every mine-year, as in the manuscript tables.
# E1. Reported share and reported-only intensity, by year.
level_by_year <- fp |>
  group_by(year) |>
  summarise(
    n_sites               = n_distinct(id_mine[!is.na(rw_filled)]),
    n_sites_reported      = n_distinct(id_mine[reported]),
    new_water_all_GL      = sum(rw_filled, na.rm = TRUE) * 1e-3,
    new_water_GL          = sum(rw_filled[!is.na(production)], na.rm = TRUE) * 1e-3,
    new_water_reported_GL = sum(raw_water[!is.na(production)], na.rm = TRUE) * 1e-3,
    production_kt          = sum(production, na.rm = TRUE) * 1e-3,
    production_reported_kt = sum(production[reported], na.rm = TRUE) * 1e-3,
    .groups = "drop"
  ) |>
  mutate(
    share_water_reported      = new_water_reported_GL / new_water_GL,
    share_production_reported = production_reported_kt / production_kt,
    intensity_all_l_kg        = new_water_GL / production_kt * 1000,
    intensity_reported_l_kg   = new_water_reported_GL / production_reported_kt * 1000,
    ratio_reported_to_lit     = intensity_reported_l_kg / lit_intensity_l_kg,
    intensity_unreported_model_l_kg =
      (new_water_GL - new_water_reported_GL) /
      (production_kt - production_reported_kt) * 1000,
    # Scenario 1: every unreported tonne is assigned the literature coefficient
    intensity_if_unreported_at_lit_l_kg =
      (new_water_reported_GL +
         lit_intensity_l_kg * (production_kt - production_reported_kt) * 1e-3) /
      production_kt * 1000,
    ratio_to_lit_if_unreported_at_lit =
      intensity_if_unreported_at_lit_l_kg / lit_intensity_l_kg,
    # Scenario 2: intensity the unreported sites would need for the global
    # average to equal the literature coefficient
    unreported_intensity_needed_for_lit_l_kg =
      (lit_intensity_l_kg * production_kt * 1e-3 - new_water_reported_GL) /
      (production_kt - production_reported_kt) * 1000
  )
write_csv(level_by_year, out_file("level_reported_share.csv"))
print(as.data.frame(level_by_year |> mutate(across(where(is.numeric), ~ round(.x, 3)))),
      row.names = FALSE)

# E2. Concentration: how many of the largest users are reported?
concentration <- bind_rows(lapply(sort(unique(fp$year)), function(y) {
  d <- fp |>
    filter(year == y, !is.na(rw_filled)) |>
    arrange(desc(rw_filled)) |>
    mutate(cum_share = cumsum(rw_filled) / sum(rw_filled))
  bind_rows(lapply(c(0.25, 0.50, 0.80), function(q) {
    k <- sum(d$cum_share < q) + 1L
    tibble(year = y, share_of_new_water = q, n_sites_total = nrow(d),
           n_largest_sites = k,
           n_reported = sum(d$reported[seq_len(k)]),
           share_reported_volume = sum(d$rw_filled[seq_len(k)][d$reported[seq_len(k)]]) /
             sum(d$rw_filled[seq_len(k)]))
  }))
}))
write_csv(concentration, out_file("level_concentration.csv"))
print(as.data.frame(concentration |> mutate(across(where(is.numeric), ~ round(.x, 3)))),
      row.names = FALSE)

# E3. Global total under a much simpler specification: a log-linear model
#     with production and ore grade only, fitted to the same training data.
#     Used solely as a sensitivity check on the level of the estimates; the
#     published estimates are not replaced.
pred_data <- read_csv2(file.path(model_data_dir, "ts_pred_data.csv"),
                       show_col_types = FALSE) |>
  select(id, production_model = production, ore_grade_model = ore_grade)
lm_simple <- lm(log10(target) ~ log10(production) + log10(ore_grade), data = rw_all)
alt <- fp |>
  select(id, year, raw_water, rw_pred, rw_filled, production) |>
  left_join(pred_data, by = "id") |>
  mutate(lm_pred   = 10^predict(lm_simple, newdata = data.frame(
                        production = production_model, ore_grade = ore_grade_model)),
         lm_filled = ifelse(is.na(raw_water), lm_pred, raw_water))
alt_by_period <- function(d, period) {
  tibble(period = as.character(period),
         new_water_published_GL = sum(d$rw_filled, na.rm = TRUE) * 1e-3,
         new_water_simple_model_GL = sum(d$lm_filled, na.rm = TRUE) * 1e-3,
         intensity_published_l_kg =
           sum(d$rw_filled[!is.na(d$production)], na.rm = TRUE) /
           sum(d$production, na.rm = TRUE) * 1000,
         intensity_simple_model_l_kg =
           sum(d$lm_filled[!is.na(d$production)], na.rm = TRUE) /
           sum(d$production, na.rm = TRUE) * 1000)
}
alt_spec <- bind_rows(
  bind_rows(lapply(split(alt, alt$year), function(d) alt_by_period(d, d$year[1]))),
  alt_by_period(alt, "2015-2019")) |>
  mutate(ratio_simple_to_published = new_water_simple_model_GL / new_water_published_GL,
         ratio_simple_to_lit = intensity_simple_model_l_kg / lit_intensity_l_kg)
write_csv(alt_spec, out_file("level_alternative_specification.csv"))
message(sprintf("Simple model: log10(water) = %.3f + %.3f log10(production) %+.3f log10(ore grade)",
                coef(lm_simple)[1], coef(lm_simple)[2], coef(lm_simple)[3]))
print(as.data.frame(alt_spec |> mutate(across(where(is.numeric), ~ round(.x, 3)))),
      row.names = FALSE)

# E4. Hold-out accuracy for the largest water users. The global total is
#     dominated by a small number of sites, so the average error over all
#     mine-years says little about them. Reporting mines are ranked (i) by
#     their mean reported new water and (ii) by their mean production, and the
#     hold-out predictions of section A are summarised separately for the
#     largest mines that together hold half of the reported volume (or of the
#     production of reporting mines) and for all other mines.
#     Note: ranking by the reported value selects on the outcome, so some
#     under-prediction of that group is expected from any imperfect model
#     (regression to the mean); ranking by production does not have this
#     property because production is a predictor.
largest_half <- function(v) {
  o  <- order(v, decreasing = TRUE)
  cs <- cumsum(v[o]) / sum(v)
  g  <- rep("All other reporting mines", length(v))
  g[o[seq_len(sum(cs < 0.5) + 1L)]] <- "Largest mines (half of the volume)"
  g
}
mine_size <- rw_all |>
  group_by(id_mine) |>
  summarise(mean_new_water_ML = mean(target),
            mean_production_t = mean(production), .groups = "drop") |>
  mutate(by_new_water  = largest_half(mean_new_water_ML),
         by_production = largest_half(mean_production_t))

largest_user_holdout <- rw_audit$preds |>
  filter(scheme %in% c("Random mine-years (reference)", "Whole mines")) |>
  left_join(mine_size, by = "id_mine") |>
  pivot_longer(c(by_new_water, by_production),
               names_to = "ranked_by", values_to = "group") |>
  mutate(ranked_by = recode(ranked_by,
                            by_new_water  = "Reported new water",
                            by_production = "Production")) |>
  group_by(scheme, ranked_by, group) |>
  group_modify(~ bind_cols(
    tibble(n_mines = n_distinct(.x$id_mine), n_mine_years = n_distinct(.x$id),
           share_reported_new_water =
             sum(10^distinct(.x, id, obs_log)$obs_log) / sum(rw_all$target),
           share_within_factor_2 = mean(abs(.x$obs_log - .x$pred_log) < log10(2)),
           share_within_factor_3 = mean(abs(.x$obs_log - .x$pred_log) < log10(3))),
    holdout_metrics(.x$obs_log, .x$pred_log))) |>
  ungroup() |>
  arrange(desc(scheme), desc(ranked_by), desc(group))
write_csv(largest_user_holdout, out_file("level_largest_users_holdout.csv"))
message("Hold-out accuracy for the largest reporting mines:")
print(as.data.frame(largest_user_holdout |>
        mutate(across(where(is.numeric), ~ round(.x, 3)))), row.names = FALSE)

################################################################################
####
####  F. ROBUSTNESS OF SITE-LEVEL TRENDS AND THE QUADRANT ANALYSIS
####
################################################################################
# Same site set and definitions as 03-water-use-analysis.R (sites with a
# Bayesian slope and a freshwater-availability trend; production = cumulative
# 2015-2019). Adds the posterior probability of the trend direction.
message("\n=== F. Robustness of site-level trends ===")

sites_all <- final_preds |>
  filter(!is.na(rw_median_slope), !is.na(freshwater_availability)) |>
  group_by(id_mine) |>
  summarise(slope    = unique(rw_median_slope),
            ci_lower = unique(rw_ci_lower),
            ci_upper = unique(rw_ci_upper),
            p_inc    = unique(rw_prob_gt0),
            fw_trend = unique(freshwater_availability),
            production = sum(production, na.rm = TRUE),
            ever_reported = any(!is.na(raw_water)),
            active_last_year = max(year) == max(final_preds$year),
            .groups = "drop") |>
  mutate(declining_fw = fw_trend < 0,
         q4           = slope > 0 & declining_fw,
         p_direction  = pmax(p_inc, 1 - p_inc),
         likelihood   = cut(p_inc, c(-Inf, 0.10, 0.33, 0.66, 0.90, Inf),
                            labels = c("very likely decreasing (P<0.10)",
                                       "likely decreasing (0.10-0.33)",
                                       "about as likely as not (0.33-0.66)",
                                       "likely increasing (0.66-0.90)",
                                       "very likely increasing (P>0.90)")))

# Two site sets: every site with a slope (as in 03-water-use-analysis.R) and
# the sites with a record in the last year (the set shown in the quadrant
# figure of the manuscript).
site_sets <- list("All sites with a trend estimate" = sites_all,
                  "Sites active in the last year" = filter(sites_all, active_last_year))

trend_metrics <- function(sites) {
  P <- sum(sites$production)
  tibble(
    metric = c(
      "Sites with slope and freshwater trend",
      "Sites whose 95% credible interval excludes zero",
      "Median probability of the more likely direction",
      "Production share: sites with declining freshwater availability",
      "Sites with declining freshwater availability",
      "Production share: Q4 by sign of the median slope",
      "Sites in Q4 by sign of the median slope",
      "Production share: Q4 weighted by P(slope > 0)",
      "Production-weighted mean P(slope > 0) at sites with declining freshwater availability",
      "Production share: Q4 and likely increasing (P > 0.66)",
      "Sites: Q4 and likely increasing (P > 0.66)",
      "Production share: Q4 and very likely increasing (P > 0.90)",
      "Sites: Q4 and very likely increasing (P > 0.90)",
      "Production share: sites that never reported new water"),
    value = with(sites, c(
      nrow(sites),
      sum(ci_lower > 0 | ci_upper < 0),
      median(p_direction),
      sum(production[declining_fw]) / P,
      sum(declining_fw),
      sum(production[q4]) / P,
      sum(q4),
      sum(production * p_inc * declining_fw) / P,
      sum((production * p_inc)[declining_fw]) / sum(production[declining_fw]),
      sum(production[q4 & p_inc > 0.66]) / P,
      sum(q4 & p_inc > 0.66),
      sum(production[q4 & p_inc > 0.90]) / P,
      sum(q4 & p_inc > 0.90),
      sum(production[!ever_reported]) / P))
  )
}
trend_summary <- bind_rows(lapply(names(site_sets), function(n)
  mutate(trend_metrics(site_sets[[n]]), site_set = n, .before = 1)))
write_csv(trend_summary, out_file("trend_robustness.csv"))
print(as.data.frame(trend_summary |>
        pivot_wider(names_from = site_set, values_from = value) |>
        mutate(across(where(is.numeric), ~ round(.x, 3)))), row.names = FALSE)

trend_likelihood <- bind_rows(lapply(names(site_sets), function(n) {
  site_sets[[n]] |>
    mutate(P = sum(production)) |>
    group_by(site_set = n, declining_freshwater = declining_fw, likelihood) |>
    summarise(n_sites = n(), production_share = sum(production) / first(P),
              .groups = "drop")
}))
write_csv(trend_likelihood, out_file("trend_likelihood_classes.csv"))
print(as.data.frame(trend_likelihood |> mutate(production_share = round(production_share, 3))),
      row.names = FALSE)

################################################################################
####
####  G. REPORTING COVERAGE OVER TIME AND THE AGGREGATE SERIES
####
################################################################################
# The published series uses reported values where available and model
# estimates otherwise, and the number of reporting sites grows over time.
# This table compares that series with (i) a model-only series, (ii) a
# consistent-source series (reported values for sites that reported in every
# year, model estimates in every year for all other sites) and (iii) the
# balanced panel of sites that reported in every year.
message("\n=== G. Reporting coverage and the aggregate series ===")

n_years <- n_distinct(fp$year)
panel_ids <- fp |>
  group_by(id_mine) |>
  summarise(n_rep = sum(reported), .groups = "drop") |>
  filter(n_rep == n_years) |>
  pull(id_mine)

series <- fp |>
  group_by(year) |>
  summarise(
    n_sites_reported      = sum(reported),
    production_kt         = sum(production, na.rm = TRUE) * 1e-3,
    new_water_GL          = sum(rw_filled, na.rm = TRUE) * 1e-3,
    new_water_model_only_GL = sum(rw_pred, na.rm = TRUE) * 1e-3,
    new_water_consistent_source_GL =
      sum(ifelse(id_mine %in% panel_ids, raw_water, rw_pred), na.rm = TRUE) * 1e-3,
    panel_sites           = length(panel_ids),
    panel_production_kt   = sum(production[id_mine %in% panel_ids], na.rm = TRUE) * 1e-3,
    panel_new_water_GL    = sum(raw_water[id_mine %in% panel_ids], na.rm = TRUE) * 1e-3,
    .groups = "drop"
  ) |>
  mutate(across(c(production_kt, new_water_GL, new_water_model_only_GL,
                  new_water_consistent_source_GL,
                  panel_production_kt, panel_new_water_GL),
                ~ .x / first(.x) * 100, .names = "{.col}_index"))
write_csv(series, out_file("series_reporting_coverage.csv"))
print(as.data.frame(series |> mutate(across(where(is.numeric), ~ round(.x, 1)))),
      row.names = FALSE)

message("\nDone. Additional validation outputs (val_*) saved to: ", results_dir)
