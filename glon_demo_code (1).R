library(tidyverse)
library(ranger)
library(readxl)

set.seed(42)


DATA_PATH <- "meta.xlsx"               
SHEET     <- "meta"
OUT_DIR   <- "."                        

REGIONS_FINAL <- c("Asia", "North America", "Europe", "Oceania", "Africa+SA")

CORE_NUM <- c(
  "Mean annual temperature (°C)",
  "Mean annual precipitation (mm)",
  "Latitude", "Longitude",
  "Fertilizer rate kg N ha−1 year−1",
  "Soil pH", "SOC (%)"
)
CORE_CAT <- c(
  "Fertilizer type", "Soil texture",
  "Köppen-Geiger climate classification",
  "Water regime", "Crop type"
)

EXTRA_NUM <- c("Annual crop yield (fresh weight Mg ha−1 year−1)")
EXTRA_CAT <- c("Nitrification inhibitor", "Tillage", "Cover crop", "Biochar",
               "Fertigation", "Irrigation type")
AVAIL_THRESH <- 0.30  

K_SHRINK  <- 50
N_TREES   <- 500
MIN_NODE  <- 2
N_FOLDS   <- 5
TARGET    <- "Annual cumulative N2O-N (kg ha−1 year−1)"


build_features <- function(df_sub, num_cols, cat_cols,
                            ref_df = NULL, target_cols = NULL) {
  if (is.null(ref_df)) ref_df <- df_sub

  X_num <- df_sub[, num_cols, drop = FALSE]
  for (col in num_cols) {
    x  <- suppressWarnings(as.numeric(X_num[[col]]))
    med <- suppressWarnings(median(as.numeric(ref_df[[col]]), na.rm = TRUE))
    if (is.na(med)) med <- 0
    x[is.na(x)] <- med
    X_num[[col]] <- x
  }


  if (length(cat_cols) > 0) {
    dummy_blocks <- list()
    for (col in cat_cols) {
      v <- as.character(df_sub[[col]])
      v[is.na(v) | v == "NA"] <- "Unknown"
      ref_v <- as.character(ref_df[[col]])
      ref_v[is.na(ref_v) | ref_v == "NA"] <- "Unknown"
      levs <- unique(ref_v)
      extra <- setdiff(unique(v), levs)
      if (length(extra) > 0) levs <- c(levs, extra)
      dmat <- matrix(0, nrow = length(v), ncol = length(levs))
      colnames(dmat) <- paste0(col, levs)
      for (i in seq_along(levs)) {
        dmat[v == levs[i], i] <- 1
      }
      dummy_blocks[[col]] <- as.data.frame(dmat, check.names = FALSE)
    }
    X_cat_d <- do.call(cbind, dummy_blocks)
    X <- cbind(X_num, X_cat_d)
  } else {
    X <- X_num
  }

  colnames(X) <- make.names(colnames(X), unique = TRUE)

  if (!is.null(target_cols)) {
    target_cols <- make.names(target_cols, unique = TRUE)
    missing_in_X <- setdiff(target_cols, colnames(X))
    if (length(missing_in_X) > 0) {
      add <- matrix(0, nrow = nrow(X), ncol = length(missing_in_X))
      colnames(add) <- missing_in_X
      X <- cbind(X, as.data.frame(add))
    }
    X <- X[, target_cols, drop = FALSE]
  }
  X
}

cv_predict <- function(df_sub, y_col, num_cols, cat_cols,
                       n_splits = 5, seed = 42) {
  n <- nrow(df_sub)
  preds <- rep(NA_real_, n)
  if (n < 2) return(preds)
  k <- min(n_splits, n)
  set.seed(seed)
  fold <- sample(rep(seq_len(k), length.out = n))
  for (i in seq_len(k)) {
    te <- which(fold == i)
    tr <- which(fold != i)
    X_tr <- build_features(df_sub[tr, ], num_cols, cat_cols, ref_df = df_sub[tr, ])
    X_te <- build_features(df_sub[te, ], num_cols, cat_cols, ref_df = df_sub[tr, ],
                            target_cols = colnames(X_tr))
    train_df <- cbind(.y = df_sub[[y_col]][tr], X_tr)
    fit <- ranger(.y ~ ., data = train_df, num.trees = N_TREES,
                  min.node.size = MIN_NODE, seed = seed, importance = "none")
    preds[te] <- predict(fit, data = X_te)$predictions
  }
  preds
}
fit_full <- function(df_sub, y_col, num_cols, cat_cols, seed = 42) {
  X <- build_features(df_sub, num_cols, cat_cols, ref_df = df_sub)
  train_df <- cbind(.y = df_sub[[y_col]], X)
  fit <- ranger(.y ~ ., data = train_df, num.trees = N_TREES,
                min.node.size = MIN_NODE, seed = seed,
                importance = "impurity")
  list(model = fit, feature_cols = colnames(X), num = num_cols, cat = cat_cols)
}

score_rmse <- function(yt, yp) sqrt(mean((yt - yp)^2, na.rm = TRUE))
score_r2   <- function(yt, yp) {
  yt <- yt[!is.na(yp)]; yp <- yp[!is.na(yp)]
  1 - sum((yt - yp)^2) / sum((yt - mean(yt))^2)
}
score_mae  <- function(yt, yp) mean(abs(yt - yp), na.rm = TRUE)


df <- read_excel(DATA_PATH, sheet = SHEET)
cat(sprintf("Loaded %d rows, %d columns\n", nrow(df), ncol(df)))

df <- df |>
  filter(!is.na(.data[[TARGET]]), .data[[TARGET]] >= 0) |>
  mutate(y_log = log10(.data[[TARGET]] + 1))

df[["Köppen-Geiger climate classification"]] <-
  trimws(as.character(df[["Köppen-Geiger climate classification"]]))

df$Region <- ifelse(df$Continent %in% c("Africa", "South America"),
                     "Africa+SA", df$Continent)
df$Region <- factor(df$Region, levels = REGIONS_FINAL)

cat("\nRegion counts:\n")
print(table(df$Region))


cat("\n--- Region-specific variable sets ---\n")
region_var_sets <- vector("list", length(REGIONS_FINAL))
names(region_var_sets) <- REGIONS_FINAL
for (r in REGIONS_FINAL) {
  sub <- df[df$Region == r, ]
  extras_num <- EXTRA_NUM[sapply(EXTRA_NUM, function(v) mean(!is.na(sub[[v]])) >= AVAIL_THRESH)]
  extras_cat <- EXTRA_CAT[sapply(EXTRA_CAT, function(v) mean(!is.na(sub[[v]])) >= AVAIL_THRESH)]
  region_var_sets[[r]] <- list(
    num = c(CORE_NUM, extras_num),
    cat = c(CORE_CAT, extras_cat),
    extras_num = extras_num,
    extras_cat = extras_cat
  )
  extras_all <- c(extras_num, extras_cat)
  cat(sprintf("  %-15s n=%3d  extras: %s\n", r, nrow(sub),
              if (length(extras_all) > 0) paste(extras_all, collapse = ", ") else "none"))
}

cat("\n=== Global RF (baseline) — core variables only ===\n")
df$pred_global <- cv_predict(df, "y_log", CORE_NUM, CORE_CAT, n_splits = N_FOLDS)


cat("\n=== Local RFs (baseline) — region-specific variables ===\n")
df$pred_local <- NA_real_
local_perf <- list()
local_models <- list()

for (r in REGIONS_FINAL) {
  idx <- which(df$Region == r)
  sub <- df[idx, ]
  vs  <- region_var_sets[[r]]
  preds_local <- cv_predict(sub, "y_log", vs$num, vs$cat, n_splits = N_FOLDS)
  df$pred_local[idx] <- preds_local
  local_perf[[r]] <- list(rmse = score_rmse(sub$y_log, preds_local),
                          r2   = score_r2  (sub$y_log, preds_local),
                          mae  = score_mae (sub$y_log, preds_local))
  local_models[[r]] <- fit_full(sub, "y_log", vs$num, vs$cat)
}


df$pred_G <- df$pred_global


cat("\n=== GLoN ===\n")
cat(sprintf("Region          | n   | shrink | rho   | w_r\n"))
weights_r <- list()
df$pred_glon <- NA_real_
for (r in REGIONS_FINAL) {
  idx <- which(df$Region == r)
  n_r <- length(idx)
  shrink <- n_r / (n_r + K_SHRINK)
  rho    <- 1 / (1 + local_perf[[r]]$rmse)
  w      <- shrink * rho
  weights_r[[r]] <- w
  df$pred_glon[idx] <- w * df$pred_local[idx] + (1 - w) * df$pred_G[idx]
  cat(sprintf("  %-13s | %3d | %.3f  | %.3f | %.3f\n", r, n_r, shrink, rho, w))
}


cat("\n=== Per-region performance ===\n")
cat(sprintf("%-14s | %3s | %-7s %-7s %-7s | %-7s %-7s %-7s | %-7s %-7s %-7s\n",
            "Region", "n",
            "G_RMSE", "G_R2", "G_MAE",
            "L_RMSE", "L_R2", "L_MAE",
            "GLoN_RMSE", "GLoN_R2", "GLoN_MAE"))
results_rows <- list()
for (r in REGIONS_FINAL) {
  sub <- df[df$Region == r, ]
  g_rmse <- score_rmse(sub$y_log, sub$pred_global)
  g_r2   <- score_r2  (sub$y_log, sub$pred_global)
  g_mae  <- score_mae (sub$y_log, sub$pred_global)
  l_rmse <- score_rmse(sub$y_log, sub$pred_local)
  l_r2   <- score_r2  (sub$y_log, sub$pred_local)
  l_mae  <- score_mae (sub$y_log, sub$pred_local)
  gl_rmse <- score_rmse(sub$y_log, sub$pred_glon)
  gl_r2   <- score_r2  (sub$y_log, sub$pred_glon)
  gl_mae  <- score_mae (sub$y_log, sub$pred_glon)
  cat(sprintf("  %-12s | %3d | %.3f   %+.3f  %.3f  | %.3f   %+.3f  %.3f  | %.3f     %+.3f   %.3f\n",
              r, nrow(sub), g_rmse, g_r2, g_mae, l_rmse, l_r2, l_mae,
              gl_rmse, gl_r2, gl_mae))
  results_rows[[length(results_rows) + 1]] <- tibble(
    Region = r, n = nrow(sub),
    Global_RMSE = g_rmse, Global_R2 = g_r2, Global_MAE = g_mae,
    Local_RMSE  = l_rmse, Local_R2  = l_r2, Local_MAE  = l_mae,
    GLoN_RMSE   = gl_rmse, GLoN_R2 = gl_r2, GLoN_MAE = gl_mae,
    w_r = weights_r[[r]]
  )
}
results_per_region <- bind_rows(results_rows)

cat("\n--- Overall (all rows) ---\n")
for (nm in list(c("Global", "pred_global"), c("Local", "pred_local"),
                 c("GLoN",   "pred_glon"))) {
  yp <- df[[nm[2]]]; yt <- df$y_log
  cat(sprintf("  %-8s  RMSE=%.4f   R2=%+.3f   MAE=%.4f\n",
              nm[1], score_rmse(yt, yp), score_r2(yt, yp), score_mae(yt, yp)))
}


global_fit_full <- fit_full(df, "y_log", CORE_NUM, CORE_CAT)

aggregate_importance <- function(imp_vec, cat_cols) {
  cat_cols_clean <- make.names(cat_cols, unique = TRUE)
  agg <- setNames(rep(0, 0), character(0))
  for (col in names(imp_vec)) {
    base <- col
    for (orig in cat_cols_clean) {
      if (startsWith(col, orig) && col != orig) {
        base <- orig
        break
      }
    }
    if (!base %in% names(agg)) agg[base] <- 0
    agg[base] <- agg[base] + unname(imp_vec[col])
  }
  agg
}

restore_name <- function(cleaned, originals) {
  cleaned_orig <- make.names(originals, unique = TRUE)
  m <- match(cleaned, cleaned_orig)
  ifelse(is.na(m), cleaned, originals[m])
}

vi_list <- list()
{
  imp <- ranger::importance(global_fit_full$model)
  agg <- aggregate_importance(imp, CORE_CAT)
  names(agg) <- restore_name(names(agg), c(CORE_NUM, CORE_CAT))
  vi_list[["Global RF"]] <- agg
}
for (r in REGIONS_FINAL) {
  fit <- local_models[[r]]
  imp <- ranger::importance(fit$model)
  agg <- aggregate_importance(imp, fit$cat)
  names(agg) <- restore_name(names(agg), c(fit$num, fit$cat))
  vi_list[[r]] <- agg
}

all_vars <- unique(unlist(lapply(vi_list, names)))
vi_wide <- data.frame(Variable = all_vars, stringsAsFactors = FALSE)
for (mdl in c("Global RF", REGIONS_FINAL)) {
  vi_wide[[mdl]] <- vi_list[[mdl]][match(all_vars, names(vi_list[[mdl]]))]
}
vi_wide[is.na(vi_wide)] <- 0

## ============================================================================
## 9. SAVE OUTPUTS
## ============================================================================
write_csv(results_per_region,
          file.path(OUT_DIR, "results_per_region.csv"))

predictions_out <- df |>
  transmute(Region, y_log,
            `Annual cumulative N2O-N (kg ha−1 year−1)` = .data[[TARGET]],
            pred_global, pred_local,
            pred_glon_B = pred_glon)   
write_csv(predictions_out, file.path(OUT_DIR, "predictions.csv"))

write_csv(vi_wide, file.path(OUT_DIR, "variable_importance.csv"))

cat("\nSaved:\n")
cat("  results_per_region.csv\n")
cat("  predictions.csv\n")
cat("  variable_importance.csv\n")

cat("\nDONE.\n")
