library(data.table)
library(ranger)
library(xgboost)
library(PRROC)
library(ggplot2)

set.seed(42)

# 1. Load Step 2 outputs
mdata <- readRDS("outputs/model_data.rds")
df           <- mdata$df
all_cols     <- mdata$all_cols
reduced_cols <- mdata$reduced_cols
pca_df       <- mdata$pca_scores

# 2. Strict Chronological Train/Test Split (70% of attack timeline for Train, 30% future for Test)
split_time <- as.numeric(quantile(df[is_lateral == 1L]$time, 0.70))
train_idx  <- which(df$time <= split_time)
test_idx   <- which(df$time >  split_time)

y_train <- df$is_lateral[train_idx]
y_test  <- df$is_lateral[test_idx]

cat("Train rows:", length(train_idx), "| Train attacks:", sum(y_train), "\n")
cat("Test rows: ", length(test_idx),  "| Test attacks: ", sum(y_test),  "\n")

# Class imbalance weight for training
pos_weight <- sum(y_train == 0) / max(1, sum(y_train == 1))

# Helper function to evaluate predictions cleanly
eval_preds <- function(probs, y_true, model_name) {
  pr  <- pr.curve(scores.class0 = probs[y_true == 1], scores.class1 = probs[y_true == 0], curve = TRUE)
  roc <- roc.curve(scores.class0 = probs[y_true == 1], scores.class1 = probs[y_true == 0], curve = FALSE)
  
  ord <- order(probs, decreasing = TRUE)
  rec_top50  <- sum(y_true[ord[1:min(50, length(y_true))]])  / sum(y_true)
  rec_top100 <- sum(y_true[ord[1:min(100, length(y_true))]]) / sum(y_true)
  
  # Best F1 threshold
  pr_mat <- pr$curve  # cols: Recall, Precision, Threshold
  f1_vec <- 2 * pr_mat[, 1] * pr_mat[, 2] / pmax(1e-9, pr_mat[, 1] + pr_mat[, 2])
  best_i <- which.max(f1_vec)
  
  list(
    summary = data.frame(
      Model = model_name,
      PR_AUC = round(pr$auc.integral, 4),
      ROC_AUC = round(roc$auc, 4),
      Best_F1 = round(f1_vec[best_i], 4),
      Precision_at_BestF1 = round(pr_mat[best_i, 2], 4),
      Recall_at_BestF1 = round(pr_mat[best_i, 1], 4),
      Recall_Top50 = round(rec_top50, 4),
      Recall_Top100 = round(rec_top100, 4)
    ),
    curve = data.frame(Recall = pr_mat[, 1], Precision = pr_mat[, 2], Model = model_name)
  )
}

# ==============================================================================
# PART A: FEATURE REDUCTION COMPARISON (Benchmark Model: Random Forest)
# ==============================================================================
cat("\n--- Running Feature Reduction Comparison ---\n")
feature_sets <- list(
  "Full Features (19)"       = as.data.frame(df[, ..all_cols]),
  "Pruned Features (10)"     = as.data.frame(df[, ..reduced_cols]),
  "PCA Components (8)"       = pca_df
)

fr_results <- list()
for (nm in names(feature_sets)) {
  X_sub <- feature_sets[[nm]]
  X_tr  <- X_sub[train_idx, , drop = FALSE]
  X_te  <- X_sub[test_idx,  , drop = FALSE]
  X_tr$target <- factor(y_train, levels = c(0, 1))
  
  t0 <- Sys.time()
  rf_tmp <- ranger(
    target ~ ., data = X_tr,
    num.trees = 150, probability = TRUE,
    class.weights = c("0" = 1, "1" = pos_weight),
    seed = 42
  )
  elapsed <- round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 2)
  
  probs <- predict(rf_tmp, X_te)$predictions[, "1"]
  ev <- eval_preds(probs, y_test, nm)$summary
  ev$Num_Features <- ncol(X_sub)
  ev$Train_Sec <- elapsed
  fr_results[[nm]] <- ev
}

fr_table <- do.call(rbind, fr_results)
rownames(fr_table) <- NULL
print(fr_table)
write.csv(fr_table, "outputs/feature_reduction_comparison.csv", row.names = FALSE)

# ==============================================================================
# PART B: MODEL SELECTION COMPARISON (On Pruned 10-Feature Set)
# ==============================================================================
cat("\n--- Running Model Selection Comparison ---\n")
X_tr_df <- as.data.frame(df[train_idx, ..reduced_cols])
X_te_df <- as.data.frame(df[test_idx,  ..reduced_cols])

# 1. Logistic Regression (Baseline)
glm_df <- X_tr_df
glm_df$target <- y_train
w_vec <- ifelse(y_train == 1, pos_weight, 1)
glm_mod <- suppressWarnings(glm(target ~ ., data = glm_df, family = binomial(), weights = w_vec))
glm_probs <- predict(glm_mod, newdata = X_te_df, type = "response")
res_glm <- eval_preds(glm_probs, y_test, "Logistic Regression")

# 2. Random Forest (ranger with permutation importance)
rf_df <- X_tr_df
rf_df$target <- factor(y_train, levels = c(0, 1))
rf_mod <- ranger(
  target ~ ., data = rf_df,
  num.trees = 200, probability = TRUE,
  class.weights = c("0" = 1, "1" = pos_weight),
  importance = "permutation",
  seed = 42
)
rf_probs <- predict(rf_mod, X_te_df)$predictions[, "1"]
res_rf <- eval_preds(rf_probs, y_test, "Random Forest")

# 3. XGBoost
dtrain <- xgb.DMatrix(data = as.matrix(X_tr_df), label = y_train)
dtest  <- xgb.DMatrix(data = as.matrix(X_te_df))
xgb_mod <- xgb.train(
  params = list(
    objective = "binary:logistic",
    eval_metric = "aucpr",
    max_depth = 4,
    eta = 0.1,
    scale_pos_weight = pos_weight
  ),
  data = dtrain,
  nrounds = 100,
  verbose = 0
)
xgb_probs <- predict(xgb_mod, dtest)
res_xgb <- eval_preds(xgb_probs, y_test, "XGBoost")

model_table <- rbind(res_glm$summary, res_rf$summary, res_xgb$summary)
print(model_table)
write.csv(model_table, "outputs/model_comparison.csv", row.names = FALSE)

# ==============================================================================
# PART C: REPORT CHARTS & BEHAVIORAL INSIGHTS
# ==============================================================================
# Chart 6: Precision-Recall Curves
pr_plot_df <- rbind(res_glm$curve, res_rf$curve, res_xgb$curve)
p_pr <- ggplot(pr_plot_df, aes(x = Recall, y = Precision, color = Model)) +
  geom_line(linewidth = 1) +
  labs(title = "Precision-Recall Curves on Unseen Future Logins",
       x = "Recall (Fraction of Attacks Caught)",
       y = "Precision (Fraction of Alerts That Are Real Attacks)") +
  theme_minimal()
ggsave("outputs/06_pr_curves.png", p_pr, width = 7.5, height = 5, dpi = 300)

# Chart 7: Top Behavioral Indicators (Random Forest Permutation Importance)
imp_df <- data.frame(
  Feature = names(rf_mod$variable.importance),
  Importance = as.numeric(rf_mod$variable.importance)
)
imp_df <- imp_df[order(-imp_df$Importance), ]
write.csv(imp_df, "outputs/behavioral_importance.csv", row.names = FALSE)

p_imp <- ggplot(imp_df, aes(x = reorder(Feature, Importance), y = Importance)) +
  geom_col(fill = "#2C7BB6") +
  coord_flip() +
  labs(title = "Key Behavioral Indicators of Lateral Movement (Random Forest)",
       x = "Behavioral Feature", y = "Permutation Importance") +
  theme_minimal()
ggsave("outputs/07_feature_importance.png", p_imp, width = 7.5, height = 5, dpi = 300)

# Save Test Predictions & Best Model for optional Shiny app
test_scored <- df[test_idx]
test_scored[, rf_risk := round(rf_probs, 4)]
test_scored[, xgb_risk := round(xgb_probs, 4)]
saveRDS(test_scored[order(-rf_risk)][1:min(.N, 2000)], "outputs/top_test_alerts.rds")
saveRDS(rf_mod, "outputs/best_rf_model.rds")

cat("\nStep 3 complete! Check outputs/ for CSV tables and PNG charts.\n")