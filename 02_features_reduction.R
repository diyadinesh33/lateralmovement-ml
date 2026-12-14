library(data.table)
library(caret)
library(ggplot2)

set.seed(42)

# 1. Load clean data from Step 1
auth <- readRDS("outputs/clean_auth.rds")
setorder(auth, time)  # Strictly chronological order

cat("Computing behavioral features on", nrow(auth), "human events...\n")

# 2. Engineer behavioral features (all vectorized in data.table for speed)
auth[, `:=`(
  is_remote            = as.integer(src_comp != dst_comp),
  is_failed            = as.integer(status == "Fail"),
  is_user_diff         = as.integer(src_user != dst_user),
  is_missing_auth      = as.integer(is.na(auth_type)),
  is_missing_logon     = as.integer(is.na(logon_type)),
  is_network_logon     = as.integer(logon_type == "Network" & !is.na(logon_type)),
  is_interactive_logon = as.integer(logon_type == "Interactive" & !is.na(logon_type)),
  is_batch_or_service  = as.integer(logon_type %in% c("Batch", "Service") & !is.na(logon_type)),
  is_logon_orient      = as.integer(auth_orientation == "LogOn"),
  hour_bin             = floor(time / 3600),
  hour_of_day          = floor(time / 3600) %% 24,
  is_new_user_dst      = as.integer(rowid(src_user, dst_comp) == 1L),
  is_new_src_dst_edge  = as.integer(rowid(src_user, src_comp, dst_comp) == 1L)
)]

# User historical counters (strictly past events before current row)
auth[, user_cum_logins := seq_len(.N) - 1L, by = src_user]
auth[, user_cum_fails  := cumsum(is_failed) - is_failed, by = src_user]
auth[, user_fail_rate  := user_cum_fails / pmax(1, user_cum_logins)]

# Time gap since this user's previous login
auth[, time_since_prev := time - shift(time, fill = time[1]), by = src_user]

# Burst & Fan-out features (activity within the same hour)
auth[, user_hour_logins      := .N, by = .(src_user, hour_bin)]
auth[, user_hour_unique_dst  := uniqueN(dst_comp), by = .(src_user, hour_bin)]
auth[, dst_hour_unique_users := uniqueN(src_user), by = .(dst_comp, hour_bin)]

# Define our 19 engineered feature columns
feature_cols <- c(
  "is_remote", "is_failed", "is_user_diff",
  "is_missing_auth", "is_missing_logon",
  "is_network_logon", "is_interactive_logon", "is_batch_or_service",
  "is_logon_orient", "hour_of_day",
  "is_new_user_dst", "is_new_src_dst_edge",
  "user_cum_logins", "user_cum_fails", "user_fail_rate",
  "time_since_prev", "user_hour_logins",
  "user_hour_unique_dst", "dst_hour_unique_users"
)

# 3. Create RAM-safe chronological modeling dataset
# Keep 100% of attacks (25) + 200,000 sampled normal events (keeps ~8000:1 realistic imbalance)
attacks <- auth[is_lateral == 1L]
normals <- auth[is_lateral == 0L][sample(.N, min(.N, 200000))]
df <- rbindlist(list(attacks, normals))
setorder(df, time)

# Free full 8.89M table from RAM
rm(auth, attacks, normals); gc()

cat("Modeling dataset ready:", nrow(df), "rows | Attacks:", sum(df$is_lateral), "\n")
cat("Starting feature count:", length(feature_cols), "\n")

# 4. Feature Reduction (Syllabus Focus)
X_all <- as.data.frame(df[, ..feature_cols])

# Step A: Remove Near-Zero Variance features
nzv_idx <- nearZeroVar(X_all)
if (length(nzv_idx) > 0) {
  cat("Removed Near-Zero Variance features:", paste(names(X_all)[nzv_idx], collapse = ", "), "\n")
  X_nzv <- X_all[, -nzv_idx, drop = FALSE]
} else {
  cat("No Near-Zero Variance features found.\n")
  X_nzv <- X_all
}

# Step B: Remove highly correlated (redundant) features (|r| > 0.85)
cor_mat <- cor(X_nzv, use = "pairwise.complete.obs")
high_cor <- findCorrelation(cor_mat, cutoff = 0.85)
if (length(high_cor) > 0) {
  cat("Removed redundant correlated features:", paste(names(X_nzv)[high_cor], collapse = ", "), "\n")
  reduced_cols <- names(X_nzv)[-high_cor]
} else {
  cat("No features exceeded 0.85 correlation.\n")
  reduced_cols <- names(X_nzv)
}
cat("Correlation-pruned feature count:", length(reduced_cols), "\n")

# Save Correlation Heatmap for report
cor_melt <- as.data.frame(as.table(cor_mat))
p_cor <- ggplot(cor_melt, aes(Var1, Var2, fill = Freq)) +
  geom_tile() +
  scale_fill_gradient2(low = "#2C7BB6", mid = "white", high = "#D7191C", midpoint = 0) +
  labs(title = "Behavioral Feature Correlation Matrix", x = "", y = "", fill = "Corr") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size = 8),
        axis.text.y = element_text(size = 8))
ggsave("outputs/04_correlation_matrix.png", p_cor, width = 8, height = 7, dpi = 300)

# Step C: PCA Feature Reduction (keep components explaining >= 90% variance)
pca_fit <- prcomp(X_nzv, center = TRUE, scale. = TRUE)
var_exp <- (pca_fit$sdev^2) / sum(pca_fit$sdev^2)
cum_var <- cumsum(var_exp)
n_pca   <- which(cum_var >= 0.90)[1]
cat("PCA components needed for 90% variance:", n_pca, "out of", ncol(X_nzv), "\n")

# Save PCA Scree Plot for report
pca_df <- data.frame(PC = seq_along(var_exp), Variance = var_exp * 100, Cumulative = cum_var * 100)
p_pca <- ggplot(pca_df, aes(x = PC, y = Cumulative)) +
  geom_line(color = "#2C7BB6", linewidth = 1) +
  geom_point(color = "#D7191C", size = 2) +
  geom_hline(yintercept = 90, linetype = "dashed", color = "gray40") +
  labs(title = "PCA Cumulative Variance Explained (Feature Reduction)",
       x = "Number of Principal Components", y = "Cumulative Variance (%)") +
  theme_minimal()
ggsave("outputs/05_pca_scree.png", p_pca, width = 7, height = 4.5, dpi = 300)

# 5. Save all feature versions for Step 3 (Model Selection)
saveRDS(
  list(
    df = df,
    all_cols = feature_cols,
    reduced_cols = reduced_cols,
    pca_scores = as.data.frame(pca_fit$x[, 1:n_pca, drop = FALSE])
  ),
  "outputs/model_data.rds"
)
cat("Step 2 complete! Saved outputs/model_data.rds and 2 charts.\n")