library(data.table)
library(dplyr)
library(ggplot2)

dir.create("outputs", showWarnings = FALSE)

# 1. Load ground-truth redteam events (tiny file)
redteam <- fread(
  "data/redteam.txt.gz",
  header = FALSE,
  col.names = c("time", "src_user", "src_comp", "dst_comp")
)
cat("Total redteam events in full dataset:", nrow(redteam), "\n")

# Pick a 36-hour window around the first redteam attack
first_attack <- min(redteam$time)
win_start <- max(1, first_attack - 12 * 3600)  # 12 hours before
win_end   <- first_attack + 24 * 3600          # 24 hours after
cat("Target time window:", win_start, "to", win_end, "\n")

# 2. Stream auth.txt.gz safely in chunks 
con <- gzfile("data/auth.txt.gz", "rt")
chunks <- list()
chunk_idx <- 0
total_scanned <- 0

cat("Streaming auth.txt.gz (this takes ~1-2 minutes)...\n")
repeat {
  lines <- readLines(con, n = 500000)
  if (length(lines) == 0) break
  total_scanned <- total_scanned + length(lines)
  
  dt_chunk <- fread(
    text = paste(lines, collapse = "\n"),
    header = FALSE,
    sep = ",",
    col.names = c("time", "src_user", "dst_user", "src_comp", "dst_comp",
                  "auth_type", "logon_type", "auth_orientation", "status"),
    showProgress = FALSE
  )
  
  max_t <- max(dt_chunk$time, na.rm = TRUE)
  min_t <- min(dt_chunk$time, na.rm = TRUE)
  
  # Keep only rows inside our 36-hour window
  keep <- dt_chunk[time >= win_start & time <= win_end]
  if (nrow(keep) > 0) {
    chunk_idx <- chunk_idx + 1
    chunks[[chunk_idx]] <- keep
  }
  
  if (total_scanned %% 2000000 == 0) {
    cat("Scanned", total_scanned, "rows | Current time:", max_t, "\n")
  }
  
  # Stop reading as soon as we pass the end of our window
  if (min_t > win_end) break
}
close(con)

auth <- rbindlist(chunks)
rm(chunks, dt_chunk, keep, lines); gc()
cat("Loaded raw rows in window:", nrow(auth), "\n")

# 3. Data Inspection & Cleaning
# Replace '?' with NA
char_cols <- c("src_user", "dst_user", "src_comp", "dst_comp",
               "auth_type", "logon_type", "auth_orientation", "status")
for (col in char_cols) {
  auth[get(col) == "?", (col) := NA_character_]
}

cat("\nMissing values (?) per column:\n")
print(colSums(is.na(auth)))

# Separate automated machine/system accounts from human users
# Machine accounts contain '$' before '@', or start with SYSTEM / LOCAL SERVICE / NETWORK SERVICE / ANONYMOUS
auth[, is_system := grepl("\\$@|^(SYSTEM|LOCAL SERVICE|NETWORK SERVICE|ANONYMOUS)", src_user)]
cat("\nAccount breakdown (TRUE = System/Machine, FALSE = Human):\n")
print(table(auth$is_system))

# Keep human user authentications for behavioral analysis
auth_human <- auth[is_system == FALSE]
auth_human[, is_system := NULL]
rm(auth); gc()

# 4. Join ground-truth redteam labels (0 = Normal, 1 = Lateral Movement)
redteam[, is_lateral := 1L]
auth_human <- merge(
  auth_human,
  unique(redteam[, .(time, src_user, src_comp, dst_comp, is_lateral)]),
  by = c("time", "src_user", "src_comp", "dst_comp"),
  all.x = TRUE
)
auth_human[is.na(is_lateral), is_lateral := 0L]

cat("\nFinal Human-User Class Distribution:\n")
print(table(auth_human$is_lateral))

# Save clean data for Step 2
saveRDS(auth_human, "outputs/clean_auth.rds")
cat("Saved clean dataset to outputs/clean_auth.rds\n")

# 5. Generate Report EDA Charts
# Chart 1: Class Imbalance (Log Scale)
p1 <- ggplot(auth_human, aes(x = factor(is_lateral, labels = c("Normal (0)", "Lateral Movement (1)")),
                             fill = factor(is_lateral))) +
  geom_bar() +
  scale_y_log10() +
  scale_fill_manual(values = c("#2C7BB6", "#D7191C")) +
  labs(title = "Class Imbalance in Human Authentication Logs (Log Scale)",
       x = "Event Class", y = "Number of Logins (log10)") +
  theme_minimal() + theme(legend.position = "none")
ggsave("outputs/01_class_imbalance.png", p1, width = 7, height = 4.5, dpi = 300)

# Chart 2: Hourly Activity (Normal vs Lateral Movement)
auth_human[, hour_bin := floor((time - win_start) / 3600)]
hourly <- auth_human[, .N, by = .(hour_bin, is_lateral)]
p2 <- ggplot(hourly, aes(x = hour_bin, y = N, color = factor(is_lateral))) +
  geom_line(linewidth = 0.9) +
  facet_wrap(~factor(is_lateral, labels = c("Normal Logins", "Lateral Movement")),
             scales = "free_y", ncol = 1) +
  scale_color_manual(values = c("#2C7BB6", "#D7191C")) +
  labs(title = "Hourly Authentication Volume Across 36-Hour Window",
       x = "Hour in Window", y = "Login Count") +
  theme_minimal() + theme(legend.position = "none")
ggsave("outputs/02_hourly_activity.png", p2, width = 8, height = 5, dpi = 300)

# Chart 3: Top Logon Types
top_logon <- auth_human[!is.na(logon_type), .N, by = logon_type][order(-N)][1:min(.N, 8)]
p3 <- ggplot(top_logon, aes(x = reorder(logon_type, N), y = N)) +
  geom_col(fill = "#2C7BB6") +
  coord_flip() +
  labs(title = "Most Common Logon Types (Human Accounts)",
       x = "Logon Type", y = "Count") +
  theme_minimal()
ggsave("outputs/03_logon_types.png", p3, width = 7, height = 4.5, dpi = 300)

cat("EDA charts saved in outputs/!\n")