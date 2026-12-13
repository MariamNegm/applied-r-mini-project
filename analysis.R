# ============================================================
# Applied Computing using R - Mini Project 2026/2027
# Student tech habits and career preferences
# Run from the project folder:  source("analysis.R", echo = TRUE)
# ============================================================

# ---- 1. Environment setup and data import ------------------
# Install required packages only if they are missing
for (p in c("readr", "psych")) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
}
library(readr)
library(psych)

# Folders for charts and result tables
dir.create("figures", showWarnings = FALSE)
dir.create("outputs", showWarnings = FALSE)

# Import both CSV files (empty cells are read as NA)
numeric_df <- read_csv("data/Student_Tech_Spending_Numeric.csv",
                       show_col_types = FALSE)
categorical_df <- read_csv("data/Student_Career_Preferences_Categorical.csv",
                           show_col_types = FALSE)

# Verify structure (View() opens a viewer only in interactive sessions)
if (interactive()) {
  View(numeric_df)
  View(categorical_df)
}
print(numeric_df)
print(categorical_df)
print(names(numeric_df))
print(names(categorical_df))
str(as.data.frame(numeric_df))
str(as.data.frame(categorical_df))

# ---- 2. Horizontal merge and cleaning ----------------------
merged_df <- merge(numeric_df, categorical_df, by = "student_id")
print(dim(merged_df))                              # rows, columns
print(sum(duplicated(merged_df$student_id)))       # duplicate IDs

# Missing values per column. They are kept in the data and
# excluded per analysis (na.rm = TRUE), so no values are invented.
missing_counts <- colSums(is.na(merged_df))
print(missing_counts)
write.csv(data.frame(variable = names(missing_counts),
                     missing = as.vector(missing_counts)),
          "outputs/missing_values.csv", row.names = FALSE)

# ---- 3. Exploratory data analysis --------------------------
num_vars <- c("weekly_study_hours", "gpa", "monthly_tech_spending_usd",
              "online_courses_completed", "monthly_coffee_spending_usd")
labels <- c("Weekly study hours", "GPA", "Monthly tech spending (USD)",
            "Online courses completed", "Monthly coffee spending (USD)")

# Central tendency and dispersion for one variable
describe_var <- function(x) {
  r <- range(x, na.rm = TRUE)
  q <- quantile(x, c(0.25, 0.75), na.rm = TRUE)
  c(n        = sum(!is.na(x)),
    missing  = sum(is.na(x)),
    mean     = mean(x, na.rm = TRUE),
    median   = median(x, na.rm = TRUE),
    variance = var(x, na.rm = TRUE),
    sd       = sd(x, na.rm = TRUE),
    Q1       = unname(q[1]),
    Q3       = unname(q[2]),
    IQR      = IQR(x, na.rm = TRUE),
    min      = r[1],
    max      = r[2])
}
desc_table <- t(sapply(merged_df[num_vars], describe_var))
print(round(desc_table, 3))
write.csv(data.frame(variable = labels, desc_table),
          "outputs/descriptive_statistics.csv", row.names = FALSE)

# 5-number summaries (plus mean and NA count)
print(summary(merged_df[num_vars]))

# Skewness and kurtosis (psych package)
psych_table <- psych::describe(merged_df[num_vars], na.rm = TRUE)
print(psych_table)
write.csv(data.frame(variable = labels, skew = psych_table$skew,
                     kurtosis = psych_table$kurtosis),
          "outputs/shape_statistics.csv", row.names = FALSE)

# Values beyond 1.5 x IQR (as drawn by boxplot); retained, not removed
for (v in num_vars) {
  cat(v, "outliers:", boxplot.stats(merged_df[[v]])$out, "\n")
}

# Histograms
png("figures/01_histograms.png", width = 2000, height = 2100, res = 220)
par(mfrow = c(3, 2), mar = c(4, 4, 2.5, 1))
for (i in seq_along(num_vars)) {
  # Course counts are whole numbers: give each value its own bar
  br <- if (num_vars[i] == "online_courses_completed") {
    seq(-0.5, max(merged_df[[num_vars[i]]], na.rm = TRUE) + 0.5, 1)
  } else "Sturges"
  hist(merged_df[[num_vars[i]]], breaks = br, main = labels[i], xlab = labels[i],
       col = "#4C78A8", border = "white")
}
invisible(dev.off())

# Boxplots (separate panels because the units differ)
png("figures/02_boxplots.png", width = 2000, height = 1700, res = 220)
par(mfrow = c(2, 3), mar = c(2, 4, 3, 1))
for (i in seq_along(num_vars)) {
  boxplot(merged_df[[num_vars[i]]], col = "#9ECAE9",
          main = sub(" \\(USD\\)", "", labels[i]), cex.main = 0.9,
          ylab = labels[i])
}
invisible(dev.off())

# Categorical frequencies and bar charts
cat_vars <- c("preferred_track", "primary_os", "internship_completed",
              "r_proficiency_level", "employment_status")
cat_labels <- c("Preferred track", "Primary operating system",
                "Internship completed", "R proficiency level",
                "Employment status")

# Order proficiency logically rather than alphabetically
merged_df$r_proficiency_level <- factor(
  merged_df$r_proficiency_level,
  levels = c("Beginner", "Intermediate", "Advanced"))

freq_table <- do.call(rbind, lapply(seq_along(cat_vars), function(i) {
  t1 <- table(merged_df[[cat_vars[i]]])          # NA excluded
  data.frame(variable = cat_labels[i], category = names(t1),
             count = as.vector(t1),
             percent = round(100 * as.vector(t1) / sum(t1), 1))
}))
print(freq_table, row.names = FALSE)
write.csv(freq_table, "outputs/frequency_tables.csv", row.names = FALSE)

png("figures/03_bar_charts.png", width = 2000, height = 2600, res = 220)
par(mfrow = c(3, 2), mar = c(10, 4, 2.5, 1))
for (i in seq_along(cat_vars)) {
  counts <- table(merged_df[[cat_vars[i]]])
  bp <- barplot(counts, main = cat_labels[i], ylab = "Students",
                col = "#72B7B2", border = NA, las = 2,
                ylim = c(0, max(counts) * 1.18))
  text(bp, counts, counts, pos = 3, cex = 0.85)
}
invisible(dev.off())

# ---- 4. Chi-square test of independence --------------------
# H0: preferred track and internship completion are independent
# H1: they are associated
tab <- xtabs(~ preferred_track + internship_completed, data = merged_df)
print(tab)                     # rows with NA are dropped by xtabs
print(addmargins(tab))

row_props <- prop.table(tab, margin = 1)   # within each track
col_props <- prop.table(tab, margin = 2)   # within Yes / No
print(round(row_props, 3))
print(round(col_props, 3))
print(round(prop.table(tab), 3))           # share of all students

test <- chisq.test(tab)
print(test)
print(test$observed)
print(round(test$expected, 2))
print(round(test$residuals, 2))            # Pearson residuals

# Assumption: expected counts should be at least 5
cat("Smallest expected count:", min(test$expected), "\n")

# Effect size (Cramer's V; Phi applies only to 2 x 2 tables)
n <- sum(tab)
cramers_v <- sqrt(unname(test$statistic) / (n * (min(dim(tab)) - 1)))
cat("Cramer's V:", round(cramers_v, 3), "\n")

# Save the contingency results
save_tab <- function(m, file) {
  write.csv(data.frame(track = rownames(m), unclass(m),
                       check.names = FALSE), file, row.names = FALSE)
}
save_tab(test$observed, "outputs/chisq_observed.csv")
save_tab(round(test$expected, 2), "outputs/chisq_expected.csv")
save_tab(round(test$residuals, 2), "outputs/chisq_residuals.csv")
save_tab(round(100 * row_props, 1), "outputs/row_percentages.csv")
save_tab(round(100 * col_props, 1), "outputs/column_percentages.csv")
write.csv(data.frame(chi_square = unname(test$statistic),
                     df = unname(test$parameter), p_value = test$p.value,
                     n = n, cramers_v = cramers_v,
                     min_expected = min(test$expected)),
          "outputs/chisq_summary.csv", row.names = FALSE)

# Internship completion by track
png("figures/04_track_by_internship.png", width = 2000, height = 1200,
    res = 220)
par(mar = c(3, 4, 3, 1))
pct <- t(100 * row_props)
bp <- barplot(pct, beside = TRUE, col = c("#BAB0AC", "#4C78A8"),
              border = NA, ylim = c(0, 90), ylab = "% within track",
              main = "Internship completion by preferred track",
              cex.names = 0.8)
text(bp, pct, sprintf("%.0f%%", pct), pos = 3, cex = 0.8)
legend("topright", legend = c("No internship", "Completed internship"),
       fill = c("#BAB0AC", "#4C78A8"), border = NA, bty = "n", cex = 0.85)
invisible(dev.off())

sessionInfo()
