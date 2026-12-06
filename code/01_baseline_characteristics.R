# DATA 550 Midterm Project
# Coder 1: Baseline Characteristics (Table 1)

# Read dataset
f75 <- read.csv("data/f75_interim.csv")

# Create output directory if necessary
dir.create("outputs", showWarnings = FALSE, recursive = TRUE)

# Check required variables
required_vars <- c("arm", "agemons", "sex",
                   "weight", "muac", "bfeeding")

stopifnot(all(required_vars %in% names(f75)))

# Summarize continuous variables as Mean (SD)
summarize_continuous <- function(x) {
  if (all(is.na(x))) return("NA")
  sprintf("%.2f (%.2f)", mean(x, na.rm = TRUE),
          sd(x, na.rm = TRUE))
}

# Summarize categorical variables as n (%)
summarize_categorical <- function(x, category) {
  valid <- !is.na(x)
  n <- sum(x[valid] == category)
  denominator <- sum(valid)
  if (denominator == 0) return("NA")
  sprintf("%d (%.1f%%)", n, 100 * n / denominator)
}

# Treatment groups
groups <- c("Modified F75 (intervention)", "Standard F75")

# Function to create summaries for one group
summarize_group <- function(d) {
  c(
    "Participants, n" = as.character(nrow(d)),
    "Age (months), Mean (SD)" =
      summarize_continuous(d$agemons),
    "Female, n (%)" =
      summarize_categorical(d$sex, "Female"),
    "Male, n (%)" =
      summarize_categorical(d$sex, "Male"),
    "Weight (kg), Mean (SD)" =
      summarize_continuous(d$weight),
    "MUAC (cm), Mean (SD)" =
      summarize_continuous(d$muac),
    "Currently breastfeeding: Yes, n (%)" =
      summarize_categorical(d$bfeeding, "Yes"),
    "Currently breastfeeding: No, n (%)" =
      summarize_categorical(d$bfeeding, "No"),
    "Currently breastfeeding: Missing, n" =
      as.character(sum(is.na(d$bfeeding)))
  )
}

# Build Table 1
table1 <- data.frame(
  Characteristic = names(summarize_group(f75)),
  check.names = FALSE
)

for (group in groups) {
  d <- f75[!is.na(f75$arm) & f75$arm == group, ]
  table1[[group]] <- unname(summarize_group(d))
}

# Save results for the report
saveRDS(table1, "outputs/table1_baseline.rds")
write.csv(table1, "outputs/table1_baseline.csv",
          row.names = FALSE)

# Display table in console
print(table1, row.names = FALSE)

# Create baseline characteristics figure
library(ggplot2)

baseline_plot_data <- do.call(rbind, lapply(groups, function(group) {
  d <- f75[!is.na(f75$arm) & f75$arm == group, ]
  
  data.frame(
    arm = group,
    Characteristic = c("Female", "Male", "Currently breastfeeding"),
    Percentage = c(
      mean(d$sex == "Female", na.rm = TRUE) * 100,
      mean(d$sex == "Male", na.rm = TRUE) * 100,
      mean(d$bfeeding == "Yes", na.rm = TRUE) * 100
    )
  )
}))

baseline_plot_data$Characteristic <- factor(
  baseline_plot_data$Characteristic,
  levels = c("Female", "Male", "Currently breastfeeding")
)

# Apply treatment group configuration
baseline_config <- yaml::read_yaml("config.yml")

if (baseline_config$treatment_group == "modified") {
  baseline_plot_data <- subset(
    baseline_plot_data,
    arm == "Modified F75 (intervention)"
  )
} else if (baseline_config$treatment_group == "standard") {
  baseline_plot_data <- subset(
    baseline_plot_data,
    arm == "Standard F75"
  )
}

# Generate grouped bar chart
baseline_plot <- ggplot(
  baseline_plot_data,
  aes(x = Characteristic, y = Percentage, fill = arm)
) +
  geom_col(position = position_dodge(0.8), width = 0.7) +
  geom_text(
    aes(label = sprintf("%.1f%%", Percentage)),
    position = position_dodge(0.8),
    vjust = -0.5,
    size = 3.5
  ) +
  scale_fill_manual(
    values = c(
      "Modified F75 (intervention)" = "#F8766D",
      "Standard F75" = "#00BFC4"
    )
  ) +
  scale_y_continuous(limits = c(0, 100)) +
  labs(
    title = "Baseline Categorical Characteristics by Treatment Group",
    x = "Baseline Characteristics",
    y = "Percentage (%)",
    fill = "Treatment Group",
    caption = "Percentages calculated using nonmissing observations."
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5),
    legend.position = "bottom"
  )

# Save baseline figure
ggsave(
  "outputs/baseline_characteristics_plot.png",
  plot = baseline_plot,
  width = 8,
  height = 6,
  dpi = 300
)
