
# ============================================================
# Project: HR Employee Engagement Analysis
# Research question:
# Is there a significant difference in mean engagement scores
# between female and male employees?
#
# Hypotheses:
# H0: Mean engagement scores are equal between female and male
#     employees.
# H1: Mean engagement scores differ between female and male
#     employees.
#
# Statistical test: Welch Two-Sample t-test
# Significance level: 0.05
# Packages: Base R only
# ============================================================


# 1. Start output log
sink("Rscript.log", split = TRUE)

cat("HR EMPLOYEE ENGAGEMENT ANALYSIS\n")
cat("================================\n\n")


# 2. Load dataset
HR <- read.csv("HRDataset_v14.csv",
               stringsAsFactors = FALSE)

cat("Dataset dimensions:\n")
print(dim(HR))

cat("\nMissing values in selected variables:\n")
print(colSums(is.na(HR[c("Sex", "EngagementSurvey")])))


# 3. Prepare data
HR$Sex <- trimws(HR$Sex)

analysis_data <- HR[
  !is.na(HR$Sex) & !is.na(HR$EngagementSurvey) &&
    HR$Sex %in% c("F", "M"),
  c("Sex", "EngagementSurvey")
]

female <- analysis_data$EngagementSurvey[
  analysis_data$Sex == "F"
]

male <- analysis_data$EngagementSurvey[
  analysis_data$Sex == "M"
]

cat("\nSample sizes:\n")
cat("Female:", length(female), "\n")
cat("Male:", length(male), "\n")


# 4. Descriptive statistics
cat("\nDESCRIPTIVE STATISTICS\n")
cat("======================\n")

group_summary <- data.frame(
  Gender = c("Female", "Male"),
  Sample_Size = c(length(female), length(male)),
  Mean = c(mean(female), mean(male)),
  Standard_Deviation = c(sd(female), sd(male))
)

print(group_summary)


# 5. Visualisation 1: Engagement score boxplot
png("Figure_1_Engagement_Boxplot.png",
    width = 1000, height = 700)

boxplot(EngagementSurvey ~ Sex,
        data = analysis_data,
        names = c("Female", "Male"),
        main = "Employee Engagement Scores by Gender",
        xlab = "Gender",
        ylab = "Engagement Score",
        col = c("lightblue", "lightpink"),
        ylim = c(1, 5))

points(1:2,
       c(mean(female), mean(male)),
       pch = 19,
       col = "red",
       cex = 1.5)

legend("bottomright",
       legend = "Group mean",
       pch = 19,
       col = "red")

dev.off()


# 6. Visualisation 2: Engagement score histograms
png("Figure_2_Engagement_Histogram.png",
    width = 1000, height = 700)

hist(female,
     breaks = seq(1, 5, by = 0.25),
     probability = TRUE,
     col = rgb(0.2, 0.5, 0.9, 0.4),
     border = "white",
     xlim = c(1, 5),
     ylim = c(0, 1.5),
     main = "Distribution of Engagement Scores by Gender",
     xlab = "Engagement Score",
     ylab = "Density")

hist(male,
     breaks = seq(1, 5, by = 0.25),
     probability = TRUE,
     col = rgb(0.9, 0.3, 0.4, 0.4),
     border = "white",
     add = TRUE)

legend("topright",
       legend = c("Female", "Male"),
       fill = c(rgb(0.2, 0.5, 0.9, 0.4),
                rgb(0.9, 0.3, 0.4, 0.4)))

dev.off()


# 7. Hypothesis testing: Welch Two-Sample t-test
cat("\nWELCH TWO-SAMPLE T-TEST\n")
cat("=======================\n")

test_result <- t.test(female, male,
                      alternative = "two.sided",
                      var.equal = FALSE,
                      conf.level = 0.95)

print(test_result)


# 8. Decision at 5% significance level
cat("\nHYPOTHESIS TEST DECISION\n")
cat("========================\n")

if (test_result$p.value < 0.05) {
  cat("Reject the null hypothesis.\n")
} else {
  cat("Fail to reject the null hypothesis.\n")
}

cat("P-value:", test_result$p.value, "\n")
cat("Significance level: 0.05\n")

cat("\nAnalysis completed successfully.\n")

# 9. Close output log
sink()
