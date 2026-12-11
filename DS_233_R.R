# Set working directory to your project folder
# Use Session > Set Working Directory in RStudio

# Import dataset
HR <- read.csv("HRDataset_v14.csv")

# Display first six rows
head(HR)

# Check dataset dimensions
dim(HR)

# Display column names
names(HR)

# Check variable types
str(HR)

# Summary of variables
summary(HR)
# Missing values in each column
colSums(is.na(HR))

# Total missing values
sum(is.na(HR))

# Department counts
table(HR$Department)

# Employment status counts
table(HR$EmploymentStatus)

# Gender counts
table(HR$Sex)

# Performance score counts
table(HR$PerformanceScore)

# Check missing ManagerID values
sum(is.na(HR$ManagerID))


# Numerical variable summaries
summary(HR$Salary)
summary(HR$EngagementSurvey)
summary(HR$EmpSatisfaction)
summary(HR$Absences)
summary(HR$DaysLateLast30)

# Check unique values
length(unique(HR$Salary))
length(unique(HR$EngagementSurvey))
length(unique(HR$EmpSatisfaction))

table(HR$Sex, useNA = "ifany")


# Salary distribution
hist(HR$Salary,
     main = "Distribution of Employee Salaries",
     xlab = "Salary",
     col = "lightblue",
     breaks = 20)

# Engagement distribution
hist(HR$EngagementSurvey,
     main = "Employee Engagement Distribution",
     xlab = "Engagement Score",
     col = "lightgreen",
     breaks = 15)

# Absences distribution
hist(HR$Absences,
     main = "Distribution of Employee Absences",
     xlab = "Number of Absences",
     col = "lightpink",
     breaks = 15)


boxplot(HR$Salary,
        main = "Employee Salary Boxplot",
        ylab = "Salary",
        col = "lightblue")

# Identify unusually high salaries
HR[HR$Salary > 100000, c("Employee_Name", "Salary", "Department")]


# Average engagement by gender
aggregate(EngagementSurvey ~ Sex,
          data = HR,
          FUN = mean)

# Standard deviation by gender
aggregate(EngagementSurvey ~ Sex,
          data = HR,
          FUN = sd)

# Sample size by gender
table(HR$Sex)


# Clean gender labels
HR$Sex <- trimws(HR$Sex)

# Independent-samples Welch t-test
engagement_test <- t.test(
  EngagementSurvey ~ Sex,
  data = HR,
  var.equal = FALSE,
  alternative = "two.sided"
)

# Display results
engagement_test








female <- HR$EngagementSurvey[HR$Sex == "F"]
male <- HR$EngagementSurvey[HR$Sex == "M"]

par(mfrow = c(1, 2))

hist(female,
     probability = TRUE,
     main = "Female Engagement Scores",
     xlab = "Engagement Score",
     xlim = c(0, 6),
     col = "lightpink")

curve(dnorm(x, mean(female), sd(female)),
      add = TRUE, lwd = 2)

hist(male,
     probability = TRUE,
     main = "Male Engagement Scores",
     xlab = "Engagement Score",
     xlim = c(0, 6),
     col = "lightblue")

curve(dnorm(x, mean(male), sd(male)),
      add = TRUE, lwd = 2)

par(mfrow = c(1, 1))

engagement_test







# Load the HR dataset
HR <- read.csv("HRDataset_v14.csv")

# Clean gender labels
HR$Sex <- trimws(HR$Sex)

# Remove missing values from variables used
HR <- HR[!is.na(HR$EngagementSurvey) & !is.na(HR$Sex), ]

# Separate engagement scores by gender
female <- HR$EngagementSurvey[HR$Sex == "F"]
male <- HR$EngagementSurvey[HR$Sex == "M"]

# Calculate group means
female_mean <- mean(female)
male_mean <- mean(male)

# ----------------------------------
# GRAPH 1: Boxplot comparison
# ----------------------------------

png("Figure_1_Engagement_Boxplot.png",
    width = 1000, height = 700)

boxplot(EngagementSurvey ~ Sex,
        data = HR,
        col = c("lightpink", "lightblue"),
        main = "Employee Engagement Scores by Gender",
        xlab = "Gender",
        ylab = "Engagement Survey Score",
        ylim = c(1, 5))

# Add mean markers
points(1:2,
       c(female_mean, male_mean),
       pch = 19,
       col = "red",
       cex = 1.5)

legend("bottomright",
       legend = c("Group mean"),
       pch = 19,
       col = "red")

dev.off()

# ----------------------------------
# GRAPH 2: Overlaid histograms
# ----------------------------------

png("Figure_2_Engagement_Histogram.png",
    width = 1000, height = 700)

common_breaks <- seq(1, 5, by = 0.25)

hist_female <- hist(female,
                    breaks = common_breaks,
                    plot = FALSE,
                    probability = TRUE)

hist_male <- hist(male,
                  breaks = common_breaks,
                  plot = FALSE,
                  probability = TRUE)

maximum_density <- max(hist_female$density,
                       hist_male$density)

plot(hist_female,
     col = rgb(1, 0.4, 0.6, 0.45),
     xlim = c(1, 5),
     ylim = c(0, maximum_density * 1.15),
     main = "Distribution of Engagement Scores by Gender",
     xlab = "Engagement Survey Score",
     ylab = "Density")

plot(hist_male,
     col = rgb(0.2, 0.5, 1, 0.45),
     add = TRUE)

legend("topleft",
       legend = c("Female", "Male"),
       fill = c(rgb(1, 0.4, 0.6, 0.45),
                rgb(0.2, 0.5, 1, 0.45)))

dev.off()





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
  !is.na(HR$Sex) & !is.na(HR$EngagementSurvey) &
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
