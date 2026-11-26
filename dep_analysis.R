# ============================================================
# DEP Project – Adult Census Income dataset
# Source: Becker, B. & Kohavi, R. (1996) Adult.
# UCI Machine Learning Repository.
# https://archive.ics.uci.edu/dataset/2/adult
# student name: Isis Rocha Cardoso
# student number 2021377
# ============================================================

# 1. Load the data -----
# The file has no header row, then is necessary to give the 15 columns names (names taken from the adult.names file)
col_names <- c("age", "workclass", "fnlwgt", "education", "education_num",
               "marital_status", "occupation", "relationship", "race", "sex",
               "capital_gain", "capital_loss", "hours_per_week",
               "native_country", "income")

adult <- read.csv("data/adult.data",
                  header = FALSE,
                  col.names = col_names,
                  na.strings = "?",     # missing values are stored as "?"
                  strip.white = TRUE)   # remove extra spaces after commas

# 2. First look at the data ----
dim(adult)               # counts number of rows and columns
str(adult)               # returns data type of each column
head(adult)              # returns first 6 rows
colSums(is.na(adult))    # counts missing values in each column

# 3. Cleaning missing values ----
# Count how many rows have at least one missing value
sum(!complete.cases(adult))
# What percentage of all rows is that?
round(mean(!complete.cases(adult)) * 100, 1)

# Missing values are only in 3 categorical columns:
# workclass, occupation, native_country - and affect a small share of rows.
# Remove those rows 
adult_clean <- na.omit(adult)

# 4. Cleaning duplicate rows ----
# Count how many rows are exact copies of another row
sum(duplicated(adult_clean))
# Keep only the first copy of each row
adult_clean <- adult_clean[!duplicated(adult_clean), ]

# Size of the dataset after cleaning
dim(adult_clean)


# 5. Cleaning: outliers ----
# The numeric columns
num_cols <- c("age", "fnlwgt", "education_num", "capital_gain",
              "capital_loss", "hours_per_week")

# Boxplot of each numeric column (dots = possible outliers)
par(mfrow = c(2, 3))      # show 6 plots in a 2 x 3 grid
for (col in num_cols) {
  boxplot(adult_clean[[col]], main = col, col = "lightblue")
}
par(mfrow = c(1, 1))      # back to one plot at a time

# Count outliers in each column using the IQR rule:
# a value is an outlier if it is more than 1.5 x IQR below the 1st quartile or above the 3rd quartile
count_outliers <- function(x) {
  q <- quantile(x, c(0.25, 0.75))
  iqr <- q[2] - q[1]
  sum(x < q[1] - 1.5 * iqr | x > q[2] + 1.5 * iqr)
}
sapply(adult_clean[num_cols], count_outliers)

# 6. Outlier decisions ----
# Outliers are KEPT: they are real, plausible values, not data errors.
# capital_gain / capital_loss: most people have 0, so ANY non-zero value is flagged by the IQR rule. 
# hours_per_week: most people work exactly 40, so values like 35 or 50 are flagged too.
# fnlwgt is a census sampling weight, not a characteristic of the person, so that column. is removed
adult_clean$fnlwgt <- NULL

# 7. Convert text columns to factors (categories) ----
cat_cols <- names(adult_clean)[sapply(adult_clean, is.character)]
adult_clean[cat_cols] <- lapply(adult_clean[cat_cols], factor)

str(adult_clean)
dim(adult_clean)

# 8. Save the cleaned dataset ----
write.csv(adult_clean, "data/adult_clean.csv", row.names = FALSE)


# 9. Exploratory Data Analysis (EDA) ----
library(ggplot2)

# Q1: How many people earn more than $50K?
table(adult_clean$income)
round(prop.table(table(adult_clean$income)) * 100, 1)

ggplot(adult_clean, aes(x = income, fill = income)) +
  geom_bar() +
  labs(title = "Q1: How many people earn more than $50K?",
       x = "Income", y = "Number of people") +
  theme_minimal() +
  theme(legend.position = "none")

# Create a folder for chart images 
dir.create("figures", showWarnings = FALSE)
# Save the Q1 chart 
ggsave("figures/q1_income.png", width = 6, height = 4, dpi = 300)

# Q2: Do people who earn more than $50K tend to be older?
ggplot(adult_clean, aes(x = income, y = age, fill = income)) +
  geom_boxplot() +
  labs(title = "Q2: Age by income group",
       x = "Income", y = "Age") +
  theme_minimal() +
  theme(legend.position = "none")
ggsave("figures/q2_age_income.png", width = 6, height = 4, dpi = 300)

# Median (middle) age in each income group
aggregate(age ~ income, data = adult_clean, FUN = median)

# Q3: Does more education mean a higher chance of earning over $50K?
# Education levels are ordered from lowest to highest using education_num
ggplot(adult_clean, aes(x = reorder(education, education_num), fill = income)) +
  geom_bar(position = "fill") +     # "fill" shows proportions (0 to 1)
  coord_flip() +                    # horizontal bars, easier to read labels
  labs(title = "Q3: Share earning >50K by education level",
       x = "Education (lowest at bottom)", y = "Proportion of people",
       fill = "Income") +
  theme_minimal()
ggsave("figures/q3_education_income.png", width = 7, height = 5, dpi = 300)

# Percentage earning >50K at each education level (sorted)
sort(round(prop.table(table(adult_clean$education,
                            adult_clean$income), 1)[, ">50K"] * 100, 1))