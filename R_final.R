# ============================================================================
# STATISTICAL DATA ANALYSIS USING R  -  END TERM PREPARATION
#
# Q1  Short notes (any 4 out of 5)          -> Section 1
# Q2  dplyr                                 -> Section 2
# Q3  Graphs using ggplot2                  -> Section 3
# Q4  Any test from Chapter 4               -> Section 4
# Q5  ANOVA or Linear Regression (any one)  -> Section 5
#
# Every question is complete on its own: it has its own library and data,
# so you can run any one question without running the others.
#
# Install the packages once (remove the # and run):
# install.packages("dplyr")
# install.packages("ggplot2")
# install.packages("tibble")
#
# Press Ctrl + Shift + O in RStudio to see the list of questions.
# ============================================================================


# ============================================================================
# SECTION 1 : SHORT NOTES ====
# ============================================================================


## Short Note 1. Data Frame and Tibble --------------------------------------
# A data frame is a table in R. Each column can have a different data type,
# but all columns must have the same length.
# A tibble is a modern form of the data frame, from the tibble package.
# A data frame is R's standard two-dimensional tabular data structure where each column can hold a different
# data type (numeric, character, factor, logical) and all columns have equal length. A tibble is a modern version
# of a data frame designed for cleaner printing and stricter behavior: it
# displays only the first 10 rows and columns that fit on screen, shows column types underneath headers, never
# converts strings to factors automatically, and does not allow partial matching on column names
# Data frame                          Tibble
# 1. Created using data.frame()       1. Created using tibble()
# 2. Part of base R                   2. Needs the tibble package
# 3. Prints many rows                 3. Prints only the first 10 rows
# 4. Does not print column types      4. Prints the column types

# Example
library(tibble)
data.frame(Name = c("Amit", "Neha"), Marks = c(80, 90))
tibble(Name = c("Amit", "Neha"), Marks = c(80, 90))


## Short Note 2. Vector vs Matrix -------------------------------------------
# Vector                              Matrix
# 1. One-dimensional                  1. Two-dimensional (rows and columns)
# 2. Created using c()                2. Created using matrix()
# 3. One index: v[2]                  3. Two indexes: m[row, column]
# Both can store only one type of data.

# Example
v <- c(10, 20, 30, 40)
v[2]

m <- matrix(c(10, 20, 30, 40), nrow = 2, byrow = TRUE)
m
m[2, 1]


## Short Note 3. IQR method for detecting outliers --------------------------
# An outlier is a value that is very far from the other values.
# IQR = Q3 - Q1
#
# Lower limit = Q1 - 1.5 * IQR
# Upper limit = Q3 + 1.5 * IQR
# Any value below the lower limit or above the upper limit is an outlier.
# A boxplot shows outliers as separate points.

# Example
marks <- c(12, 14, 15, 18, 29, 100)

Q1 <- quantile(marks, 0.25)
Q3 <- quantile(marks, 0.75)
IQR_value <- IQR(marks)

lower <- Q1 - 1.5 * IQR_value
upper <- Q3 + 1.5 * IQR_value

marks[marks < lower | marks > upper]     # Output: 100
boxplot(marks)


## Short Note 4. Operators in R ---------------------------------------------
# Operators are symbols used to perform operations.
#
# 1. Arithmetic:  +  -  *  /  ^  %% (remainder)  %/% (integer division)
# 2. Relational:  >  <  >=  <=  ==  !=
# 3. Logical:     & (AND)   | (OR)   ! (NOT)
# 4. Assignment:  <-   =   ->
# 5. Special:     :  (sequence)   %in%  (membership)

# Example
x <- 10
y <- 3

x + y              # 13
x %% y             # 1
x %/% y            # 3
x > y              # TRUE
x > 5 & y > 5      # FALSE
x > 5 | y > 5      # TRUE
3 %in% c(1, 2, 3)  # TRUE


## Short Note 5. str() and summary() ----------------------------------------
# str() shows the structure of the data: number of rows and columns,
# column names, data types and the first few values.
#
# summary() shows the statistics of each numeric column: minimum, Q1, median,
# mean, Q3 and maximum. It also shows the number of missing values.

# Example
str(mtcars)
summary(mtcars)


## Short Note 6. Factor and Character vector --------------------------------
# Character vector                    Factor
# 1. Stores plain text                1. Stores categories
# 2. No levels                        2. Has fixed levels
# 3. Created using c()                3. Created using factor()
# 4. Example: names                   4. Example: gender, grade
# Factors are used for grouping in graphs and ANOVA.

# Example
city <- c("Pune", "Delhi", "Pune")
class(city)              # "character"

city_factor <- factor(city)
class(city_factor)       # "factor"
levels(city_factor)      # "Delhi" "Pune"


## Short Note 7. head(), tail() and View() ----------------------------------
# head() shows the first 6 rows of the data.
# tail() shows the last 6 rows of the data.
# View() opens the full data in a new tab in RStudio. V is capital.
# We can also give the number of rows, for example head(mtcars, 3).

# Example
head(mtcars)
tail(mtcars)
head(mtcars, 3)
View(mtcars)


## Short Note 8. Standardization and Normalization --------------------------
# Both are used to bring data to a similar scale.
#
# Standardization                     Normalization
# 1. (x - mean) / sd                  1. (x - min) / (max - min)
# 2. Mean becomes 0 and SD becomes 1  2. Values lie between 0 and 1
# 3. Done using scale()               3. Done using the formula

# Example
marks <- c(40, 50, 60, 70, 80)

scale(marks)                                        # standardization
(marks - min(marks)) / (max(marks) - min(marks))    # normalization


## Short Note 9. Correlation and Covariance ---------------------------------
# Covariance                          Correlation
# 1. Shows direction only             1. Shows direction and strength
# 2. Can be any value                 2. Always between -1 and +1
# 3. Depends on the units             3. Has no units
# 4. Function: cov()                  4. Function: cor()
#
# Positive: both variables increase together.
# Negative: one increases and the other decreases.

# Example
hours <- c(1, 2, 3, 4, 5)
marks <- c(40, 50, 60, 70, 80)

cov(hours, marks)     # 25
cor(hours, marks)     # 1 (perfect positive)


## Short Note 10. ggplot2 components ----------------------------------------
# ggplot2 is a package used to draw graphs. A graph is made in layers using +.
#
# 1. Data    - the data frame
# 2. aes()   - which variable goes on x, y, color, fill
# 3. geom    - type of graph, such as geom_point() or geom_boxplot()
# 4. facet   - separate panels, using facet_wrap()
# 5. labs()  - title and axis labels
# 6. theme   - appearance, such as theme_minimal()
#
# Data, aes() and geom are the main components.

# Example
library(ggplot2)

ggplot(mtcars, aes(x = wt, y = mpg)) +
  geom_point() +
  labs(title = "Weight vs Mileage") +
  theme_minimal()


## Short Note 11. Chi-square test -------------------------------------------
# The chi-square test is used for categorical data. It compares observed
# frequencies with expected frequencies.
#
# Types:
# 1. Goodness of fit - checks if one variable follows an expected distribution.
# 2. Independence    - checks if two categorical variables are related.
#
# If p-value < 0.05, reject H0.

# Example
dice <- c(30, 25, 20, 15, 18, 12)
chisq.test(dice)      # p = 0.0534 > 0.05, fail to reject H0


## Short Note 12. arrange() and filter() ------------------------------------
# Both are functions of the dplyr package.
# filter()  selects the rows that satisfy a condition.
# arrange() sorts the rows. The default is ascending order.
#           Use desc() for descending order.

# Example
library(dplyr)

mtcars %>% filter(mpg > 25)
mtcars %>% arrange(mpg)
mtcars %>% arrange(desc(mpg))


## Short Note 13. summarize() and group_by() --------------------------------
# Both are functions of the dplyr package.
# summarize() gives summary values such as mean, max and min.
# group_by()  divides the data into groups.
# When used together, they give one summary value for each group.

# Example
library(dplyr)

mtcars %>% summarize(average = mean(mpg))

mtcars %>%
  group_by(cyl) %>%
  summarize(average = mean(mpg))


## Short Note 14. Aesthetic mapping aes() in ggplot2 ------------------------
# aes() tells ggplot2 which variable to use for x, y, color, fill, size, shape.
#
# Inside aes():  the color changes according to the data.
# Outside aes(): one fixed color for all points.

# Example
library(ggplot2)

ggplot(mtcars, aes(x = wt, y = mpg, color = factor(cyl))) +
  geom_point()

ggplot(mtcars, aes(x = wt, y = mpg)) +
  geom_point(color = "blue")


## Short Note 15. Purpose of labs() -----------------------------------------
# labs() is used to add text to a graph: title, subtitle, x-axis label,
# y-axis label, caption and legend title.
# It makes the graph easy to understand.

# Example
library(ggplot2)

ggplot(mtcars, aes(x = wt, y = mpg)) +
  geom_point() +
  labs(title = "Weight vs Mileage", x = "Weight", y = "Mileage")


## Short Note 16. Purpose of facet_wrap() -----------------------------------
# facet_wrap() divides one graph into separate small graphs, one for each
# category. It makes it easy to compare the categories.

# Example
library(ggplot2)

ggplot(mtcars, aes(x = wt, y = mpg)) +
  geom_point() +
  facet_wrap(~ cyl)


## Short Note 17. geom_smooth() ---------------------------------------------
# geom_smooth() adds a trend line to a scatterplot.
# method = "lm" gives a straight regression line.
# se = TRUE shows the shaded confidence band. se = FALSE removes it.

# Example
library(ggplot2)

ggplot(mtcars, aes(x = wt, y = mpg)) +
  geom_point() +
  geom_smooth(method = "lm", se = TRUE)


# ============================================================================
# SECTION 2 : DPLYR ====
# ============================================================================


## dplyr Question 1. mtcars dataset -----------------------------------------
# LIBRARY REQUIRED: dplyr
library(dplyr)
data(mtcars)

# a) Display the cars where mpg is greater than 20
mtcars %>% filter(mpg > 20)

# b) Arrange the cars by hp in ascending and descending order
mtcars %>% arrange(hp)
mtcars %>% arrange(desc(hp))

# c) Display the unique cyl categories
mtcars %>% distinct(cyl)

# d) Rename mpg, hp and wt          (new name = old name)
mtcars %>% rename(Miles_Per_Gallon = mpg, Horsepower = hp, Weight = wt)

# e) Average mpg, maximum hp and minimum wt
mtcars %>% summarize(avg_mpg = mean(mpg), max_hp = max(hp), min_wt = min(wt))
# Output: 20.09, 335, 1.513

# f) Average mpg for each cylinder category
mtcars %>%
  group_by(cyl) %>%
  summarize(avg_mpg = mean(mpg))
# Output: 4 cyl = 26.7, 6 cyl = 19.7, 8 cyl = 15.1


## dplyr Question 2. airquality dataset -------------------------------------
# LIBRARY REQUIRED: dplyr
library(dplyr)
data(airquality)


# a) Display the observations where Temp is greater than 80
airquality %>% filter(Temp > 80)

# b) Arrange by Wind in ascending and descending order
airquality %>% arrange(Wind)
airquality %>% arrange(desc(Wind))

# c) Display the unique Month categories
airquality %>% distinct(Month)

# d) Rename Ozone, Solar.R and Temp
airquality %>% rename(Ozone_Level = Ozone, Solar_Radiation = Solar.R,
                      Temperature = Temp)

# e) Average Temp, maximum Wind and minimum Solar.R
#    na.rm = TRUE ignores the missing values
airquality %>% summarize(avg_temp  = mean(Temp, na.rm = TRUE),
                         max_wind  = max(Wind, na.rm = TRUE),
                         min_solar = min(Solar.R, na.rm = TRUE))
# Output: 77.88, 20.7, 7

# f) Average Temp for each month
airquality %>%
  group_by(Month) %>%
  summarize(avg_temp = mean(Temp, na.rm = TRUE))
# Output: May 65.5, June 79.1, July 83.9, August 84.0, September 76.9


## dplyr Question 3. PlantGrowth dataset ------------------------------------
# LIBRARY REQUIRED: dplyr
library(dplyr)
data(PlantGrowth)

# a) Display the observations where weight is greater than 5.0
PlantGrowth %>% filter(weight > 5.0)

# b) Arrange by weight in ascending and descending order
PlantGrowth %>% arrange(weight)
PlantGrowth %>% arrange(desc(weight))

# c) Display the unique group categories
PlantGrowth %>% distinct(group)

# d) Rename weight and group
PlantGrowth %>% rename(Plant_Weight = weight, Treatment_Group = group)

# e) Average, maximum and minimum weight
PlantGrowth %>% summarize(avg_weight = mean(weight),
                          max_weight = max(weight),
                          min_weight = min(weight))
# Output: 5.073, 6.31, 3.59

# f) Average weight for each treatment group
PlantGrowth %>%
  group_by(group) %>%
  summarize(avg_weight = mean(weight))
# Output: ctrl = 5.03, trt1 = 4.66, trt2 = 5.53


# ============================================================================
# SECTION 3 : GRAPHS USING GGPLOT2 ====
# ============================================================================
# Basic format:  ggplot(data, aes(x = , y = )) + geom_...() + labs(...)
#
# Histogram    geom_histogram()   one numeric variable
# Boxplot      geom_boxplot()     numeric variable across groups
# Bar chart    geom_bar()         count of each category
# Bar chart    geom_col()         values already given in the data
# Line graph   geom_line()        change over time
# Scatterplot  geom_point()       two numeric variables


## Graph Question 1. Car performance (mtcars) -------------------------------
# LIBRARY REQUIRED: ggplot2
library(ggplot2)
data(mtcars)
help("geom_boxplot")
# 1. Histogram of mileage
ggplot(mtcars, aes(x = mpg)) +
  geom_histogram(bins = 10, fill = "skyblue", color = "black") +
  labs(title = "Distribution of Mileage", x = "MPG", y = "Number of Cars")

# 2. Boxplot of mileage by cylinders
ggplot(mtcars, aes(x = factor(cyl), y = mpg)) +
  geom_boxplot(fill = "lightgreen") +
  labs(title = "Mileage by Cylinders", x = "Cylinders", y = "MPG")

# 3. Bar chart of cars in each cylinder category
ggplot(mtcars, aes(x = factor(cyl))) +
  geom_bar(fill = "orange") +
  labs(title = "Number of Cars by Cylinders", x = "Cylinders", y = "Count")

# 4. Scatterplot of horsepower and mileage
ggplot(mtcars, aes(x = hp, y = mpg)) +
  geom_point(color = "red") +
  labs(title = "Horsepower vs Mileage", x = "Horsepower", y = "MPG")

# 5. Five observations
# 1) Most cars have a mileage between 15 and 25 mpg.
# 2) 4-cylinder cars have the highest mileage.
# 3) 8-cylinder cars have the lowest mileage.
# 4) 8-cylinder cars are the most common (14 cars).
# 5) As horsepower increases, mileage decreases (negative relationship).


## Graph Question 2. Student marks ------------------------------------------
# LIBRARY REQUIRED: ggplot2
library(ggplot2)
help("aes")
students <- data.frame(
  Student = c("A", "B", "C", "D", "E", "F", "G", "H"),
  Department = c("CS", "IT", "CS", "ENTC", "IT", "CS", "ENTC", "IT"),
  Maths = c(85, 72, 90, 65, 78, 95, 60, 82),
  Physics = c(80, 68, 88, 70, 75, 92, 62, 85),
  Programming = c(95, 80, 92, 72, 85, 98, 65, 90)
)

# 1. Histogram of Mathematics marks
ggplot(students, aes(x = Maths)) +
  geom_histogram(bins = 5, fill = "skyblue", color = "black") +
  labs(title = "Distribution of Maths Marks", x = "Maths", y = "Count")

# 2. Boxplot of Mathematics marks by department
ggplot(students, aes(x = Department, y = Maths)) +
  geom_boxplot(fill = "lightgreen") +
  labs(title = "Maths Marks by Department", x = "Department", y = "Maths")

# 3. Bar chart of students in each department
ggplot(students, aes(x = Department)) +
  geom_bar(fill = "orange") +
  labs(title = "Students in Each Department", x = "Department", y = "Count")

# 4. Scatterplot of Mathematics and Programming marks
ggplot(students, aes(x = Maths, y = Programming)) +
  geom_point(color = "red") +
  labs(title = "Maths vs Programming", x = "Maths", y = "Programming")

# 5. Five observations
# 1) Maths marks are between 60 and 95.
# 2) CS students have the highest Maths marks.
# 3) ENTC students have the lowest Maths marks.
# 4) CS and IT have 3 students each. ENTC has 2 students.
# 5) Students with high Maths marks also have high Programming marks
#    (positive relationship).


## Graph Question 3. Retail sales -------------------------------------------
# LIBRARY REQUIRED: ggplot2
library(ggplot2)

sales <- data.frame(
  Month = c("Jan", "Feb", "Mar", "Apr", "May", "Jun",
            "Jan", "Feb", "Mar", "Apr", "May", "Jun"),
  Category = c("Electronics", "Electronics", "Electronics",
               "Electronics", "Electronics", "Electronics",
               "Clothing", "Clothing", "Clothing",
               "Clothing", "Clothing", "Clothing"),
  Sales = c(45000, 52000, 48000, 60000, 65000, 70000,
            30000, 35000, 32000, 40000, 42000, 50000),
  Units = c(45, 52, 48, 60, 65, 70,
            60, 70, 64, 80, 84, 100)
)

# Set the month order. Without this R shows the months alphabetically.
sales$Month <- factor(sales$Month,
                      levels = c("Jan", "Feb", "Mar", "Apr", "May", "Jun"))

# 1. Line graph of monthly sales
ggplot(sales, aes(x = Month, y = Sales, color = Category, group = Category)) +
  geom_line() +
  geom_point() +
  labs(title = "Monthly Sales Trend", x = "Month", y = "Sales")

# 2. Bar chart of total sales by category
ggplot(sales, aes(x = Category, y = Sales, fill = Category)) +
  geom_col() +
  labs(title = "Total Sales by Category", x = "Category", y = "Total Sales")

# 3. Histogram of sales
ggplot(sales, aes(x = Sales)) +
  geom_histogram(bins = 5, fill = "skyblue", color = "black") +
  labs(title = "Distribution of Sales", x = "Sales", y = "Count")

# 4. Scatterplot of units and sales
ggplot(sales, aes(x = Units, y = Sales, color = Category)) +
  geom_point() +
  labs(title = "Units Sold vs Sales", x = "Units", y = "Sales")

# 5. Five observations
# 1) Sales of both categories increased from January to June.
# 2) There was a small fall in sales in March.
# 3) Electronics has higher total sales (340000) than Clothing (229000).
# 4) June had the highest sales for both categories.
# 5) In each category, sales increase as units sold increase.


## Graph Question 4. Healthcare data ----------------------------------------
# LIBRARY REQUIRED: ggplot2
library(ggplot2)

patients <- data.frame(
  Age = c(22, 25, 30, 35, 40, 45, 50, 55, 60, 65),
  Gender = c("Male", "Female", "Male", "Female", "Male",
             "Female", "Male", "Female", "Male", "Female"),
  BP = c(110, 115, 118, 125, 130, 135, 140, 145, 150, 155),
  Cholesterol = c(160, 170, 175, 180, 190, 195, 210, 220, 230, 245)
)

# 1. Histogram of ages
ggplot(patients, aes(x = Age)) +
  geom_histogram(bins = 5, fill = "skyblue", color = "black") +
  labs(title = "Distribution of Age", x = "Age", y = "Count")

# 2. Boxplot of blood pressure by gender
ggplot(patients, aes(x = Gender, y = BP)) +
  geom_boxplot(fill = "lightgreen") +
  labs(title = "Blood Pressure by Gender", x = "Gender", y = "BP")

# 3. Scatterplot of age and blood pressure
ggplot(patients, aes(x = Age, y = BP)) +
  geom_point(color = "red") +
  labs(title = "Age vs Blood Pressure", x = "Age", y = "BP")

# 4. Scatterplot of blood pressure and cholesterol
ggplot(patients, aes(x = BP, y = Cholesterol)) +
  geom_point(color = "blue") +
  labs(title = "BP vs Cholesterol", x = "BP", y = "Cholesterol")

# 5. Five observations
# 1) Patient ages are between 22 and 65 years.
# 2) Females have a slightly higher median BP (135) than males (130).
# 3) Blood pressure increases with age.
# 4) Cholesterol increases as blood pressure increases.
# 5) The oldest patient has the highest BP and cholesterol.


## Graph Theory. Which graph should be used? --------------------------------
# No code is needed for these questions.
#
# 1. Supermarket: amount spent and number of items purchased
#    Graph: SCATTERPLOT
#    Both variables are numeric. Each point is one customer. If the points go
#    upward, the relationship is positive. If they go downward, it is negative.
#    If there is no pattern, there is no relationship.
#
# 2. College: salaries of Computer, Mechanical and Civil students
#    Graph: BOXPLOT
#    It compares a numeric variable across groups. It shows the median salary,
#    Q1, Q3, the spread and the outliers of each department.
#
# 3. Company: quarterly revenue over five years
#    Graph: LINE GRAPH
#    The data is recorded over time. The direction of the line shows the trend.
#    Peaks repeating in the same quarter show a seasonal pattern. Sudden rises
#    and falls show fluctuations.
#
# 4. Insurance company: unusually high or low claims
#    Graph: BOXPLOT
#    Values below Q1 - 1.5*IQR or above Q3 + 1.5*IQR are shown as separate
#    points. These points are the outliers.
#
# 5. Company: employee experience and salary
#    Graph: SCATTERPLOT
#    Both variables are numeric. Experience is on the x-axis and salary on the
#    y-axis. If the points go upward, salary increases with experience.
#
# 6. School: marks of four sections
#    Graph: BOXPLOT
#    It shows the median, spread and outliers of each section. A smaller box
#    means the marks are more consistent.
#
# 7. Hospital: monthly patients for two years
#    Graph: LINE GRAPH
#    It shows whether the number of patients is increasing or decreasing, and
#    in which months the number is high every year.
#
# 8. Bank: loan amounts and unusually high loans
#    Graph: HISTOGRAM and BOXPLOT
#    The histogram shows the distribution of loan amounts. The boxplot shows
#    the unusually high loans as separate points.


# ============================================================================
# SECTION 4 : GENERAL STATISTICS AND TESTS ====
# ============================================================================
# No library is required for this section. All functions are in base R.
#
# WHICH TEST TO USE
# One mean with a fixed value       t.test(x, mu = value)
# Means of two different groups     t.test(group1, group2)
# Same group, before and after      t.test(before, after, paired = TRUE)
# One proportion                    prop.test(x, n, p = value, correct = FALSE)
# Two proportions                   prop.test(c(x1, x2), c(n1, n2), correct = FALSE)
# Categorical data (frequencies)    chisq.test(data)
#
# DECISION RULE
# p-value < 0.05   reject H0           (significant difference)
# p-value > 0.05   fail to reject H0   (no significant difference)


## Chapter 4 Q1. Mean, median and mode --------------------------------------
# Customer complaints over 12 days. Find the mean, median and mode.
# LIBRARY REQUIRED: none

complaints <- c(4, 6, 5, 8, 6, 7, 5, 9, 6, 4, 7, 11)

mean(complaints)                       # 6.5
median(complaints)                     # 6

# R has no direct function for mode, so we use table()
tab <- table(complaints)
names(which.max(tab))                  # 6


## Chapter 4 Q2. Quartiles, rank and percentile -----------------------------
# Marks of 10 students.
# LIBRARY REQUIRED: none

marks <- c(42, 55, 61, 48, 75, 68, 55, 82, 90, 73)

# a) Ascending order
sort(marks)                            # 42 48 55 55 61 68 73 75 82 90

# b) Q1, median and Q3
quantile(marks, probs = c(0.25, 0.50, 0.75))      # 55, 64.5, 74.5

# c) Rank of the student who scored 82
rank(marks)[marks == 82]               # 9 (lowest mark has rank 1)
rank(-marks)[marks == 82]              # 2 (highest mark has rank 1)

# d) 75th percentile
quantile(marks, 0.75)                  # 74.5
# Meaning: 75% of the students scored 74.5 or less.


## Chapter 4 Q3. Skewness ---------------------------------------------------
# Find the mean and median of both datasets. Which one is positively skewed?
# LIBRARY REQUIRED: none

A <- c(10, 12, 13, 14, 15, 16, 18)
B <- c(5, 7, 8, 9, 10, 11, 35)

# a) Mean and median
mean(A)        # 14
median(A)      # 14
mean(B)        # 12.14
median(B)      # 9

# b) Answer
# Dataset A: mean = median, so it is symmetrical.
# Dataset B: mean > median, so it is POSITIVELY SKEWED.
# The value 35 is very high and it increases the mean.


## Chapter 4 Q4. Covariance and correlation ---------------------------------
# Advertising expenditure (X) and weekly sales (Y) for five weeks.
# LIBRARY REQUIRED: none

# a) Create the data frame
data <- data.frame(
  Week = c(1, 2, 3, 4, 5),
  Advertising = c(2, 4, 5, 7, 8),
  Sales = c(10, 13, 15, 18, 20)
)
data

# b) Covariance
cov(data$Advertising, data$Sales)      # 9.45

# c) Correlation
cor(data$Advertising, data$Sales)      # 0.999

# d) Interpretation
# The value is positive and very close to +1, so there is a very strong
# positive relationship.

# e) Conclusion
# When advertising expenditure increases, weekly sales also increase.


## Chapter 4 Q5. One-sample t-test (battery life) ---------------------------
# A manufacturer claims the average battery life is 10 hours. Test the claim.
# LIBRARY REQUIRED: none

# a) H0: mean = 10
#    H1: mean is not equal to 10

# b) Test: One-sample t-test
#    Reason: the mean of one sample is compared with a fixed value.

# c) Code
battery <- c(9.5, 10.2, 9.8, 10.5, 9.7, 10.1, 9.6, 10.0)
t.test(battery, mu = 10)
# Output: t = -0.629, df = 7, p-value = 0.549

# d) Interpretation
# p = 0.549 > 0.05, so we fail to reject H0.
# The average battery life is not significantly different from 10 hours.


## Chapter 4 Q6. Independent two-sample t-test (teaching methods) -----------
# Do the mean scores of Method A and Method B differ?
# LIBRARY REQUIRED: none

# a) H0: mean of A = mean of B
#    H1: mean of A is not equal to mean of B

# b) Test: Independent two-sample t-test
#    Reason: the means of two different groups of students are compared.

# c) Code
method_A <- c(72, 75, 78, 74, 71, 77)
method_B <- c(80, 82, 79, 85, 81, 83)
t.test(method_A, method_B)
# Output: t = -5.033, df = 9.49, p-value = 0.0006

# d) Interpretation
# p = 0.0006 < 0.05, so we reject H0.
# The mean scores are significantly different. Method B (81.67) is better
# than Method A (74.50).


## Chapter 4 Q7. Paired t-test (training programme) -------------------------
# Does the training programme change the mean productivity score?
# LIBRARY REQUIRED: none

# a) A paired t-test is used because the same six employees are measured
#    before and after the training.

# b) H0: mean difference = 0
#    H1: mean difference is not equal to 0

# c) Code
before <- c(60, 62, 58, 65, 63, 61)
after  <- c(65, 66, 62, 70, 67, 64)
t.test(before, after, paired = TRUE)
# Output: t = -13.558, df = 5, p-value = 0.00004

# d) Interpretation
# p < 0.05, so we reject H0.
# Productivity changed significantly after training. The average score
# increased by 4.17.


## Chapter 4 Q8. One-proportion z-test (customer satisfaction) --------------
# 132 out of 200 customers are satisfied. Is the proportion greater than 60%?
# LIBRARY REQUIRED: none

# a) H0: p = 0.60
#    H1: p > 0.60

# b) Code
#    Write alternative = "greater" because the question says "greater than".
result <- prop.test(x = 132, n = 200, p = 0.60,
                    alternative = "greater", correct = FALSE)
result
# Output: X-squared = 3, p-value = 0.0416

sqrt(result$statistic)                 # z value = 1.732

# c) Conclusion
# p = 0.0416 < 0.05, so we reject H0.
# More than 60% of the customers are satisfied.


## Chapter 4 Q9. Two-proportion z-test (website designs) --------------------
# Design A: 120 conversions from 300. Design B: 150 conversions from 320.
# LIBRARY REQUIRED: none

# a) H0: proportion of A = proportion of B
#    H1: proportion of A is not equal to proportion of B

# b) Test: Two-proportion z-test
#    Reason: the proportions of two independent groups are compared.

# c) Code
result <- prop.test(x = c(120, 150), n = c(300, 320), correct = FALSE)
result
# Output: X-squared = 2.977, p-value = 0.0845

sqrt(result$statistic)                 # z value = 1.725 (without sign)

# d) Interpretation
# p = 0.0845 > 0.05, so we fail to reject H0.
# There is no significant difference between the two website designs.


## Chapter 4 Q10. Chi-square test of independence (learning mode) -----------
# Is learning mode associated with year of study?
# LIBRARY REQUIRED: none

# a) H0: learning mode and year of study are not associated
#    H1: learning mode and year of study are associated

# b) Test: Chi-square test of independence
#    Reason: both variables are categorical.

# c) Create the table (do not enter the totals)
data <- matrix(c(35, 25,
                 28, 32,
                 22, 38),
               nrow = 3, byrow = TRUE)
rownames(data) <- c("First Year", "Second Year", "Third Year")
colnames(data) <- c("Online", "Classroom")
data

result <- chisq.test(data)
result$expected                        # Online 28.33, Classroom 31.67

# d) Chi-square statistic, df and p-value
result
# Output: X-squared = 5.662, df = 2, p-value = 0.059

# e) Interpretation
# p = 0.059 > 0.05, so we fail to reject H0.
# Learning mode and year of study are not significantly associated.


## Chapter 4 Q11. Chi-square goodness of fit (cafe beverages) ---------------
# Do customers choose the four beverages equally?
# LIBRARY REQUIRED: none

# a) H0: all four beverages are preferred equally
#    H1: all four beverages are not preferred equally

# b) Test: Chi-square goodness of fit test
#    Reason: one categorical variable is compared with expected frequencies.

# c) Code (order: Tea, Coffee, Juice, Milkshake)
beverage <- c(36, 24, 30, 30)
result <- chisq.test(beverage)
result
# Output: X-squared = 2.4, df = 3, p-value = 0.494

result$expected                        # 30 30 30 30

# d) Interpretation
# p = 0.494 > 0.05, so we fail to reject H0.
# There is no significant difference in preference for the four beverages.


# ============================================================================
# SECTION 5 : ANOVA OR LINEAR REGRESSION (ATTEMPT ANY ONE) ====
# ============================================================================
# No library is required for this section.
# The data is read from the CSV files in the End term folder.
#
# ANOVA compares the means of three or more groups.
# One-way ANOVA:  aov(y ~ A)        one factor
# Two-way ANOVA:  aov(y ~ A * B)    two factors and their interaction
# Interaction: the effect of one factor depends on the other factor.
#
# 3.87e-15 means a number very close to 0. You can write p < 0.001.


## One-way ANOVA 1. ML model accuracy ---------------------------------------
# Is there a difference in the average accuracy of three ML algorithms?
# LIBRARY REQUIRED: none

# H0: mean accuracy of all three algorithms is equal
# H1: at least one mean is different

# Import the data
setwd("D:/Devi/Sri Balaji University/SEM 3/Statistic in R/End term")
data <- read.csv("OneWay_Dataset1_ML_Accuracy - OneWay_Dataset1_ML_Accuracy.csv")
data
data$Algorithm <- factor(data$Algorithm)
str(data)

# Mean of each group
tapply(data$Accuracy, data$Algorithm, mean)
# Output: Decision Tree 78.7, Random Forest 89.4, SVM 84.2

# One-way ANOVA
model <- aov(Accuracy ~ Algorithm, data = data)
summary(model)
# Output: F = 137.8, df = 2 and 27, p-value = 6.79e-15

# Interpretation
# p < 0.05, so we reject H0.
# There is a significant difference in accuracy between the algorithms.
# Random Forest has the highest average accuracy.


## One-way ANOVA 2. Training methods ----------------------------------------
# Does the training method affect employee performance?
# LIBRARY REQUIRED: none

# H0: mean performance of all three training methods is equal
# H1: at least one mean is different

# Import the data
setwd("D:/Devi/Sri Balaji University/SEM 3/Statistic in R/End term")
data <- read.csv("OneWay_Dataset2_Training_Methods - OneWay_Dataset2_Training_Methods.csv")
data
data$Training_Method <- factor(data$Training_Method)
str(data)

# Mean of each group
tapply(data$Performance_Score, data$Training_Method, mean)
# Output: Classroom 80.0, Hybrid 87.5, Online 70.0
help("aov")
# One-way ANOVA
model <- aov(Performance_Score ~ Training_Method, data = data)
summary(model)
# Output: F = 252.3, df = 2 and 27, p-value < 2e-16

# Interpretation
# p < 0.05, so we reject H0.
# Training method significantly affects employee performance.
# Hybrid training has the highest average score.


## One-way ANOVA 3. Data augmentation ---------------------------------------
# Does the augmentation technique affect the F1-score of the model?
# LIBRARY REQUIRED: none

# H0: mean F1-score of all three techniques is equal
# H1: at least one mean is different

# Import the data
setwd("D:/Devi/Sri Balaji University/SEM 3/Statistic in R/End term")
data <- read.csv("OneWay_Dataset3_Data_Augmentation - OneWay_Dataset3_Data_Augmentation.csv")
data
data$Augmentation <- factor(data$Augmentation)
str(data)

# Mean of each group
tapply(data$F1_Score, data$Augmentation, mean)
# Output: Cropping 0.778, Flipping 0.828, Rotation 0.728

# One-way ANOVA
model <- aov(F1_Score ~ Augmentation, data = data)
summary(model)
# Output: F = 144.2, df = 2 and 27, p-value = 3.87e-15

# Interpretation
# p < 0.05, so we reject H0.
# The augmentation technique significantly affects the F1-score.
# Flipping has the highest average F1-score.


## Two-way ANOVA 1. Algorithm and dataset size ------------------------------
# Do algorithm, dataset size or their interaction affect accuracy?
# LIBRARY REQUIRED: none

# H0A:  mean accuracy is equal for all three algorithms
# H0B:  mean accuracy is equal for Small and Large datasets
# H0AB: there is no interaction between algorithm and dataset size

# 1. Import the CSV file and inspect it
setwd("D:/Devi/Sri Balaji University/SEM 3/Statistic in R/End term")
data <- read.csv("Dataset1_ML_Accuracy - Dataset1_ML_Accuracy.csv")
data
data$Algorithm <- factor(data$Algorithm)
data$Dataset_Size <- factor(data$Dataset_Size)
str(data)
summary(data)

# 2. Two-way ANOVA with interaction
model <- aov(Accuracy ~ Algorithm * Dataset_Size, data = data)

# 3. F-statistic and p-value
summary(model)
# Output:
# Algorithm       F = 50.33    p = 2.59e-09
# Dataset_Size    F = 96.33    p = 7.07e-10
# Interaction     F = 2.33     p = 0.119

# 4. Which effects are significant at 0.05?
# Algorithm:     p < 0.05, significant       (reject H0A)
# Dataset_Size:  p < 0.05, significant       (reject H0B)
# Interaction:   p > 0.05, not significant   (fail to reject H0AB)

# 5. Conclusion
tapply(data$Accuracy, data$Algorithm, mean)
tapply(data$Accuracy, data$Dataset_Size, mean)
# Algorithm and dataset size both affect accuracy, but their interaction does
# not have a significant effect. Algorithm B has the highest average (86.0).
# Large datasets (85.67) give better accuracy than Small datasets (80.00).


## Two-way ANOVA 2. Training method and experience --------------------------
# Do training method, experience or their interaction affect performance?
# LIBRARY REQUIRED: none

# H0A:  mean score is equal for all three training methods
# H0B:  mean score is equal for Beginner and Experienced employees
# H0AB: there is no interaction between training method and experience

# 1. Import the CSV file and inspect it
setwd("D:/Devi/Sri Balaji University/SEM 3/Statistic in R/End term")
data <- read.csv("Dataset2_Training_Methods - Dataset2_Training_Methods.csv")
data$Training_Method <- factor(data$Training_Method)
data$Experience_Level <- factor(data$Experience_Level)
str(data)
summary(data)

# 2. Two-way ANOVA with interaction
model <- aov(Performance_Score ~ Training_Method * Experience_Level, data = data)

# 3. F-statistic and p-value
summary(model)
# Output:
# Training_Method    F = 144.33    p = 4.18e-14
# Experience_Level   F = 176.33    p = 1.49e-12
# Interaction        F = 0.33      p = 0.720

# 4. Which effects are significant at 0.05?
# Training_Method:   p < 0.05, significant       (reject H0A)
# Experience_Level:  p < 0.05, significant       (reject H0B)
# Interaction:       p > 0.05, not significant   (fail to reject H0AB)

# 5. Conclusion
tapply(data$Performance_Score, data$Training_Method, mean)
tapply(data$Performance_Score, data$Experience_Level, mean)
# Training method and experience both affect performance, but their interaction
# does not have a significant effect. Hybrid has the highest average (85.0).
# Experienced employees (83.00) score higher than Beginners (75.33).


## Two-way ANOVA 3. Augmentation and model architecture ---------------------
# Extra: the CSV is in the folder, but the practice PDF has no question on it.
# Do augmentation, model architecture or their interaction affect F1-score?
# LIBRARY REQUIRED: none

# H0A:  mean F1-score is equal for all three augmentation types
# H0B:  mean F1-score is equal for CNN and ResNet
# H0AB: there is no interaction between augmentation and architecture

# 1. Import the CSV file and inspect it
setwd("D:/Devi/Sri Balaji University/SEM 3/Statistic in R/End term")
data <- read.csv("Dataset3_Image_Classification - Dataset3_Image_Classification.csv")
data$Augmentation <- factor(data$Augmentation)
data$Model_Architecture <- factor(data$Model_Architecture)
str(data)
summary(data)

# 2. Two-way ANOVA with interaction
model <- aov(F1_Score ~ Augmentation * Model_Architecture, data = data)

# 3. F-statistic and p-value
summary(model)
# Output:
# Augmentation         F = 39.00     p = 2.88e-08
# Model_Architecture   F = 208.33    p = 2.50e-13
# Interaction          F = 0.33      p = 0.720

# 4. Which effects are significant at 0.05?
# Augmentation:        p < 0.05, significant       (reject H0A)
# Model_Architecture:  p < 0.05, significant       (reject H0B)
# Interaction:         p > 0.05, not significant   (fail to reject H0AB)

# 5. Conclusion
tapply(data$F1_Score, data$Augmentation, mean)
tapply(data$F1_Score, data$Model_Architecture, mean)
# Augmentation and architecture both affect the F1-score, but their interaction
# does not have a significant effect. Rotation has the highest average (0.810).
# ResNet (0.827) is better than CNN (0.743).


## Simple Linear Regression. Advertising and sales --------------------------
# Study how advertising expenditure (X) affects sales (Y).
# LIBRARY REQUIRED: none

# Import the data
setwd("D:/Devi/Sri Balaji University/SEM 3/Statistic in R/End term")
data <- read.csv("Simple_Linear_Regression - Simple_Linear_Regression.csv")
head(data)

# 1. Build the model
model <- lm(Sales ~ Advertising_Spend, data = data)
summary(model)

# Graph with the regression line
plot(data$Advertising_Spend, data$Sales,
     main = "Advertising vs Sales",
     xlab = "Advertising", ylab = "Sales")
abline(model, col = "red")

# 2. Regression equation
# Sales = 10.76 + 1.50 * Advertising_Spend

# 3. Slope
# The slope is 1.50. When advertising increases by 1 unit, sales increase by
# about 1.50 units.

# 4. R-squared
summary(model)$r.squared               # 0.9988
# Advertising explains 99.88% of the variation in sales.

# 5. Predict sales when advertising is 26
new_data <- data.frame(Advertising_Spend = 26)
predict(model, newdata = new_data)     # 49.84


## Multiple Linear Regression. Advertising, price and traffic ---------------
# Predict sales using advertising, product price and store traffic.
# LIBRARY REQUIRED: none

# Import the data
setwd("D:/Devi/Sri Balaji University/SEM 3/Statistic in R/End term")
data <- read.csv("Multiple_Linear_Regression - Multiple_Linear_Regression.csv")
head(data)

# 6. Build the model using all three variables
model <- lm(Sales ~ Advertising_Spend + Product_Price + Store_Traffic,
            data = data)
summary(model)

# Regression equation
# Sales = 5.52 + 0.86*Advertising_Spend - 0.12*Product_Price
#         + 0.14*Store_Traffic

# 7. Coefficients (when the other variables are kept constant)
# Advertising_Spend (0.86):  1 unit increase raises sales by 0.86.
#                            p = 0.024, significant.
# Product_Price (-0.12):     1 unit increase reduces sales by 0.12.
#                            p = 0.359, not significant.
# Store_Traffic (0.14):      1 unit increase raises sales by 0.14.
#                            p = 0.068, not significant.

# 8. R-squared and adjusted R-squared
summary(model)$r.squared               # 0.9985
summary(model)$adj.r.squared           # 0.9982
# R-squared never decreases when a new variable is added.
# Adjusted R-squared increases only if the new variable is useful.
# Here both are almost equal, so the model fits the data very well.

# Prediction (the price 42 and traffic 232 are assumed values)
new_data <- data.frame(Advertising_Spend = 26, Product_Price = 42,
                       Store_Traffic = 232)
predict(model, newdata = new_data)     # 55.01
#==================================================================================
#==================================================================================
# MULTIPLE LINEAR REGRESSION (MLR)
# Predict Sales using Advertising Spend, Product Price and Store Traffic
data <- read.csv("Multiple_Linear_Regression - Multiple_Linear_Regression.csv")
head(data)

# STEP 1: Display and Explore Dataset

head(data)
str(data)
summary(data)


# STEP 2: Train-Test Split (80:20)

# Set seed for reproducibility
set.seed(123)

# Total number of observations
n <- nrow(data)

# Randomly select 80% observations
train_index <- sample(1:n, size = 0.8 * n)

# Create training dataset
train_data <- data[train_index, ]

# Create testing dataset
test_data <- data[-train_index, ]

# Display datasets
print(train_data)
print(test_data)

# Check number of observations
cat("Training records:", nrow(train_data), "\n")
cat("Testing records:", nrow(test_data), "\n")


# STEP 3: Build Multiple Linear Regression Model

model <- lm(Sales ~ Advertising_Spend + Product_Price + Store_Traffic,
            data = train_data)

# Display model
print(model)

# Display model summary
summary(model)


# STEP 4: Interpret Regression Coefficients

# Coefficients, standard errors, t-values and p-values
summary(model)$coefficients

# Regression Equation:
# Sales = b0 + b1(Advertising_Spend) +
#         b2(Product_Price) + b3(Store_Traffic)

# Positive coefficient = Sales increase
# Negative coefficient = Sales decrease
# Interpretation assumes other variables remain constant


# STEP 5: R-squared and Adjusted R-squared

# R-squared
summary(model)$r.squared

# Adjusted R-squared
summary(model)$adj.r.squared


# STEP 6: Predict Sales Using Testing Data

# Predict sales
predicted <- predict(model, newdata = test_data)

# Compare actual and predicted sales
result <- data.frame(
  Actual_Sales = test_data$Sales,
  Predicted_Sales = predicted
)

print(result)


# STEP 7: Evaluate Model Performance

library(Metrics)

# Actual values
actual <- test_data$Sales

# Calculate metrics
MAE <- mae(actual, predicted)
MSE <- mse(actual, predicted)
RMSE <- rmse(actual, predicted)

# Display results
cat("MAE =", MAE, "\n")
cat("MSE =", MSE, "\n")
cat("RMSE =", RMSE, "\n")


# STEP 8: Predict Sales for New Data

# Create a new observation
new_data <- data.frame(
  Advertising_Spend = 15,
  Product_Price = 45,
  Store_Traffic = 170
)

# Predict sales
new_prediction <- predict(model, newdata = new_data)

# Display prediction
cat("Predicted Sales:", new_prediction, "\n")

# ============================================================================
# QUICK REVISION ====
# ============================================================================
# Answers of all tests
#
# Q5   One-sample t-test       t = -0.629     p = 0.549     Fail to reject H0
# Q6   Independent t-test      t = -5.033     p = 0.0006    Reject H0
# Q7   Paired t-test           t = -13.558    p = 0.00004   Reject H0
# Q8   One-proportion z-test   z = 1.732      p = 0.0416    Reject H0
# Q9   Two-proportion z-test   z = 1.725      p = 0.0845    Fail to reject H0
# Q10  Chi-sq independence     X2 = 5.662     p = 0.059     Fail to reject H0
# Q11  Chi-sq goodness of fit  X2 = 2.4       p = 0.494     Fail to reject H0
#
# How to write a test answer:
# 1. H0 and H1   2. Name of test and reason   3. R code
# 4. Test statistic and p-value   5. Compare p with 0.05   6. Conclusion
