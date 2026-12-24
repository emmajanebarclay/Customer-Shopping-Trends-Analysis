# Question 1
# Load the CSV file into RStudio and view the first six rows

# Clear all the data sets and variables from my RStudio
rm(list = ls())

# Load packages
library(tidyverse)

# Import data set
shopping_trends = read.csv(
  "C:/Users/emmab/OneDrive/Desktop/shopping_trends.csv",
  header = TRUE,
  stringsAsFactors = FALSE
)

# View the first six rows of the data set
head(shopping_trends)

# Keep the original data set to compare the data before and after cleaning
shopping_trends_raw = shopping_trends
original_rows = nrow(shopping_trends_raw)

# Question 2
# Identify the number of rows and columns, variable names, and data types
dim(shopping_trends)
names(shopping_trends)
str(shopping_trends)

# The data set contains 3,900 observations and 19 variables
# There are 4 numerical analytical variables: age, purchase amount, review rating and previous purchases
# Customer ID is an identifier rather than a numerical analytical variable
# The remaining 14 variables are categorical variables

# Question 3
# Check for missing values, duplicate records, inconsistent entries and unusual values

# Check for missing values in each column
colSums(is.na(shopping_trends))

# Calculate the total number of missing values
sum(is.na(shopping_trends))

# Check for duplicate records
sum(duplicated(shopping_trends))

# Check for duplicate customer IDs
sum(duplicated(shopping_trends$Customer.ID))

# Check for blank entries in character variables
sapply(shopping_trends, function(x) {
  if (is.character(x)) {
    sum(trimws(x) == "", na.rm = TRUE)
  } else {
    0
  }
})

# Check for inconsistent entries
summary(shopping_trends$Customer.ID)
summary(shopping_trends$Age)
unique(shopping_trends$Gender)
unique(shopping_trends$Item.Purchased)
unique(shopping_trends$Category)
summary(shopping_trends$Purchase.Amount..USD.)
unique(shopping_trends$Location)
unique(shopping_trends$Size)
unique(shopping_trends$Color)
unique(shopping_trends$Season)
summary(shopping_trends$Review.Rating)
unique(shopping_trends$Subscription.Status)
unique(shopping_trends$Payment.Method)
unique(shopping_trends$Shipping.Type)
unique(shopping_trends$Discount.Applied)
unique(shopping_trends$Promo.Code.Used)
summary(shopping_trends$Previous.Purchases)
unique(shopping_trends$Preferred.Payment.Method)
unique(shopping_trends$Frequency.of.Purchases)

# Check for potential numerical data entry errors
# Negative purchase amounts, non-positive ages, review ratings outside the assumed 0-5 scale and negative or non-integer previous purchases are identified for further review

potential_errors = shopping_trends %>%
  filter(Age <= 0 |
           Purchase.Amount..USD. < 0 |
           Review.Rating < 0 |
           Review.Rating > 5 |
           Previous.Purchases < 0 |
           Previous.Purchases %% 1 != 0)
potential_errors
nrow(potential_errors)

# Initial visualisations before data cleaning

# Create a box plot of customer ages before cleaning
boxplot(shopping_trends_raw$Age,
        main = "Customer Ages Before Cleaning",
        xlab = "Customers", ylab = "Age (Years)", col = "pink")

# Create a box plot of purchase amounts before cleaning
boxplot(shopping_trends_raw$Purchase.Amount..USD.,
        main = "Purchase Amounts Before Cleaning",
        xlab = "Customers", ylab = "Purchase Amount (USD)", col = "pink")

# Create a box plot of review ratings before cleaning
boxplot(shopping_trends_raw$Review.Rating,
        main = "Review Ratings Before Cleaning",
        xlab = "Customers", ylab = "Review Rating", col = "pink")

# Create a box plot of previous purchases before cleaning
boxplot(shopping_trends_raw$Previous.Purchases,
        main = "Previous Purchases Before Cleaning",
        xlab = "Customers", ylab = "Previous Purchases", col = "pink")

# Calculate the frequency of each original purchase frequency category
frequency_before = shopping_trends_raw %>%
  count(Frequency.of.Purchases, name = "Count") %>%
  mutate(Percentage = round(Count / sum(Count) * 100, 2))
print(frequency_before)

# Create a bar chart showing purchase frequency before cleaning
ggplot(frequency_before, aes(x = Frequency.of.Purchases, y = Count)) +
  geom_col(fill = "pink", color = "deeppink") +
  geom_text(aes(label = Count), vjust = -0.4) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(title = "Purchase Frequency Before Cleaning", x = "Purchase Frequency", y = "Customer Count") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Create a histogram of purchase amounts before cleaning
ggplot(shopping_trends_raw, aes(x = Purchase.Amount..USD.)) +
  geom_histogram(binwidth = 10, fill = "pink", color = "deeppink") +
  labs(title = "Purchase Amounts Before Cleaning", x = "Purchase Amount (USD)", y = "Frequency") +
  theme_minimal()

# Create a histogram of customer ages before cleaning
ggplot(shopping_trends_raw, aes(x = Age)) +
  geom_histogram(binwidth = 5, fill = "pink", color = "deeppink") +
  labs(title = "Customer Ages Before Cleaning", x = "Age", y = "Frequency") +
  theme_minimal()

# No missing values, duplicate records, blank entries or potential numerical data entry errors were identified
# Two categorical inconsistencies were identified in the original purchase frequency variable
# Every 3 Months and Quarterly describe the same time frame, so they will be combined into one category called Quarterly
# Fortnightly and Bi-Weekly both refer to once every two weeks, so they will be combined into one category called Bi-Weekly

# Question 4
# Handle missing values, remove duplicate records, correct inconsistent entries and identify potential data entry errors

# Remove unnecessary white space and convert blank character entries into missing values
shopping_trends = shopping_trends %>%
  mutate(across(where(is.character), ~ na_if(trimws(.x), "")))

# Calculate the number of incomplete observations
missing_rows = sum(!complete.cases(shopping_trends))
missing_rows

# Remove incomplete observations
shopping_trends = na.omit(shopping_trends)

# Calculate the number of duplicate records
duplicate_rows = sum(duplicated(shopping_trends))
duplicate_rows

# Remove duplicate records
shopping_trends = shopping_trends[!duplicated(shopping_trends), ]

# Preserve the data set immediately before category recoding
frequency_pre_recode = shopping_trends

# Calculate the number of observations in the original purchase frequency categories
every_three_months_count = sum(shopping_trends$Frequency.of.Purchases == "Every 3 Months")
quarterly_before_count = sum(shopping_trends$Frequency.of.Purchases == "Quarterly")
fortnightly_count = sum(shopping_trends$Frequency.of.Purchases == "Fortnightly")
biweekly_before_count = sum(shopping_trends$Frequency.of.Purchases == "Bi-Weekly")

# Correct inconsistent entries by combining Every 3 Months and Quarterly
shopping_trends$Frequency.of.Purchases[
  shopping_trends$Frequency.of.Purchases == "Every 3 Months"
] = "Quarterly"

# Correct inconsistent entries by combining Fortnightly and Bi-Weekly
shopping_trends$Frequency.of.Purchases[
  shopping_trends$Frequency.of.Purchases == "Fortnightly"
] = "Bi-Weekly"

# Verify that the inconsistencies have been corrected
unique(shopping_trends$Frequency.of.Purchases)

# Calculate the number and percentage of observations recoded
total_recoded = every_three_months_count + fortnightly_count
total_recoded
recoded_percentage = total_recoded / nrow(shopping_trends) * 100
recoded_percentage

# Calculate the number of observations in the combined categories
quarterly_after_count = sum(shopping_trends$Frequency.of.Purchases == "Quarterly")
biweekly_after_count = sum(shopping_trends$Frequency.of.Purchases == "Bi-Weekly")

# Create a table showing the effect of combining the purchase frequency categories
recoding_summary = data.frame(
  Original_Category = c("Every 3 Months", "Fortnightly"),
  Combined_With = c("Quarterly", "Bi-Weekly"),
  Original_Count = c(every_three_months_count, fortnightly_count),
  Existing_Category_Count = c(quarterly_before_count, biweekly_before_count),
  Final_Combined_Count = c(quarterly_after_count, biweekly_after_count)
)
print(recoding_summary)

# Check numerical variables for unusual values after cleaning
summary(shopping_trends$Age)
summary(shopping_trends$Purchase.Amount..USD.)
summary(shopping_trends$Review.Rating)
summary(shopping_trends$Previous.Purchases)

# Verify the number of rows and columns after cleaning
dim(shopping_trends)

# Verify that there are no missing values or duplicate records
colSums(is.na(shopping_trends))
sum(duplicated(shopping_trends))
sum(duplicated(shopping_trends$Customer.ID))

# Visualisations after data cleaning

# Create a frequency table after correcting inconsistent entries
frequency_after = shopping_trends %>%
  count(Frequency.of.Purchases, name = "Count") %>%
  mutate(Percentage = round(Count / sum(Count) * 100, 2))
print(frequency_after)

# Create a bar chart showing purchase frequency after cleaning
ggplot(frequency_after, aes(x = Frequency.of.Purchases, y = Count)) +
  geom_col(fill = "pink", color = "deeppink") +
  geom_text(aes(label = Count), vjust = -0.4) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(title = "Purchase Frequency After Cleaning", x = "Purchase Frequency", y = "Customer Count") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Combine the before-and-after purchase frequency data
frequency_comparison = bind_rows(
  frequency_pre_recode %>%
    transmute(Frequency = Frequency.of.Purchases, Stage = "Before Cleaning"),
  shopping_trends %>%
    transmute(Frequency = Frequency.of.Purchases, Stage = "After Cleaning")
) %>%
  count(Stage, Frequency, name = "Count") %>%
  complete(Stage, Frequency, fill = list(Count = 0)) %>%
  mutate(Stage = factor(Stage, levels = c("Before Cleaning", "After Cleaning")))
print(frequency_comparison)

# Create a combined before-and-after visualisation using the same axis scales
ggplot(frequency_comparison, aes(x = Frequency, y = Count)) +
  geom_col(fill = "pink", color = "deeppink") +
  geom_text(aes(label = Count), vjust = -0.3, size = 3) +
  facet_wrap(~ Stage, ncol = 1) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(title = "Purchase Frequency Before and After Cleaning", x = "Purchase Frequency", y = "Customer Count") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Create a before-and-after comparison of purchase amounts
purchase_comparison = bind_rows(
  shopping_trends_raw %>%
    transmute(Purchase_Amount = Purchase.Amount..USD., Stage = "Before Cleaning"),
  shopping_trends %>%
    transmute(Purchase_Amount = Purchase.Amount..USD., Stage = "After Cleaning")
) %>%
  mutate(Stage = factor(Stage, levels = c("Before Cleaning", "After Cleaning")))

# Compare purchase amount histograms before and after cleaning
ggplot(purchase_comparison, aes(x = Purchase_Amount)) +
  geom_histogram(binwidth = 10, fill = "pink", color = "deeppink") +
  facet_wrap(~ Stage, ncol = 1) +
  labs(title = "Purchase Amounts Before and After Cleaning", x = "Purchase Amount (USD)", y = "Frequency") +
  theme_minimal()

# Compare purchase amount box plots before and after cleaning
ggplot(purchase_comparison, aes(x = Stage, y = Purchase_Amount)) +
  geom_boxplot(fill = "pink") +
  labs(title = "Purchase Amount Distributions Before and After Cleaning", x = "Data Cleaning Stage", y = "Purchase Amount (USD)") +
  theme_minimal()

# Data cleaning summary

# Create a table comparing the data set before and after cleaning
cleaning_summary = data.frame(
  Stage = c("Before Cleaning", "After Cleaning"),
  Observations = c(nrow(shopping_trends_raw), nrow(shopping_trends)),
  Variables = c(ncol(shopping_trends_raw), ncol(shopping_trends)),
  Missing_Values = c(sum(is.na(shopping_trends_raw)), sum(is.na(shopping_trends))),
  Duplicate_Records = c(sum(duplicated(shopping_trends_raw)), sum(duplicated(shopping_trends))),
  Purchase_Frequency_Categories = c(
    n_distinct(shopping_trends_raw$Frequency.of.Purchases),
    n_distinct(shopping_trends$Frequency.of.Purchases)
  )
)
print(cleaning_summary)

# Calculate the number of observations removed and the percentage retained
rows_removed = original_rows - nrow(shopping_trends)
rows_removed
retained_percentage = nrow(shopping_trends) / original_rows * 100
retained_percentage

# Verify that combining the categories did not remove any observations
stopifnot(nrow(frequency_pre_recode) == nrow(shopping_trends))

# All 3,900 original observations were retained after cleaning
# No missing values or duplicate records needed to be removed
# A total of 1,126 observations (28.87%) were re coded
# Every 3 Months and Quarterly were combined, resulting in 1,147 quarterly customers
# Fortnightly and Bi-Weekly were combined, resulting in 1,089 bi-weekly customers
# The number of purchase frequency categories decreased from 7 to 5
# The numerical purchase amount distributions remained unchanged after cleaning

# Question 5
# Convert variables into appropriate formats, such as numeric, character, date or factor, as needed

# Convert Customer ID into a character variable because it is an identifier rather than a numerical analytical measurement
shopping_trends$Customer.ID = as.character(shopping_trends$Customer.ID)

# Convert categorical variables into factors so R recognises them as distinct groups for analysis and visualisation
shopping_trends$Gender = as.factor(shopping_trends$Gender)
shopping_trends$Item.Purchased = as.factor(shopping_trends$Item.Purchased)
shopping_trends$Category = as.factor(shopping_trends$Category)
shopping_trends$Location = as.factor(shopping_trends$Location)
shopping_trends$Size = as.factor(shopping_trends$Size)
shopping_trends$Color = as.factor(shopping_trends$Color)
shopping_trends$Season = as.factor(shopping_trends$Season)
shopping_trends$Subscription.Status = as.factor(shopping_trends$Subscription.Status)
shopping_trends$Payment.Method = as.factor(shopping_trends$Payment.Method)
shopping_trends$Shipping.Type = as.factor(shopping_trends$Shipping.Type)
shopping_trends$Discount.Applied = as.factor(shopping_trends$Discount.Applied)
shopping_trends$Promo.Code.Used = as.factor(shopping_trends$Promo.Code.Used)
shopping_trends$Preferred.Payment.Method = as.factor(shopping_trends$Preferred.Payment.Method)
shopping_trends$Frequency.of.Purchases = as.factor(shopping_trends$Frequency.of.Purchases)

# Verify that the variables have been converted correctly
str(shopping_trends)

# The 14 original categorical variables have been converted into factors
# Customer ID has been converted into a character identifier
# The 4 numerical analytical variables remain numeric

# Question 6
# Perform data wrangling by renaming columns, selecting relevant variables, filtering observations, arranging records and creating new variables

# Rename columns to make them easier to understand and use
shopping_trends = shopping_trends %>%
  rename(Customer_ID = Customer.ID,
         Item_Purchased = Item.Purchased,
         Purchase_Amount = Purchase.Amount..USD.,
         Review_Rating = Review.Rating,
         Subscription_Status = Subscription.Status,
         Payment_Method = Payment.Method,
         Shipping_Type = Shipping.Type,
         Discount_Applied = Discount.Applied,
         Promo_Code_Used = Promo.Code.Used,
         Previous_Purchases = Previous.Purchases,
         Preferred_Payment_Method = Preferred.Payment.Method,
         Frequency_of_Purchases = Frequency.of.Purchases)

# Verify that the columns have been renamed correctly
names(shopping_trends)

# Select variables relevant to analysing customer shopping and spending patterns
shopping_trends_selected = shopping_trends %>%
  select(Customer_ID, Age, Gender, Category, Purchase_Amount,
         Review_Rating, Previous_Purchases, Subscription_Status)
head(shopping_trends_selected)

# Filter customers with subscriptions so their shopping behaviour can be analysed separately
subscribed_customers = shopping_trends %>%
  filter(Subscription_Status == "Yes")
nrow(subscribed_customers)

# Filter customers with purchase amounts above $80
high_spending = shopping_trends %>%
  filter(Purchase_Amount > 80)
nrow(high_spending)

# Arrange purchase amounts from highest to lowest
shopping_trends_sorted = shopping_trends %>%
  arrange(desc(Purchase_Amount))
head(shopping_trends_sorted)

# Create a new variable to identify purchases above $80
# I selected $80 because purchase amounts range from $20 to $100, allowing me to compare customers towards the higher end of the spending range with customers who spent $80 or less
shopping_trends = shopping_trends %>%
  mutate(High_Spending = factor(ifelse(Purchase_Amount > 80, "Yes", "No")))

# Calculate the number and percentage of customers in each spending group
table(shopping_trends$High_Spending)
prop.table(table(shopping_trends$High_Spending)) * 100

# Verify the dimensions after creating the new variable
dim(shopping_trends)

# The data set now contains 3,900 observations and 20 variables
# A total of 978 customers (25.08%) spent more than $80

# Visualisations before data aggregation

# Create a scatter plot showing individual purchase amounts across product categories before aggregation
ggplot(shopping_trends, aes(x = Category, y = Purchase_Amount)) +
  geom_point(color = "deeppink", alpha = 0.2) +
  labs(title = "Individual Purchase Amounts Before Aggregation", x = "Product Category", y = "Purchase Amount (USD)") +
  theme_minimal()

# The standard scatter plot contains overlapping data points because customers have similar or identical purchase amounts within each category
# Create a jittered scatter plot to reduce overlapping data points and improve the visibility of individual customer observations
# Points are spread slightly horizontally without changing the actual purchase amounts or underlying data
ggplot(shopping_trends, aes(x = Category, y = Purchase_Amount)) +
  geom_jitter(width = 0.2, height = 0, alpha = 0.2, color = "deeppink") +
  labs(title = "Jitter Plot of Purchase Amounts Before Aggregation", x = "Product Category", y = "Purchase Amount (USD)") +
  theme_minimal()

# Data aggregation

# Aggregate individual purchase amounts by product category
# Grouping observations allows category-level spending patterns to be examined more efficiently
category_summary = shopping_trends %>%
  group_by(Category) %>%
  summarise(
    Count = n(),
    Mean = mean(Purchase_Amount),
    Median = median(Purchase_Amount),
    Minimum = min(Purchase_Amount),
    Maximum = max(Purchase_Amount),
    SD = sd(Purchase_Amount),
    Total = sum(Purchase_Amount),
    .groups = "drop"
  ) %>%
  arrange(desc(Mean))

# Calculate each category's percentage of observations and total spending
category_summary = category_summary %>%
  mutate(
    Customer_Percentage = round(Count / sum(Count) * 100, 2),
    Spending_Percentage = round(Total / sum(Total) * 100, 2)
  )
print(category_summary, width = Inf)

# Compare the number of observations before and after aggregation
aggregation_summary = data.frame(
  Stage = c("Before Aggregation", "After Aggregation"),
  Rows = c(nrow(shopping_trends), nrow(category_summary))
)
print(aggregation_summary)

# Verify that all individual observations are represented in the aggregated table
sum(category_summary$Count)
stopifnot(sum(category_summary$Count) == nrow(shopping_trends))

# Visualisations after data aggregation

# Create a bar chart showing mean purchase amount by category
ggplot(category_summary, aes(x = reorder(Category, Mean), y = Mean)) +
  geom_col(fill = "pink", color = "deeppink") +
  geom_text(aes(label = sprintf("$%.2f", Mean)), vjust = -0.4) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(title = "Mean Purchase Amount After Aggregation", x = "Product Category", y = "Mean Purchase Amount (USD)") +
  theme_minimal()

# Create a bar chart showing total spending by category
ggplot(category_summary, aes(x = reorder(Category, Total), y = Total)) +
  geom_col(fill = "pink", color = "deeppink") +
  geom_text(aes(label = paste0("$", format(Total, big.mark = ",", trim = TRUE))), vjust = -0.4, size = 3.5) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(title = "Total Recorded Spending by Product Category", x = "Product Category", y = "Total Purchase Amount (USD)") +
  theme_minimal()

# Data aggregation summarised 3,900 individual observations into four product categories without changing the original data set
# Footwear had the highest mean purchase amount ($60.26), followed by Clothing ($60.03), Accessories ($59.84) and Outerwear ($57.17)
# Clothing had the highest total spending ($104,264) and the largest number of customers (1,737)
# Total spending reflects both customer counts and individual purchase amounts

# Question 7
# Calculate the mean, median, minimum, maximum and other descriptive statistics for numerical variables

# Calculate the mean for numerical variables
mean(shopping_trends$Age)
mean(shopping_trends$Purchase_Amount)
mean(shopping_trends$Review_Rating)
mean(shopping_trends$Previous_Purchases)

# Calculate the median for numerical variables
median(shopping_trends$Age)
median(shopping_trends$Purchase_Amount)
median(shopping_trends$Review_Rating)
median(shopping_trends$Previous_Purchases)

# Calculate the minimum values
min(shopping_trends$Age)
min(shopping_trends$Purchase_Amount)
min(shopping_trends$Review_Rating)
min(shopping_trends$Previous_Purchases)

# Calculate the maximum values
max(shopping_trends$Age)
max(shopping_trends$Purchase_Amount)
max(shopping_trends$Review_Rating)
max(shopping_trends$Previous_Purchases)

# Calculate the standard deviation for numerical variables
sd(shopping_trends$Age)
sd(shopping_trends$Purchase_Amount)
sd(shopping_trends$Review_Rating)
sd(shopping_trends$Previous_Purchases)

# Identify the numerical analytical variables, excluding Customer ID
numerical_variables = c("Age", "Purchase_Amount", "Review_Rating", "Previous_Purchases")

# Create a consolidated descriptive statistics table
descriptive_statistics = shopping_trends %>%
  select(all_of(numerical_variables)) %>%
  pivot_longer(cols = everything(), names_to = "Variable", values_to = "Value") %>%
  group_by(Variable) %>%
  summarise(
    N = n(),
    Mean = mean(Value),
    Median = median(Value),
    Minimum = min(Value),
    Maximum = max(Value),
    Range = max(Value) - min(Value),
    SD = sd(Value),
    Variance = var(Value),
    Q1 = quantile(Value, 0.25),
    Q3 = quantile(Value, 0.75),
    IQR = IQR(Value),
    .groups = "drop"
  )
print(descriptive_statistics, width = Inf)

# The mean customer age was 44.07 years and the median was 44 years
# The mean purchase amount was $59.76 and the median purchase amount was $60
# The mean review rating was 3.75 and the mean number of previous purchases was 25.35
# Purchase amounts ranged from $20 to $100, while customer ages ranged from 18 to 70 years

# Question 8
# Analyse numerical variables using histograms to examine distributions and box plots to identify potential outliers

# Create a histogram showing the distribution of customer ages
ggplot(shopping_trends, aes(x = Age)) +
  geom_histogram(binwidth = 5, fill = "pink", color = "deeppink") +
  labs(title = "Distribution of Customer Ages", x = "Age", y = "Frequency") +
  theme_minimal()

# Create a histogram showing the distribution of purchase amounts
ggplot(shopping_trends, aes(x = Purchase_Amount)) +
  geom_histogram(binwidth = 10, fill = "pink", color = "deeppink") +
  labs(title = "Distribution of Purchase Amounts After Cleaning", x = "Purchase Amount (USD)", y = "Frequency") +
  theme_minimal()

# Create a histogram showing the distribution of review ratings
ggplot(shopping_trends, aes(x = Review_Rating)) +
  geom_histogram(binwidth = 0.5, fill = "pink", color = "deeppink") +
  labs(title = "Distribution of Review Ratings", x = "Review Rating", y = "Frequency") +
  theme_minimal()

# Create a histogram showing the distribution of previous purchases
ggplot(shopping_trends, aes(x = Previous_Purchases)) +
  geom_histogram(binwidth = 5, fill = "pink", color = "deeppink") +
  labs(title = "Distribution of Previous Purchases", x = "Previous Purchases", y = "Frequency") +
  theme_minimal()

# Create a box plot to identify potential outliers in customer ages
ggplot(shopping_trends, aes(y = Age)) +
  geom_boxplot(fill = "pink") +
  labs(title = "Boxplot of Customer Ages", y = "Age") +
  theme_minimal()

# Create a box plot to identify potential outliers in purchase amounts
ggplot(shopping_trends, aes(y = Purchase_Amount)) +
  geom_boxplot(fill = "pink") +
  labs(title = "Boxplot of Purchase Amounts", y = "Purchase Amount (USD)") +
  theme_minimal()

# Create a box plot to identify potential outliers in review ratings
ggplot(shopping_trends, aes(y = Review_Rating)) +
  geom_boxplot(fill = "pink") +
  labs(title = "Boxplot of Review Ratings", y = "Review Rating") +
  theme_minimal()

# Create a box plot to identify potential outliers in previous purchases
ggplot(shopping_trends, aes(y = Previous_Purchases)) +
  geom_boxplot(fill = "pink") +
  labs(title = "Boxplot of Previous Purchases", y = "Previous Purchases") +
  theme_minimal()

# Additional numerical analysis

# Calculate the number of statistical outliers in each numerical variable
outlier_summary = data.frame(
  Variable = numerical_variables,
  Outlier_Count = sapply(
    shopping_trends[numerical_variables],
    function(x) length(boxplot.stats(x)$out)
  )
)
print(outlier_summary)

# Calculate the lower and upper outlier boundaries using the 1.5 times interquartile range method
outlier_boundaries = descriptive_statistics %>%
  select(Variable, Q1, Q3, IQR) %>%
  mutate(
    Lower_Boundary = Q1 - 1.5 * IQR,
    Upper_Boundary = Q3 + 1.5 * IQR
  )
print(outlier_boundaries, width = Inf)

# Calculate the frequency of each purchase amount
purchase_amount_frequency = shopping_trends %>%
  count(Purchase_Amount, name = "Count") %>%
  arrange(desc(Count))
head(purchase_amount_frequency, 10)

# Calculate the frequency of each customer age
age_frequency = shopping_trends %>%
  count(Age, name = "Count") %>%
  arrange(desc(Count))
head(age_frequency, 10)

# Calculate the frequency of each review rating
rating_frequency = shopping_trends %>%
  count(Review_Rating, name = "Count") %>%
  arrange(desc(Count))
head(rating_frequency, 10)

# No statistical outliers were identified in any of the four numerical variables using the box plot rule
# The most frequent purchase amounts were $32, $36 and $94, with 62 observations each
# The most frequent customer age was 69, with 88 observations
# The most frequent review rating was 3.4, with 182 observations

# Question 9
# Analyse categorical variables by creating frequency tables and bar charts to identify the most common categories

# Create frequency tables for categorical variables
table(shopping_trends$Gender)
table(shopping_trends$Item_Purchased)
table(shopping_trends$Category)
table(shopping_trends$Location)
table(shopping_trends$Size)
table(shopping_trends$Color)
table(shopping_trends$Season)
table(shopping_trends$Subscription_Status)
table(shopping_trends$Payment_Method)
table(shopping_trends$Shipping_Type)
table(shopping_trends$Discount_Applied)
table(shopping_trends$Promo_Code_Used)
table(shopping_trends$Preferred_Payment_Method)
table(shopping_trends$Frequency_of_Purchases)
table(shopping_trends$High_Spending)

# Calculate percentages for categorical variables
prop.table(table(shopping_trends$Gender)) * 100
prop.table(table(shopping_trends$Item_Purchased)) * 100
prop.table(table(shopping_trends$Category)) * 100
prop.table(table(shopping_trends$Location)) * 100
prop.table(table(shopping_trends$Size)) * 100
prop.table(table(shopping_trends$Color)) * 100
prop.table(table(shopping_trends$Season)) * 100
prop.table(table(shopping_trends$Subscription_Status)) * 100
prop.table(table(shopping_trends$Payment_Method)) * 100
prop.table(table(shopping_trends$Shipping_Type)) * 100
prop.table(table(shopping_trends$Discount_Applied)) * 100
prop.table(table(shopping_trends$Promo_Code_Used)) * 100
prop.table(table(shopping_trends$Preferred_Payment_Method)) * 100
prop.table(table(shopping_trends$Frequency_of_Purchases)) * 100
prop.table(table(shopping_trends$High_Spending)) * 100

# Create a bar chart showing the distribution of gender
ggplot(shopping_trends, aes(x = Gender)) +
  geom_bar(fill = "pink") +
  labs(title = "Distribution of Gender", x = "Gender", y = "Frequency") +
  theme_minimal()

# Create a bar chart showing the distribution of product categories
ggplot(shopping_trends, aes(x = Category)) +
  geom_bar(fill = "pink") +
  labs(title = "Distribution of Product Categories", x = "Category", y = "Frequency") +
  theme_minimal()

# Create a bar chart showing the distribution of customer locations
ggplot(shopping_trends, aes(x = Location)) +
  geom_bar(fill = "pink") +
  labs(title = "Distribution of Customer Locations", x = "Location", y = "Frequency") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, hjust = 1))

# Create a bar chart showing the distribution of product sizes
ggplot(shopping_trends, aes(x = Size)) +
  geom_bar(fill = "pink") +
  labs(title = "Distribution of Product Sizes", x = "Size", y = "Frequency") +
  theme_minimal()

# Create a bar chart showing the distribution of product colours
ggplot(shopping_trends, aes(x = Color)) +
  geom_bar(fill = "pink") +
  labs(title = "Distribution of Product Colours", x = "Colour", y = "Frequency") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, hjust = 1))

# Create a bar chart showing the distribution of purchases by season
ggplot(shopping_trends, aes(x = Season)) +
  geom_bar(fill = "pink") +
  labs(title = "Distribution of Purchases by Season", x = "Season", y = "Frequency") +
  theme_minimal()

# Create a bar chart showing the distribution of subscription status
ggplot(shopping_trends, aes(x = Subscription_Status)) +
  geom_bar(fill = "pink") +
  labs(title = "Distribution of Subscription Status", x = "Subscription Status", y = "Frequency") +
  theme_minimal()

# Create a bar chart showing the distribution of payment methods
ggplot(shopping_trends, aes(x = Payment_Method)) +
  geom_bar(fill = "pink") +
  labs(title = "Distribution of Payment Methods", x = "Payment Method", y = "Frequency") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Create a bar chart showing the distribution of shipping types
ggplot(shopping_trends, aes(x = Shipping_Type)) +
  geom_bar(fill = "pink") +
  labs(title = "Distribution of Shipping Types", x = "Shipping Type", y = "Frequency") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Create a bar chart showing whether discounts were applied
ggplot(shopping_trends, aes(x = Discount_Applied)) +
  geom_bar(fill = "pink") +
  labs(title = "Distribution of Discounts Applied", x = "Discount Applied", y = "Frequency") +
  theme_minimal()

# Create a bar chart showing preferred payment methods
ggplot(shopping_trends, aes(x = Preferred_Payment_Method)) +
  geom_bar(fill = "pink") +
  labs(title = "Distribution of Preferred Payment Methods", x = "Preferred Payment Method", y = "Frequency") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Create a bar chart showing purchase frequency
ggplot(shopping_trends, aes(x = Frequency_of_Purchases)) +
  geom_bar(fill = "pink") +
  labs(title = "Distribution of Purchase Frequency", x = "Frequency of Purchases", y = "Frequency") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Create a bar chart showing purchase amounts above $80
ggplot(shopping_trends, aes(x = High_Spending)) +
  geom_bar(fill = "pink") +
  labs(title = "Distribution of Purchase Amounts Above $80", x = "Purchase Amount Above $80", y = "Frequency") +
  theme_minimal()

# Additional categorical analysis

# Identify the ten most frequently purchased items
top_items = shopping_trends %>%
  count(Item_Purchased, name = "Count") %>%
  mutate(Percentage = round(Count / sum(Count) * 100, 2)) %>%
  arrange(desc(Count)) %>%
  slice_head(n = 10)
print(top_items)

# Create a bar chart showing the ten most frequently purchased items
ggplot(top_items, aes(x = reorder(Item_Purchased, Count), y = Count)) +
  geom_col(fill = "pink", color = "deeppink") +
  geom_text(aes(label = Count), hjust = -0.2) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  coord_flip() +
  labs(title = "Top 10 Most Frequently Purchased Items", x = "Item Purchased", y = "Customer Count") +
  theme_minimal()

# Compare discount application and promotional code usage
table(shopping_trends$Discount_Applied, shopping_trends$Promo_Code_Used)

# Calculate row percentages for discount application and promotional code usage
prop.table(
  table(shopping_trends$Discount_Applied, shopping_trends$Promo_Code_Used),
  margin = 1
) * 100

# Male customers accounted for 68% of observations and female customers accounted for 32%
# Clothing was the most frequently purchased category, with 1,737 observations (44.54%)
# Blouse, Jewelry and Pants were tied as the most frequently purchased items, with 171 observations each
# Medium was the most frequently purchased size, accounting for 45% of observations
# A total of 27% of customers had subscriptions, while 73% did not
# A total of 43% of customers received discounts, while 57% did not
# Quarterly was the most common purchase frequency after cleaning, accounting for 29.41% of customers
# Purchases were distributed relatively evenly across the four seasons
# Discount application and promotional code usage matched for all 3,900 observations

# Question 10
# Analyse relationships between numerical variables using scatter plots, correlation analysis and linear regression

# Scatter plots with linear regression lines

# Create a scatter plot showing the relationship between customer age and purchase amount
ggplot(shopping_trends, aes(x = Age, y = Purchase_Amount)) +
  geom_point(color = "pink", alpha = 0.3) +
  geom_smooth(method = "lm", formula = y ~ x, se = TRUE, color = "deeppink") +
  labs(title = "Age vs Purchase Amount", x = "Age", y = "Purchase Amount (USD)") +
  theme_minimal()

# Create a scatter plot showing the relationship between review rating and purchase amount
ggplot(shopping_trends, aes(x = Review_Rating, y = Purchase_Amount)) +
  geom_point(color = "pink", alpha = 0.3) +
  geom_smooth(method = "lm", formula = y ~ x, se = TRUE, color = "deeppink") +
  labs(title = "Review Rating vs Purchase Amount", x = "Review Rating", y = "Purchase Amount (USD)") +
  theme_minimal()

# Create a scatter plot showing the relationship between previous purchases and purchase amount
ggplot(shopping_trends, aes(x = Previous_Purchases, y = Purchase_Amount)) +
  geom_point(color = "pink", alpha = 0.3) +
  geom_smooth(method = "lm", formula = y ~ x, se = TRUE, color = "deeppink") +
  labs(title = "Previous Purchases vs Purchase Amount", x = "Previous Purchases", y = "Purchase Amount (USD)") +
  theme_minimal()

# Create a scatter plot showing the relationship between customer age and previous purchases
ggplot(shopping_trends, aes(x = Age, y = Previous_Purchases)) +
  geom_point(color = "pink", alpha = 0.3) +
  geom_smooth(method = "lm", formula = y ~ x, se = TRUE, color = "deeppink") +
  labs(title = "Age vs Previous Purchases", x = "Age", y = "Previous Purchases") +
  theme_minimal()

# Create a scatter plot showing the relationship between customer age and review rating
ggplot(shopping_trends, aes(x = Age, y = Review_Rating)) +
  geom_point(color = "pink", alpha = 0.3) +
  geom_smooth(method = "lm", formula = y ~ x, se = TRUE, color = "deeppink") +
  labs(title = "Age vs Review Rating", x = "Age", y = "Review Rating") +
  theme_minimal()

# Create a scatter plot showing the relationship between previous purchases and review rating
ggplot(shopping_trends, aes(x = Previous_Purchases, y = Review_Rating)) +
  geom_point(color = "pink", alpha = 0.3) +
  geom_smooth(method = "lm", formula = y ~ x, se = TRUE, color = "deeppink") +
  labs(title = "Previous Purchases vs Review Rating", x = "Previous Purchases", y = "Review Rating") +
  theme_minimal()

# The regression lines represent the estimated linear relationships between numerical variables
# The shaded areas represent the 95% confidence intervals for the estimated mean response

# Correlation analysis

# Calculate the correlation between age and purchase amount
cor(shopping_trends$Age, shopping_trends$Purchase_Amount)

# Calculate the correlation between review rating and purchase amount
cor(shopping_trends$Review_Rating, shopping_trends$Purchase_Amount)

# Calculate the correlation between previous purchases and purchase amount
cor(shopping_trends$Previous_Purchases, shopping_trends$Purchase_Amount)

# Calculate the correlation between age and previous purchases
cor(shopping_trends$Age, shopping_trends$Previous_Purchases)

# Calculate the correlation between age and review rating
cor(shopping_trends$Age, shopping_trends$Review_Rating)

# Calculate the correlation between previous purchases and review rating
cor(shopping_trends$Previous_Purchases, shopping_trends$Review_Rating)

# Pearson correlation coefficients range from -1 to +1.
# Positive coefficients indicate positive linear relationships, while negative coefficients indicate negative linear relationships.
# Coefficients close to zero indicate weak or no linear relationship.

# Correlation matrix

# Select the four numerical analytical variables, excluding Customer ID
numerical_data = shopping_trends %>%
  select(Age, Purchase_Amount, Review_Rating, Previous_Purchases)

# Calculate the Pearson correlation matrix
correlation_matrix = cor(numerical_data, method = "pearson")
print(correlation_matrix)

# Display the correlation matrix rounded to three decimal places
round(correlation_matrix, 3)

# Correlation heat map

# Convert the correlation matrix into a data frame for visualisation
correlation_data = as.data.frame(as.table(correlation_matrix))

# Rename the columns
names(correlation_data) = c("Variable_1", "Variable_2", "Correlation")

# Create a correlation heat map for numerical variables
# Deep pink represents stronger positive correlations.
# White represents stronger negative correlations.
# Pink represents correlations close to zero.
# The colour scale is fixed between -1 and +1.
ggplot(correlation_data, aes(x = Variable_1, y = Variable_2, fill = Correlation)) +
  geom_tile(color = "white") +
  geom_text(aes(label = sprintf("%.3f", Correlation)), size = 4) +
  scale_fill_gradient2(
    low = "white",
    mid = "pink",
    high = "deeppink",
    midpoint = 0,
    limits = c(-1, 1)
  ) +
  coord_equal() +
  labs(title = "Pearson Correlation Heatmap", x = NULL, y = NULL, fill = "Correlation") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# The correlation heat map shows that all six numerical relationships have correlation coefficients close to zero
# The strongest correlation was between Age and Previous_Purchases (r = 0.040), although this was still a very weak positive relationship
# The weakest correlation was between Review_Rating and Previous_Purchases (r = 0.004), indicating almost no linear relationship
# Review_Rating had the strongest correlation with Purchase_Amount (r = 0.031), followed by Age (r = -0.010) and Previous_Purchases (r = 0.008), when ranked by absolute correlation
# Overall, none of the numerical variables had a strong linear relationship with one another

# Linear regression analysis
# Purchase Amount is the dependent variable because customer spending is the primary outcome of this analysis
# Age, Review Rating and Previous Purchases are examined separately as independent variables in three simple linear regression models

# Regression Model 1
# Age and purchase amount

# Fit a simple linear regression model
model_age = lm(Purchase_Amount ~ Age, data = shopping_trends)

# Display the regression results
summary(model_age)

# Calculate the 95% confidence interval
confint(model_age)

# Regression interpretation:
# The slope is -0.01623, indicating that for each additional year of customer age, the predicted purchase amount decreases by approximately $0.016 (1.6 cents)
# The negative slope indicates a very weak negative relationship between customer age and purchase amount
# The R-squared value is 0.0001087, meaning customer age explains approximately 0.011% of the variation in purchase amount
# The adjusted R-squared value is -0.0001479, indicating that including customer age does not improve the model's ability to explain purchase amounts after adjusting for model complexity
# The p-value is 0.5152, which is greater than the 0.05 significance level. Therefore, the relationship between customer age and purchase amount is not statistically significant
# The 95% confidence interval for the slope ranges from -0.06514 to 0.03267 and includes zero
# The correlation coefficient of -0.01042 further confirms a very weak negative linear relationship

# Regression Model 2
# Review rating and purchase amount

# Fit a simple linear regression model
model_rating = lm(Purchase_Amount ~ Review_Rating, data = shopping_trends)

# Display the regression results
summary(model_rating)

# Calculate the 95% confidence interval
confint(model_rating)

# Regression interpretation:
# The slope is 1.017756, indicating that for each one-point increase in review rating, the predicted purchase amount increases by approximately $1.02
# The positive slope indicates a very weak positive relationship between review rating and purchase amount
# The R-squared value is 0.0009472, meaning review rating explains approximately 0.095% of the variation in purchase amount
# The adjusted R-squared value is 0.0006909, indicating that including review rating provides very little improvement in the model
# The p-value is 0.05463, which is slightly greater than the 0.05 significance level. Therefore, the relationship is not statistically significant at the 5% level
# The 95% confidence interval for the slope ranges from -0.02022 to 2.05574 and includes zero
# The correlation coefficient of 0.03078 further confirms a very weak positive linear relationship

# Regression Model 3
# Previous purchases and purchase amount

# Fit a simple linear regression model
model_previous = lm(Purchase_Amount ~ Previous_Purchases, data = shopping_trends)

# Display the regression results
summary(model_previous)

# Calculate the 95% confidence interval
confint(model_previous)

# Regression interpretation:
# The slope is 0.01322, indicating that for each additional previous purchase, the predicted purchase amount increases by approximately $0.013 (1.3 cents)
# The positive slope indicates a very weak positive relationship between previous purchases and purchase amount
# The R-squared value is 0.00006502, meaning previous purchases explain approximately 0.0065% of the variation in purchase amount
# The adjusted R-squared value is -0.0001915, indicating that including previous purchases does not improve the model's ability to explain purchase amounts after adjusting for model complexity
# The p-value is 0.6146784, which is greater than the 0.05 significance level. Therefore, the relationship is not statistically significant
# The 95% confidence interval for the slope ranges from -0.03826 to 0.06470 and includes zero
# The correlation coefficient of 0.008063 further confirms almost no linear relationship between the two variables

# Regression results summary

# Create a consolidated regression summary table to compare the statistical results of all three linear regression models
regression_results = data.frame(
  Predictor = c("Age", "Review_Rating", "Previous_Purchases"),
  N = c(nobs(model_age), nobs(model_rating), nobs(model_previous)),
  Intercept = unname(c(coef(model_age)[1], coef(model_rating)[1], coef(model_previous)[1])),
  Slope = unname(c(coef(model_age)[2], coef(model_rating)[2], coef(model_previous)[2])),
  Pearson_r = unname(correlation_matrix[c("Age", "Review_Rating", "Previous_Purchases"), "Purchase_Amount"]),
  R_squared = c(summary(model_age)$r.squared, summary(model_rating)$r.squared, summary(model_previous)$r.squared),
  Adjusted_R_squared = c(summary(model_age)$adj.r.squared, summary(model_rating)$adj.r.squared, summary(model_previous)$adj.r.squared),
  P_value = c(summary(model_age)$coefficients[2, 4], summary(model_rating)$coefficients[2, 4], summary(model_previous)$coefficients[2, 4]),
  CI_lower = c(confint(model_age)[2, 1], confint(model_rating)[2, 1], confint(model_previous)[2, 1]),
  CI_upper = c(confint(model_age)[2, 2], confint(model_rating)[2, 2], confint(model_previous)[2, 2])
)

# Calculate the percentage of variation explained and identify statistically significant relationships
regression_results = regression_results %>%
  mutate(
    Variation_Explained_Percentage = R_squared * 100,
    Significant = ifelse(P_value < 0.05, "Yes", "No")
  ) %>%
  arrange(desc(R_squared))
print(regression_results)

# Create a bar chart comparing the percentage of spending variation explained by each regression model
ggplot(regression_results, aes(x = reorder(Predictor, Variation_Explained_Percentage), y = Variation_Explained_Percentage)) +
  geom_col(fill = "pink", color = "deeppink") +
  geom_text(aes(label = sprintf("%.3f%%", Variation_Explained_Percentage)), vjust = -0.4) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.2))) +
  labs(title = "Percentage of Purchase Amount Variation Explained", x = "Independent Variable", y = "Variation Explained (%)") +
  theme_minimal()

# Comparison of regression models:
# All three regression models were based on 3,900 observations.
# Review rating was the strongest individual predictor of purchase amount, explaining approximately 0.0947% of spending variation
# Age was the second strongest predictor, explaining approximately 0.0109% of spending variation
# Previous purchases was the weakest predictor, explaining approximately 0.0065% of spending variation
# All three regression models explained less than 0.1% of the variation in purchase amount, indicating very limited explanatory power
# All three p-values were greater than 0.05: age = 0.5152, review rating = 0.0546 and previous purchases = 0.6147
# None of the three relationships were statistically significant at the 5% significance level
# All three 95% confidence intervals for the slopes included zero
# The intercepts have limited practical meaning because zero falls outside the observed range of all three independent variables
# Overall, age, review rating and previous purchases individually are not useful linear predictors of customer purchase amounts within this data set
# These regression results do not establish causation

# Residual plots

# Residuals are the differences between actual and predicted purchase amounts and they help identify curved patterns or changes in the spread of residuals

# Create a residual plot for the age regression model
plot(model_age, which = 1, col = "deeppink", main = "Age Regression Model")

# Create a residual plot for the review rating regression model
plot(model_rating, which = 1, col = "deeppink", main = "Review Rating Regression Model")

# Create a residual plot for the previous purchases regression model
plot(model_previous, which = 1, col = "deeppink", main = "Previous Purchases Regression Model")

# Residual plots alone cannot confirm that all regression assumptions have been satisfied.

# Question 11
# Compare groups using appropriate visualisations to identify differences across categorical variables

# Compare purchase amounts across product categories
ggplot(shopping_trends, aes(x = Category, y = Purchase_Amount)) +
  geom_boxplot(fill = "pink") +
  labs(title = "Purchase Amounts by Product Category", x = "Product Category", y = "Purchase Amount (USD)") +
  theme_minimal()

# Compare previous purchases across product categories
ggplot(shopping_trends, aes(x = Category, y = Previous_Purchases)) +
  geom_boxplot(fill = "pink") +
  labs(title = "Previous Purchases by Product Category", x = "Product Category", y = "Previous Purchases") +
  theme_minimal()

# Compare purchase amounts across gender
ggplot(shopping_trends, aes(x = Gender, y = Purchase_Amount)) +
  geom_boxplot(fill = "pink") +
  labs(title = "Purchase Amounts by Gender", x = "Gender", y = "Purchase Amount (USD)") +
  theme_minimal()

# Compare purchase amounts across seasons
ggplot(shopping_trends, aes(x = Season, y = Purchase_Amount)) +
  geom_boxplot(fill = "pink") +
  labs(title = "Purchase Amounts by Season", x = "Season", y = "Purchase Amount (USD)") +
  theme_minimal()

# Compare purchase amounts across subscription status
ggplot(shopping_trends, aes(x = Subscription_Status, y = Purchase_Amount)) +
  geom_boxplot(fill = "pink") +
  labs(title = "Purchase Amounts by Subscription Status", x = "Subscription Status", y = "Purchase Amount (USD)") +
  theme_minimal()

# Compare previous purchases across subscription status
ggplot(shopping_trends, aes(x = Subscription_Status, y = Previous_Purchases)) +
  geom_boxplot(fill = "pink") +
  labs(title = "Previous Purchases by Subscription Status", x = "Subscription Status", y = "Previous Purchases") +
  theme_minimal()

# Compare review ratings across subscription status
ggplot(shopping_trends, aes(x = Subscription_Status, y = Review_Rating)) +
  geom_boxplot(fill = "pink") +
  labs(title = "Review Ratings by Subscription Status", x = "Subscription Status", y = "Review Rating") +
  theme_minimal()

# Compare purchase amounts based on whether discounts were applied
ggplot(shopping_trends, aes(x = Discount_Applied, y = Purchase_Amount)) +
  geom_boxplot(fill = "pink") +
  labs(title = "Purchase Amounts by Discount Applied", x = "Discount Applied", y = "Purchase Amount (USD)") +
  theme_minimal()

# Compare purchase amounts across purchase frequency
ggplot(shopping_trends, aes(x = Frequency_of_Purchases, y = Purchase_Amount)) +
  geom_boxplot(fill = "pink") +
  labs(title = "Purchase Amounts by Purchase Frequency", x = "Frequency of Purchases", y = "Purchase Amount (USD)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Compare purchase amounts across shipping types
ggplot(shopping_trends, aes(x = Shipping_Type, y = Purchase_Amount)) +
  geom_boxplot(fill = "pink") +
  labs(title = "Purchase Amounts by Shipping Type", x = "Shipping Type", y = "Purchase Amount (USD)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Calculate descriptive statistics for group comparisons

# Calculate descriptive statistics across gender
gender_summary = shopping_trends %>%
  group_by(Gender) %>%
  summarise(
    Count = n(),
    Mean = mean(Purchase_Amount),
    Median = median(Purchase_Amount),
    SD = sd(Purchase_Amount),
    IQR = IQR(Purchase_Amount),
    .groups = "drop"
  )
print(gender_summary)

# Calculate descriptive statistics across seasons
season_summary = shopping_trends %>%
  group_by(Season) %>%
  summarise(
    Count = n(),
    Mean = mean(Purchase_Amount),
    Median = median(Purchase_Amount),
    SD = sd(Purchase_Amount),
    IQR = IQR(Purchase_Amount),
    Total = sum(Purchase_Amount),
    .groups = "drop"
  ) %>%
  arrange(desc(Mean))
print(season_summary)

# Calculate descriptive statistics across subscription status
subscription_summary = shopping_trends %>%
  group_by(Subscription_Status) %>%
  summarise(
    Count = n(),
    Mean_Purchase_Amount = mean(Purchase_Amount),
    Median_Purchase_Amount = median(Purchase_Amount),
    SD_Purchase_Amount = sd(Purchase_Amount),
    Mean_Previous_Purchases = mean(Previous_Purchases),
    Median_Previous_Purchases = median(Previous_Purchases),
    Mean_Review_Rating = mean(Review_Rating),
    .groups = "drop"
  )
print(subscription_summary, width = Inf)

# Calculate descriptive statistics across discount application
discount_summary = shopping_trends %>%
  group_by(Discount_Applied) %>%
  summarise(
    Count = n(),
    Mean = mean(Purchase_Amount),
    Median = median(Purchase_Amount),
    SD = sd(Purchase_Amount),
    IQR = IQR(Purchase_Amount),
    .groups = "drop"
  )
print(discount_summary)

# Promotional code usage is not analysed separately because it contains the same responses as discount application.

# Calculate descriptive statistics across purchase frequency
purchase_frequency_summary = shopping_trends %>%
  group_by(Frequency_of_Purchases) %>%
  summarise(
    Count = n(),
    Mean = mean(Purchase_Amount),
    Median = median(Purchase_Amount),
    SD = sd(Purchase_Amount),
    IQR = IQR(Purchase_Amount),
    Mean_Previous_Purchases = mean(Previous_Purchases),
    .groups = "drop"
  ) %>%
  arrange(desc(Mean))
print(purchase_frequency_summary, width = Inf)

# Calculate descriptive statistics across shipping types
shipping_summary = shopping_trends %>%
  group_by(Shipping_Type) %>%
  summarise(
    Count = n(),
    Mean = mean(Purchase_Amount),
    Median = median(Purchase_Amount),
    SD = sd(Purchase_Amount),
    .groups = "drop"
  ) %>%
  arrange(desc(Mean))
print(shipping_summary)

# High-spending customer analysis

# Compare high-spending and non-high-spending customers
high_spending_comparison = shopping_trends %>%
  group_by(High_Spending) %>%
  summarise(
    Count = n(),
    Mean_Age = mean(Age),
    Mean_Purchase_Amount = mean(Purchase_Amount),
    Mean_Review_Rating = mean(Review_Rating),
    Mean_Previous_Purchases = mean(Previous_Purchases),
    .groups = "drop"
  )
print(high_spending_comparison, width = Inf)

# Compare the proportion of high-spending customers within each product category
high_spending_summary = shopping_trends %>%
  group_by(Category) %>%
  summarise(
    Total_Customers = n(),
    High_Spending_Count = sum(High_Spending == "Yes"),
    High_Spending_Percentage = round(High_Spending_Count / Total_Customers * 100, 2),
    .groups = "drop"
  ) %>%
  arrange(desc(High_Spending_Percentage))
print(high_spending_summary)

# Create a bar chart showing the percentage of high-spending customers within each product category
ggplot(high_spending_summary, aes(x = reorder(Category, High_Spending_Percentage), y = High_Spending_Percentage)) +
  geom_col(fill = "pink", color = "deeppink") +
  geom_text(aes(label = paste0(High_Spending_Percentage, "%")), vjust = -0.4) +
  scale_y_continuous(limits = c(0, 100)) +
  labs(title = "High-Spending Customers by Product Category", x = "Product Category", y = "High-Spending Customers (%)") +
  theme_minimal()

# Compare high-spending percentages across subscription status
high_spending_subscription = shopping_trends %>%
  group_by(Subscription_Status) %>%
  summarise(
    Total_Customers = n(),
    High_Spending_Count = sum(High_Spending == "Yes"),
    High_Spending_Percentage = round(High_Spending_Count / Total_Customers * 100, 2),
    .groups = "drop"
  )
print(high_spending_subscription)

# Compare high-spending percentages across discount status
high_spending_discount = shopping_trends %>%
  group_by(Discount_Applied) %>%
  summarise(
    Total_Customers = n(),
    High_Spending_Count = sum(High_Spending == "Yes"),
    High_Spending_Percentage = round(High_Spending_Count / Total_Customers * 100, 2),
    .groups = "drop"
  )
print(high_spending_discount)

# Group comparison interpretation:
# Footwear had the highest average purchase amount ($60.26), while Outerwear had the lowest ($57.17)
# Female customers spent slightly more on average (approximately $60.20) than male customers (approximately $59.50)
# Both gender groups had the same median purchase amount of $60
# Fall had the highest average purchase amount (approximately $61.60), while Summer had the lowest (approximately $58.40)
# Non-subscribed customers spent slightly more on average (approximately $59.90) than subscribed customers (approximately $59.50)
# Subscribed customers had a higher average number of previous purchases (26.1) than non-subscribed customers (25.1)
# Customers who did not receive a discount spent slightly more on average (approximately $60.10) than customers who received a discount (approximately $59.30)
# Discount application and promotional code usage contained identical responses within this data set
# Customers who purchased annually had the highest average purchase amount (approximately $60.20), while weekly customers had the lowest (approximately $59.00)
# Customers using 2-Day Shipping had the highest average purchase amount (approximately $60.70), while customers using Standard Shipping had the lowest (approximately $58.50)
# A total of 978 customers (25.08%) were classified as high-spending customers because they spent above $80
# High-spending customers spent an average of approximately $90.60, compared to $49.50 for non-high-spending customers
# High-spending and non-high-spending customers had similar average ages, review ratings and previous purchase counts
# The percentage of high-spending customers was relatively consistent across the four product categories, ranging from approximately 24.1% to 25.6%
# Overall, average purchase amounts were relatively consistent across the categorical groups examined
# These differences are descriptive and do not establish causation or statistical significance