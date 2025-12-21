install.packages("ggplot2")
library(ggplot2)

install.packages("dplyr")
library(dplyr)

install.packages("reshape2")
library(reshape2)

install.packages("plotly")
library(plotly)

install.packages("tidyr")
library(tidyr)

# Question 1: Load the dataset + structure + summary

setwd("C:/Users/hp/Downloads")
data <- read.csv("Food_Nutrition_Dataset.csv")

# Display structure
str(data)

# Summary statistics
summary(data)

# Question 2: Check missing values per column + bar chart

# Count missing values for each column
missing_counts <- colSums(is.na(data))
print(missing_counts)

columns <- names(missing_counts)

# Horizontal bar plot (reference style)
barplot(
  missing_counts,
  names.arg = columns,
  horiz = TRUE,
  xlab = "Number of Missing Values",
  main = "Missing Values per Column",
  las = 1,            # Make labels horizontal
  cex.names = 0.8,    # Control label size
  col = rainbow(length(missing_counts))
)

data_clean <- na.omit(data)

# Check result
colSums(is.na(data_clean))

# Question 3: Count unique food categories + bar chart

# Count unique food categories
num_unique_categories <- length(unique(data_clean$category))
print(paste("Number of unique food categories:", num_unique_categories))

# Count foods per category
category_counts <- table(data_clean$category)

# Convert to dataframe
category_df <- as.data.frame(category_counts)
colnames(category_df) <- c("Category", "Count")

# Prepare vectors for barplot
sales <- category_df$Count
states <- category_df$Category

ggplot(category_df, aes(x = Category, y = Count)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  coord_flip() +
  labs(
    title = "Frequency of Foods per Category",
    x = "Food Category",
    y = "Count"
  ) +
  theme_minimal() +
  theme(
    axis.text.y = element_text(size = 8),
    plot.title = element_text(hjust = 0.5)
  )

# Question 4: Top 10 foods with the highest calories

top10_calories <- data_clean[order(data_clean$calories, decreasing = TRUE)[1:10], ]
print(top10_calories)

# Question 5: Average calories, protein, carbs, fat per category

numeric_data <- data_clean[, c("calories", "protein", "carbs", "fat")]

# Find all unique categories
categories <- unique(data_clean$category)

# For each category, calculate the average of each numeric column
avg_calories <- tapply(data_clean$calories, data_clean$category, mean, na.rm = TRUE)
avg_protein  <- tapply(data_clean$protein, data_clean$category, mean, na.rm = TRUE)
avg_carbs    <- tapply(data_clean$carbs, data_clean$category, mean, na.rm = TRUE)
avg_fat      <- tapply(data_clean$fat, data_clean$category, mean, na.rm = TRUE)

# Combine all the averages into a single data frame
avg_data <- data.frame(
  category = names(avg_calories),
  calories = as.numeric(avg_calories),
  protein = as.numeric(avg_protein),
  carbs = as.numeric(avg_carbs),
  fat = as.numeric(avg_fat)
)

# View the result
print(avg_data)

# Question 6: Create a histogram of calories for all foods.

# Create histogram with custom axis limits and manual x-axis labels
hist(data_clean$calories,
     main = "Histogram of Calories for All Foods",
     xlab = "Calories", 
     ylab = "Frequency",
     col = "lightblue",
     border = "black",
     breaks = 50, # increase number of bins to 50
     ylim = c(0, 50), # limit y-axis to 0–50
     xaxt = "n" # remove default x-axis
)
axis(1, at = seq(0, 1500, by = 100)) # Add custom x-axis

# Question 7: Plot a boxplot of calories grouped by category.
par(mar = c(15, 5, 4, 6))  
# Draw boxplot grouped by category (remove default axis labels)
boxplot(calories ~ category,
        data = data,
        main = "Boxplot of Calories by Category",
        xlab = NA, # remove default x-label
        ylab = NA, # remove default y-label
        col = "lightblue",
        cex.axis = 0.5, # shrink axis text
        las = 2) # rotate x-axis labels vertically

# Add custom y-axis label closer to axis
mtext("Calories", side = 2, line = 3)
# Add custom x-axis label further below long labels
mtext("Food Category", side = 1, line = 10)

# Question 8: Create a scatter plot of calories vs protein, color-coded by category.

categories <- levels(as.factor(data$category))
num_cat <- length(categories)
# Generate unique colors for each category
colors <- rainbow(num_cat)
# Assign color to each point based on category
category_colors <- colors[as.factor(data$category)]

#Plot scatter plot
plot(
  data_clean$calories,
  data_clean$protein,
  col = category_colors,
  pch = 16,
  main = "Scatter Plot of Calories vs Protein",
  xlab = "Calories",
  ylab = "Protein (g)"
)
# Add legend
legend(
  "center",
  legend = categories,
  col = colors,
  pch = 16,
  cex = 0.55, # shrink text size
  pt.cex = 0.6, # shrink point size
  y.intersp = 0.20 # reduce vertical spacing
)

# Question 9: Generate correlation heatmap for numeric columns

# Select numeric columns
num_col <- data_clean[sapply(data_clean, is.numeric)]

# Calculate correlation matrix (pairwise complete observations)
cor_data <- round(cor(num_col, use = "pairwise.complete.obs"), 2)

# Define colors for correlation values
col_palette <- colorRampPalette(c("purple", "white", "red"))(20)

# Plot the heatmap
image(
  1:ncol(cor_data), 1:ncol(cor_data), cor_data,
  col = col_palette,
  axes = FALSE,
  xlab = "", ylab = "",
  main = "Correlation Heatmap"
)

# Add axis labels
axis(1, at = 1:ncol(cor_data), labels = colnames(cor_data), las = 2, cex.axis=0.7)
axis(2, at = 1:ncol(cor_data), labels = colnames(cor_data), las = 2, cex.axis=0.7)

# Add correlation coefficients on tiles
for (i in 1:ncol(cor_data)) {
  for (j in 1:ncol(cor_data)) {
    text(i, j, cor_data[j, i], cex = 0.8)
  }
}

# Question 10: Top 10 categories by average vitamin C

# Calculate average vitamin C per category 
avg_vitC <- tapply(data_clean$vitamin_c, data_clean$category, mean, na.rm = TRUE)

# Convert to data frame
category_avg <- data.frame(
  category = names(avg_vitC),
  avg_vitC = as.numeric(avg_vitC)
)

# Order by descending average vitamin C and select top 10
top10 <- category_avg[order(category_avg$avg_vitC, decreasing = TRUE), ][1:10, ]
par(mar = c(5, 12, 4, 2)) 

# Plot horizontal bar chart
barplot(
  top10$avg_vitC,
  names.arg = top10$category,
  horiz = TRUE,
  col = rainbow(10),
  las = 1,              # horizontal axis labels
  main = "Top 10 Categories by Average Vitamin C",
  xlab = "Average Vitamin C",
  cex.names = 0.45       # adjust font size for category names
)

# Question 11: Foods with extremely high fat content (above 95th percentile) + visualization

fat_95 <- quantile(data_clean$fat, probs = 0.95, na.rm = TRUE)

# Filter rows where fat is above 95th percentile
high_fat <- data_clean[data_clean$fat > fat_95, ]

# Sort by fat descending for better bar order
high_fat <- high_fat[order(high_fat$fat, decreasing = TRUE), ]

par(mar = c(5, 10, 4, 2))
# Create horizontal bar plot
barplot(
  high_fat$fat,
  names.arg = high_fat$food_name,
  horiz = TRUE,
  col = "blue",
  las = 1,                  # horizontal axis labels
  main = "Extremely High-Fat Foods (Above 95th Percentile)",
  xlab = "Fat Content",
  cex.names = 0.55         # smaller font for food name
)

# Question 12: Compare the distribution of carbs across three selected categories + violin plot

selected_categories <- c("Fast Foods", "Fruit drinks", "Meat mixed dishes")

# Filter data and remove missing carb values
subset <- data_clean %>%
  filter(category %in% selected_categories) %>%
  filter(!is.na(carbs))

# Violin plot with median and quartiles
ggplot(subset, aes(x = category, y = carbs, fill = category)) +
  geom_violin(trim = FALSE, alpha = 0.7) +
  geom_boxplot(width = 0.12, fill = "white", outlier.shape = NA) +
  labs(
    title = "Distribution of Carbohydrate Content Across Selected Food Categories",
    x = "Food Category",
    y = "Carbohydrates (g)"
  ) +
  theme_minimal() +
  theme(
    legend.position = "none",
    plot.title = element_text(hjust = 0.5),
    axis.text.x = element_text(size = 10)
  )

# Question 13: Create a stacked bar chart showing total calories contributed by each category.

macro_calories <- data_clean %>%
  mutate(
    cal_protein = protein * 4,
    cal_carbs   = carbs * 4,
    cal_fat     = fat * 9
  )
macro_by_category <- macro_calories %>%
  group_by(category) %>%
  summarise(
    Protein = sum(cal_protein, na.rm = TRUE),
    Carbohydrates = sum(cal_carbs, na.rm = TRUE),
    Fat = sum(cal_fat, na.rm = TRUE)
  )
macro_long <- macro_by_category %>%
  pivot_longer(
    cols = c(Protein, Carbohydrates, Fat),
    names_to = "macronutrient",
    values_to = "calories"
  )
macro_long$category <- factor(
  macro_long$category,
  levels = macro_by_category$category[
    order(rowSums(macro_by_category[, -1]))
  ]
)
ggplot(macro_long, aes(
  x = category,
  y = calories,
  fill = macronutrient
)) +
  geom_bar(stat = "identity") +
  coord_flip() +
  labs(
    title = "Total Calories by Food Category and Macronutrient",
    x = "Food Category",
    y = "Total Calories",
    fill = "Macronutrient"
  ) +
  theme_minimal()

# Question 14:  Plot a density curve for protein content across all foods

ggplot(data_clean, aes(x = protein)) +
  geom_density(fill = "skyblue", alpha = 0.4) +
  labs(
    title = "Density Curve of Protein Content Across Foods",
    x = "Protein (grams)",
    y = "Density"
  ) +
  theme_minimal()

# Question 15: Create a bubble chart where bubble size represents iron content, and axes are calories vs carbs.

ggplot(data_clean, aes(x = calories, y = carbs, size = iron)) +
  geom_point(alpha = 0.5, color = "steelblue") +
  scale_size_continuous(range = c(2, 12)) +   # adjust bubble size
  labs(
    title = "Bubble Chart of Calories vs Carbs",
    x = "Calories",
    y = "Carbohydrates (g)",
    size = "Iron (mg)"
  ) +
  theme_minimal()

# Question 16: Nutrient Ratio Analysis

# Question 16 a: Calculate the protein-to-calorie ratio for each food item.

data_clean$protein_calorie_ratio <- data_clean$protein*4 / data_clean$calories
print(data_clean$protein_calorie_ratio)

# Question 16 b: Identify the top 10 foods with the highest ratio.

# Order data by protein_calorie_ratio descending
data_ordered <- data_clean[order(data_clean$protein_calorie_ratio, decreasing = TRUE), ]

# Select the top 10 rows
top10_ratio <- data_ordered[1:10, ]

# Print the result
print(top10_ratio)


# Question 16 c: Visualize these top foods using a horizontal bar chart.

ggplot(top10_ratio, aes(x = reorder(food_name, protein_calorie_ratio),
                        y = protein_calorie_ratio)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs(
    title = "Top 10 Foods by Protein-to-Calorie Ratio",
    x = "Food Name",
    y = "Protein-to-Calorie Ratio"
  ) +
  theme_minimal()

# Question 17: Macronutrient Contribution

# Question 17 a: For each category, compute the percentage contribution of protein, carbs, and fat to total calories.

# Compute macronutrient contribution by category
macro_by_category <- data_clean %>%
  mutate(
    protein_kcal = protein * 4,
    carbs_kcal   = carbs * 4,
    fat_kcal     = fat * 9
  ) %>%
  group_by(category) %>%
  summarise(
    total_protein_kcal = sum(protein_kcal, na.rm = TRUE),
    total_carbs_kcal   = sum(carbs_kcal, na.rm = TRUE),
    total_fat_kcal     = sum(fat_kcal, na.rm = TRUE),
    total_kcal         = sum(protein_kcal + carbs_kcal + fat_kcal, na.rm = TRUE)
  ) %>%
  mutate(
    pct_protein = total_protein_kcal / total_kcal * 100,
    pct_carbs   = total_carbs_kcal   / total_kcal * 100,
    pct_fat     = total_fat_kcal     / total_kcal * 100
  ) %>%
  select(category, pct_protein, pct_carbs, pct_fat)

print(macro_by_category)

# Question 17 b: Create a stacked bar chart showing macronutrient composition by category.

# Convert the table compute from 17a to long format before plotting
macro_long <- macro_by_category %>%
  pivot_longer(cols = c(pct_protein, pct_carbs, pct_fat),
               names_to = "macronutrient",
               values_to = "percentage")

# Change order to make graph easier to read
macro_long$macronutrient <- factor(
  macro_long$macronutrient,
  levels = c("pct_protein", "pct_carbs", "pct_fat"),
  labels = c("Protein", "Carbohydrates", "Fat")
)

# Plot stacked bar chart
ggplot(macro_long, aes(x = category, y = percentage, fill = macronutrient)) +
  geom_bar(stat = "identity") +
  coord_flip() +  # Horizontal improves readability
  scale_x_discrete(limits = rev) + # Arrange food category alphabetically
  labs(
    title = "Macronutrient Contribution to Total Calories by Category",
    x = "Food Category",
    y = "Percentage of Total Calories",
    fill = "Macronutrient"
  ) + theme_minimal()
