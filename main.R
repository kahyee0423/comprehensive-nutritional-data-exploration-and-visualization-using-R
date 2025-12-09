install.packages("ggplot2")
library(ggplot2)

install.packages("dplyr")
library(dplyr)

install.packages("reshape2")
library(reshape2)

install.packages("plotly")
library(plotly)

# 1. Load the dataset + structure + summary
setwd("C:/Users/hp/Downloads")
data <- read.csv("Food_Nutrition_Dataset.csv")

# Display structure
str(data)

# Summary statistics
summary(data)

# 2. Check missing values per column + bar chart

# Count missing values for each column
missing_counts <- colSums(is.na(data))
print(missing_counts)

# Convert to data frame for plotting
missing_df <- data.frame(
  Column = names(missing_counts),
  Missing = as.numeric(missing_counts)
)

# Bar plot
ggplot(missing_df, aes(x = Column, y = Missing)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  theme_minimal() +
  coord_flip() +
  ggtitle("Missing Values per Column")

# 3. Count unique food categories + bar chart

# Ensure the column name matches your dataset (change Category if needed)
category_counts <- table(data$category)

# Convert to dataframe (now it will have 2 columns)
category_df <- as.data.frame(category_counts)
colnames(category_df) <- c("Category", "Count")

# Bar chart
ggplot(category_df, aes(x = Category, y = Count)) +
  geom_bar(stat = "identity", fill = "darkgreen") +
  theme_minimal() +
  coord_flip() +
  ggtitle("Number of Foods per Category") +
  xlab("Category") + ylab("Count")

# 4. Top 10 foods with the highest calories

top10_calories <- data[order(-data$calories), ][1:10, ]
print(top10_calories)

# 5. Average calories, protein, carbs, fat per category

category_averages <- data %>%
  group_by(category) %>%
  summarise(
    avg_calories = mean(calories, na.rm = TRUE),
    avg_protein  = mean(protein, na.rm = TRUE),
    avg_carbs    = mean(carbs, na.rm = TRUE),
    avg_fat      = mean(fat, na.rm = TRUE)
  )

print(category_averages)

#Question 6
hist(data$calories,
     main = "Histogram of Calories for All Foods",
     xlab = "Calories", 
     ylab = "Frequency",
     col = "lightblue",
     border = "black",
     breaks = 50)

#Question 7
boxplot(calories ~ category,
        data = data,
        main = "Boxplot of Calories by Category",
        xlab = "Food Category",
        ylab = "Calories",
        col = "lightblue",
        cex.axis = 0.5,
        las = 2)

#Question 8
plot (data$calories,data$protein,
      col = as.factor(data$category),
      main = "Scatter Plot of Calories vs Protein",
      xlab = "Calories",
      ylab = "Protein(g)",
      pch = 16)
legend( "center",
  legend = levels(as.factor(data$category)),
  col = 1:length(levels(as.factor(data$category))),
  pch = 16,
  cex = 0.5,
  pt.cex = 0.5,
  y.intersp = 0.2)

#Question 13
cal_per_cat <- aggregate(calories ~ category, data = data, sum)
barplot(
  cal_per_cat$calories,
  names.arg = cal_per_cat$category,
  col = rainbow(nrow(cal_per_cat)),
  main = "Total Calories Contributed by Each Category",
  xlab = "Food Category",
  ylab = "Total Calories",
  las = 2,
  cex.names = 0.6
)


barplot(
  matrix(cal_per_cat$calories, nrow = 1),
  col = rainbow(nrow(cal_per_cat)),
  names.arg = "",
  main = "Stacked Calories by Category",
  xlab = "",
  ylab = "Total Calories"
)

legend(
  "topright",
  legend = cal_per_cat$category,
  fill = rainbow(nrow(cal_per_cat)),
  cex = 0.6
)

# 9. Generate correlation heatmap for numeric columns

# Select numeric columns
num_col <- data %>% select(where(is.numeric))

# Calculate correlation coefficients and rounded to 2 decimal places
cor_data <- round(cor(num_col, use = "pairwise.complete.obs"), 2)

# Melt the data frame
melted_cor <- melt(cor_data)

# Create correlation heatmap
ggplot(data = melted_cor, aes(x=Var1, y=Var2, fill=value)) + 
  geom_tile() +
  geom_text(aes(Var2, Var1, label = value), size = 5) +
  scale_fill_gradient2(low = "blue", high = "red",
                       limit = c(-1,1), name="Correlation") +
  theme(axis.title.x = element_blank(),
        axis.title.y = element_blank(),
        panel.background = element_blank())

# 10. Top 10 categories by average vitamin C

# Calculate average vitamin C per category
category_avg <- data %>% group_by(category) %>%
  summarise(avg_vitC = mean(vitamin_c, na.rm = TRUE))

top10 <- category_avg %>% arrange(desc(avg_vitC)) %>%  
  slice_head(n = 10) # pick top 10

# Create bar chart
ggplot(top10, aes(x = reorder(category, avg_vitC), y = avg_vitC, fill = category)) +
  geom_bar(stat = "identity") +
  coord_flip() +
  labs(title = "Top 10 Categories by Average Vitamin C",
       x = "Category",
       y = "Average Vitamin C") +
  theme_minimal() +
  theme(legend.position = "none")

# 11. Foods with extremely high fat content (above 95th percentile) + visualization

# Filter the foods above the 95th percentile
high_fat<- data %>% filter(fat >  quantile(data$fat, probs = 0.95, na.rm = TRUE))

# Create bar chart
plot_ly(high_fat,
        x = ~fat,
        y = ~reorder(food_name, fat),
        type = 'bar',
        orientation = 'h',
        hovertext = ~paste("Fat:", fat),
        hoverinfo = 'text',
        marker = list(color = 'aqua')
        ) %>% layout(title = "Extremely High-Fat Foods (Above 95th Percentile)",
              yaxis = list(title = list(text = "Food", standoff = 30)),
              xaxis = list(title = "Fat Content"))

# 12. Compare the distribution of carbs across three selected categories + violin plot

# Select three categories
selected_categories <- c("Fast Foods", "Fruit drinks", "Meat mixed dishes")

# Filter out the selected categories
subset <- data %>% filter(category %in% selected_categories)

# Create violin plot
ggplot(subset, aes(x = category, y = carbs, fill = category)) +
  geom_violin() +
  labs(title = "Distribution of Carbs Across Selected Categories",
       x = "Category",
       y = "Carbohydrate Content") +
  theme_minimal()