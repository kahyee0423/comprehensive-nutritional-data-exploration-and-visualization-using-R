# Set working directory and load dataset
setwd("C:\\Users\\USER\\Documents\\USM")
data <- read.csv("Food_Nutrition_Dataset.csv")

# Question 6: Histogram of Calories for All Foods
# Create histogram with custom axis limits and manual x-axis labels
hist(data$calories,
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

# Question 7: Boxplot of Calories by Food Category
# Adjust plot margins
par(mar = c(12, 6, 4, 2))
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

# Question 8: Scatter Plot of Calories vs Protein (Color-coded)
# Extract categories and count them
categories <- levels(as.factor(data$category))
num_cat <- length(categories)
# Generate unique colors for each category
colors <- rainbow(num_cat)
# Assign color to each point based on category
category_colors <- colors[as.factor(data$category)]

# Plot scatterplot
plot(
  data$calories,
  data$protein,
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

# Question 13: Stacked Bar Chart of Total Calories per Category
# Calculate total calories for each category
cal_per_cat <- aggregate(calories ~ category, data = data, sum)
# Convert totals into matrix for stacked barplot
bar_values <- matrix(cal_per_cat$calories, ncol = 1)
# Draw stacked bar chart
barplot(
  bar_values,
  col = rainbow(nrow(cal_per_cat)), # one color per category
  main = "Stacked Bar Chart of Calories by Category",
  xlab = "",
  ylab = "Total Calories",
  names.arg = "",
  axes = TRUE
)
# Add legend
legend(
  "topright",
  legend = cal_per_cat$category,
  fill = rainbow(nrow(cal_per_cat)),
  cex = 0.5,
  pt.cex = 0.5,
  y.intersp = 0.20
)
