setwd("C:\\Users\\USER\\Documents\\USM")
data <- read.csv("Food_Nutrition_Dataset.csv")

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



