library(tidyverse)
library(readxl)
library(GGally)
library(ggplot2)
library(reshape2)


data <- read_excel("Depression Professional Dataset.xlsx")
data$Depression <- as.factor(data$Depression)

# Boxplots for each variable by Depression
for (variable in colnames(data)[1:10]) {  # Only process the first 10 variables
  print(
    ggplot(data, aes(x = Depression, y = get(variable), fill = Depression)) +
      geom_boxplot() +
      labs(
        title = paste("Boxplot of", variable, "by Depression"),
        x = "Depression",
        y = variable
      ) +
      theme_minimal()
  )
}

# Interaction heatmap for numeric variables
data$Depression_numeric <- as.numeric(as.character(data$Depression))
numeric_columns <- data %>% select(where(is.numeric))
cor_matrix <- cor(numeric_columns, use = "complete.obs")
melted_cor_matrix <- melt(cor_matrix)
ggplot(melted_cor_matrix, aes(x = Var1, y = Var2, fill = value)) +
  geom_tile(color = "white") +
  scale_fill_gradient2(low = "blue", high = "red", mid = "white", midpoint = 0) +
  theme_minimal() +
  labs(
    title = "Interaction Heatmap of Variables (Including Depression)",
    x = "Variables",
    y = "Variables"
  ) +
  geom_text(aes(label = round(value, 2)), color = "black", size = 3) # Show correlation values inside each tile








