library(tidyverse)
library(readxl)
library(GGally)
library(ggplot2)
library(reshape2)


data <- read_excel("Depression Professional Dataset.xlsx")
data$Depression <- as.factor(data$Depression)

for (variable in colnames(data)[colnames(data) != "Depression"]) { 
  data[[variable]] <- as.factor(data[[variable]])
  
  print(
    ggplot(data, aes_string(x = variable, fill = "Depression")) +
      geom_bar(position = "dodge") +  
      labs(
        title = paste("Bar Chart of", variable, "by Depression"),
        x = variable,
        y = "Count",
        fill = "Depression"
      ) +
      theme_minimal() +
      theme(
        axis.text.x = element_text(size = 12, hjust = 1),  
        axis.text.y = element_text(size = 12)
      )
  )
}


