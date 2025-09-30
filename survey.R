library(fs)
library(tidyr)
library(ggplot2)
library(readxl)
library(tidyverse)
library(ggrepel)

dir_create("data")
dir_create("data_output")
dir_create("fig_output")

my_data <- read_excel('/Users/aa/Rstudio Portfolio/masterfile11_gened_final_edit.xlsx')
correct <- my_data %>% na.omit()
glimpse(correct)

correct_data <- correct[-1, ]
lookup <- c("X" = "Bronx", "K" = "Brooklyn", "M" = "Manhattan", "R" = "Staten Island", "Q" = "Queens")


boro_letter <- substr(correct_data[[1]], 3, 3)  

correct_data[[23]] <- as.numeric(correct_data[[18]]) - as.numeric(correct_data[[22]])
correct_data[[24]] <- lookup[boro_letter]
correct_data[[25]] <- as.numeric(correct_data[[6]]) / as.numeric(correct_data[[9]])
summary(correct_data[[25]])

threshold <- 2
filtered_data <- correct_data[abs(correct_data[[23]]) > threshold & 
                                as.numeric(correct_data[[25]]) > 0.89, ]


ggplot(correct_data, aes(x = as.numeric(correct_data[[18]]), 
                         y = as.numeric(correct_data[[22]]))) +
  geom_point(color = "gray", alpha = 0.5) +  # All points in gray
  

  geom_point(data = filtered_data, 
             aes(x = as.numeric(filtered_data[[18]]), 
                 y = as.numeric(filtered_data[[22]]),
                 color = filtered_data[[24]]), 
             size = 3) +
  

  geom_text_repel(data = filtered_data,
                  aes(x = as.numeric(filtered_data[[18]]), 
                      y = as.numeric(filtered_data[[22]]),
                      label = filtered_data[[2]],
                      color = filtered_data[[24]]),
                  max.overlaps = Inf, size = 2.5) +
  
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "navy") +
  labs(x = "Engagement Score (teachers surveyed)", 
       y = "Engagement Score (students surveyed)",
       color = "Borough")