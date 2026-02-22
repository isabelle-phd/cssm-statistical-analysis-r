#Version 1

#load libraries
library(tidyverse)
library(readxl)

#import data

CSS <- read_excel("C:/Users/isabe/Downloads/CSS.xlsx")
CSS_Graph <- CSS %>%
  arrange(Year)

#time series graph 
ggplot(data = CSS_Graph, aes(x = Year, y= CSS)) +
  
  geom_point(color = "grey30", size = 0.5, alpha = 0.4) +
  
  geom_line(color = "black", linewidth = 0.4) +
  
  scale_x_continuous(breaks = seq(1800, 2025, by = 50)) +
  coord_fixed(ratio = 3, ylim = c(0, 10)) +
  
  theme_classic() +
  
  labs(
    x = "Year",
    y = "CSS"
  ) +
  
  theme(
    panel.grid.minor = element_blank()
  )

#Version 2








