#load libraries
library(tidyverse)
library(readxl)
library(zoo)

#import data
CSS <- read_excel("C:/Users/isabe/Downloads/CSS.xlsx")

CSS_Graph <- CSS 

  #scatterplot 
ggplot(CSS_Graph, aes(x = Year, y = CSS)) +
  geom_point(color = "grey20", alpha = 1, size = 0.7) +
  
  #trend line
  geom_smooth(method = "loess",
              span = 0.5,
              se = FALSE,
              color = "steelblue",
              linewidth = 1) +
  
  
#50 year interval
  scale_x_continuous(breaks = seq (1800, 2025, by =50))+
  coord_fixed(ratio = 10, ylim = c(0, 10)) +
  
  
  theme_classic() +
  
  labs(
    x = "Year",
    y = "CSS"
  ) +
  
  theme(
    panel.grid.minor = element_blank()
  )


#global with curve

#load libraries
library(tidyverse)
library(readxl)
library(zoo)

#import data
CSS <- read_excel("C:/Users/isabe/Downloads/CSS.xlsx")

CSS_Graph <- CSS %>%
  arrange(Year) %>%
  mutate(CSS_ma = rollmean(CSS, k = 20, fill = NA)) 
  
  ggplot(CSS_Graph, aes(Year, CSS)) +
  geom_point(alpha = 0.2, size = 0.8) +
  geom_line(aes(y = CSS_ma), linewidth = 1) +
  
  #50 year interval
  scale_x_continuous(breaks = seq (1800, 2025, by =50))+
    coord_fixed(ratio = 10, ylim = c(0, 10)) +
  
  theme_classic() +
  
  labs(
    x = "Year",
    y = "CSS"
  ) +
  
  theme(
    panel.grid.minor = element_blank()
  )











