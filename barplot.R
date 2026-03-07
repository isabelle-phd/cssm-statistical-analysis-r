#load libraries
library(tidyverse)
library(readxl)

#import dataset
CSS <- read_excel("C:/Users/isabe/Downloads/CSS.xlsx")

#create decade variable
CSS <- CSS %>%
  mutate(decade = floor(Year/10)*10)

#count constitutions per decade
adoptions_decade <- CSS %>%
  group_by(decade) %>%
  summarise(n_adoptions = n())

#plot bar chart
ggplot(adoptions_decade, aes(x = decade, y = n_adoptions)) +
  geom_col(fill = "grey") +
  scale_x_continuous(
    breaks = seq(min(adoptions_decade$decade),
                 max(adoptions_decade$decade),
                 by = 10)
  ) +
  labs(
    x = "Decade",
    y = "Number of Constitutions / Amendments"
  ) +
  theme_bw()