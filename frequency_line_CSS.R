#load libraries
library(tidyverse)
library(readxl)
library(tidyr)

#import dataset
CSS <- read_excel("C:/Users/isabe/Downloads/CSS.xlsx")

#create decade variable
CSS <- CSS %>%
  mutate(decade = floor(Year/10)*10)

#count constitutions/emendments per decade
adoptions_decade <- CSS %>%
  group_by(decade) %>%
  summarise(n_adoptions = n())

#ensure decades with zero adoptions appear
adoptions_decade <- adoptions_decade %>%
  complete(decade = seq(min(decade), max(decade), by = 10),
           fill = list(n_adoptions = 0))

#plot frequency line
ggplot(adoptions_decade, aes(x = decade, y = n_adoptions)) +
  geom_line(color = "steelblue", linewidth = 1) +
  geom_point(color = "steelblue", size = 2) +
  scale_x_continuous(
    breaks = seq(min(adoptions_decade$decade),
                 max(adoptions_decade$decade),
                 by = 10)
  ) +
  labs(
    x = "Decade",
    y = "Number of Constitutions / Amendments",
    title = "Constitutional Adoptions by Decade"
  ) +
  theme_minimal()