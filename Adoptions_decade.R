#import library
library(readxl)
library(tidyverse)

#import dataset
CSS <- read_excel("C:/Users/isabe/Downloads/CSS.xlsx")

#create decade variable
CSS <- CSS %>%
  mutate(decade = floor(Year/10)*10)

#count adoptions per decade
adoptions_decade <- CSS %>%
  filter(CSS > 0) %>% 
  group_by(decade) %>%
  summarise(n_adoptions = n())

#show decades without adoption with 0
adoptions_decade <- adoptions_decade %>%
  complete(decade = full_seq(decade, 10), fill = list(n_adoptions = 0))

#plot graph
ggplot(adoptions_decade, aes(x = decade, y = n_adoptions)) +
  geom_line() +
  geom_point() +
  scale_x_continuous(breaks = seq(min(adoptions_decade$decade),
                                  max(adoptions_decade$decade),
                                  by = 10)) +
  labs(
    x = "Decade",
    y = "Number of Adoptions (Constitutions)"
  ) +
  theme_minimal()