#import library
library(readxl)
library(tidyverse)

#import dataset
CSS <- read_excel("C:/Users/isabe/Downloads/CSS.xlsx")

#count adoptions per year
adoptions_year <- CSS %>%
  group_by(Year) %>%
  summarise(n_adoptions = n())

#show years without adoption with 0
adoptions_year <- adoptions_year %>%
  complete(Year = full_seq(Year, 1), fill = list(n_adoptions = 0))

#plot graph
ggplot(adoptions_year, aes(x = Year, y = n_adoptions)) +
  geom_line() +
  geom_point() +
  labs(
    x = "Year",
    y = "Number of Adoptions (Constitutions)"
  ) +
  theme_minimal()