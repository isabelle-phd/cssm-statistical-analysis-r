#global
library (tidyverse)
library (readxl)

CSS <- read_excel("C:/Users/isabe/Downloads/CSS.xlsx")

CSS_Eras <- CSS %>%
  mutate(Era = case_when(
    Year <= 1916 ~"Liberal (1789-1916)",
    Year >= 1917 & Year <=1944 ~ "Social Early (1917-1944)",
    Year >= 1945 & Year <=1987 ~ "Welfare State (1945-1987)",
    Year >= 1988 ~"Transformative (1988-2026)"
  )) %>%
#organize eras
mutate(Era = fct_relevel(Era,
                         "Liberal (1789-1916)", 
                         "Social Early (1917-1944)", 
                         "Welfare State (1945-1987)", 
                         "Transformative (1988-2026)"))

ggplot(data = CSS_Eras, aes(x = CSS)) +
  
  geom_dotplot(
    binwidth = 1,
    method = "histodot",
    binaxis = "x",
    stackdir = "center",
    fill = "grey40",
    color = "white",
    dotsize = 0.1,
    stackratio = 0.75,
  ) +
  
  facet_wrap(~Era, ncol = 2) +
  
  scale_x_continuous(breaks = 0:11) +
  
  theme_bw() +
  
  labs (
    x = "Distribution of Scores per Era",
    y = ""
  ) +
  
  theme (
    panel.grid.minor = element_blank(),
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank()
  )
  
#latam

#load libraries

library(tidyverse)
library(readxl)

#import data
CSS <- read_excel("C:/Users/isabe/Downloads/CSS.xlsx")

#create a list with latin american countries
paises_latam <- c("Argentina", "Bolivia", "Brazil", "Chile", "Colombia", 
                  "Costa Rica", "Cuba", "Dominican Republic", "Ecuador", 
                  "El Salvador", "Guatemala", "Haiti", "Honduras", "Mexico", 
                  "Nicaragua", "Panama", "Paraguay", "Peru", "Uruguay", "Venezuela"
  )
#create a regex pattern with all countries
pattern <- paste (paises_latam, collapse = "|")

  CSS_Latam <- CSS %>%
#filter latam countries
filter(str_detect(str_to_lower(Constitutions), str_to_lower(pattern))) %>%
  #create eras
  mutate(Era = case_when(
         Year <= 1916 ~ "Liberal (1789-1916)",
         Year >= 1917 & Year <= 1944 ~ "Social Early (1917-1944)",
         Year >= 1945 & Year <= 1987 ~ "Welfare State (1945-1987)",
         Year >= 1988 ~ "Transformative (1988-2026)"
         )) %>%
  #organize eras
  mutate(Era = fct_relevel(Era,
                           "Liberal (1789-1916)", 
                           "Social Early (1917-1944)", 
                           "Welfare State (1945-1987)", 
                           "Transformative (1988-2026)"))
#dotplot graph
ggplot(data = CSS_Latam, aes (x = CSS)) +
  geom_dotplot(
    binwidth = 1,
    method = "histodot",
    binaxis = "x",
    stackdir = "up",
    fill = "grey40",
    color = "white",
    dotsize = 0.1,
    stackratio = 0.8
  ) +
  facet_wrap(~Era, ncol = 2) +
  scale_x_continuous(breaks = 0:11) +
  theme_bw() +
  labs(
    x = "Constitutional Social Score (CSS)",
    y= " "
  ) +
  theme(
    panel.grid.minor = element_blank(),
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank()
  )
  
  
  




















