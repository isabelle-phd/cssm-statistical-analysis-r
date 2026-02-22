#Frequency polygons (separate)

library(tidyverse)
ggplot(data = CSS, aes(x= CSS)) +
  geom_freqpoly(binwidth = 5, 
                  color = "black") +
  theme_bw() +
  scale_x_continuous(breaks = 0:11)+
  labs(x="Constitutional Social Score (CSS)",
       y = "Frequency")

#Frequency polygons (together)

#import library
library(readxl)
library(tidyverse)
CSS <- read_excel("C:/Users/isabe/Downloads/CSS.xlsx")

#prepare data
CSS_Eras <- CSS %>%
  mutate(Era = case_when(
  Year <= 1916 ~ "Liberal (1789-1916)",
  Year >= 1917 & Year <= 1944 ~ "Social Early (1917-1944)",
  Year >= 1945 & Year <= 1987 ~ "Welfare State (1945-1987)",
  Year >= 1988 ~ "Transformative (1988-2023)"
  )) %>%
  mutate(Era = fct_relevel(Era,
                           "Liberal (1789-1916)",
                           "Social Early (1917-1944)",
                           "Welfare State (1945-1987)",
                           "Transformative (1988-2023)"))
  
ggplot(data = CSS_Eras, aes(x = CSS, color = Era)) +
  geom_freqpoly(binwidth = 1, size = 1.2) +

#defining colors
scale_color_manual(values = c(                     
"Liberal (1789-1916)" = "grey80",
"Social Early (1917-1944)" = "grey40",
"Welfare State (1945-1987)" = "grey20",
"Transformative (1988-2023)" = "black"
))+
guides(color = guide_legend(ncol = 1))+
  scale_x_continuous(breaks = 0:11) +
  theme_bw () +
  labs (
    x = "CSS",
    y = "Frequency",
    color = "Eras"
  ) +
    #organizing captions
  theme(
    legend.position = "right",
    legend.direction = "vertical",
    panel.grid.minor = element_blank ()
    )



