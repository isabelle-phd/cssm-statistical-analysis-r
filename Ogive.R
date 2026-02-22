#load libraries
library(readxl)
library(tidyverse)
library (scales) #for percentage labels in y axe

#import dataset
CSS <- read_excel("C:/Users/isabe/Downloads/CSS.xlsx")

#prepare data

CSS_Eras <- CSS %>% #keep original dataset unchanged
  
mutate(Era = case_when (
  Year <= 1916 ~ Liberal (1789-1916)
  Year >= 1917 & Year <= 1944 ~"Social Early (1917-1944)"
  Year >= 1945 & Year <= 1987 ~ "Welfare State (1945-1987)"
  Year <= 1988 ~ "Transformative (1988-2026)"
)) %>%
  mutate (Era = fct_relevel(Era, 
          "Liberal (1789-1916)", 
          "Social Early (1917-1944)", 
          "Welfare State (1945-1987)", 
          "Transformative (1988-2023)"))

#ogive graph
library(tidyverse)
library (readxl)
library(scales)
ggplot (data = CSS_Eras, aes (x = CSS, color = Era)) + #set visual displaying of variables
  stat_ecdf(linewidth = 1.2) + #create the curve
  
  scale_color_manual(values = c(
  "Liberal (1789-1916)" = "grey90", 
  "Social Early (1917-1944)" = "grey65",
  "Welfare State (1945-1987)" = "grey30", 
  "Transformative (1988-2023)" = "black"
                     )) +
guides(color = guide_legend (ncol = 1)) +
  
scale_y_continuous(labels = label_percent()) +
scale_x_continuous(breaks = 0:11) +
  
  theme_bw() +
  
  labs(
    title = "Cumulative Frequency Curve (Ogive)",
    x = "Constitutional Social Score (CSS)",
    y = "Cumulative Percentage",
    color = "Historical periods"
  ) +
  
  theme(
    legend.position = "right", 
    legend.direction = "vertical"
  )
  
  


















