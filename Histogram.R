
# import dataset
CSSM.Limpo <- read_excel("C:/Users/isabe/Downloads/CSSM Limpo.xlsx")

#call package
library(ggplot2)

#Histogram 1
#start histogram
#the plus signal adds / unites the lines
#the geom_histogram makes the graph a histogram
#the enter between lines doesn't affect execution, it's just for readability/ organization

ggplot(data = CSSM.Limpo, aes(x = CSS)) +
  geom_histogram(binwidth = 1, 
                 fill = "grey80",
                 color = "black") +
  theme_bw() +
  labs(x = "Constitutional Social Score (CSSM)",
       y = "Frequency")

##Histograms per period
CSS <- read_excel("C:/Users/isabe/Downloads/CSS.xlsx")
library(tidyverse)
CSS_Eras <- CSS %>%
  
#new data set
  mutate(Era = case_when(
         Year <= 1916 ~ "Liberal (1789-1916)",
         Year >= 1917 & Year <= 1944 ~ "Social Early (1917-1944)",
         Year >= 1945 & Year <= 1987 ~"Welfare State (1945-1987)",
         Year >= 1988 ~"Transformative (1988-2023)"
  ))%>%
mutate(Era = fct_relevel(Era, 
                         "Liberal (1789-1916)", 
                         "Social Early (1917-1944)", 
                         "Welfare State (1945-1987)", 
                         "Transformative (1988-2023)"))

#graphic generation with new object CSS_Eras
ggplot(data = CSS_Eras, aes(x = CSS)) +
  geom_histogram(binwidth = 1,
                 fill = "grey80",
                 color = "black") +
  facet_wrap(~Era) +
  theme_bw() +
  scale_x_continuous(breaks = 0:11) + 
  labs(x = "Constitutional Social Score (CSSM)", y = "Frequency")














