# load required libraries
library(tidyverse)
library(readxl)

# import dataset
CSS <- read_excel("C:/Users/isabe/Downloads/CSS.xlsx")

# ensure data are ordered by year (important for time series visualization)
CSS <- CSS %>%
  arrange(Year)

# define number of observations equal to the dataset size
# this ensures the simulated random walk has the same length as the real data
n <- nrow(CSS)

# set seed so results are reproducible (same random numbers every time)
set.seed(123)

# generate random shocks from a normal distribution
# mean = 0 so the process has no systematic upward or downward trend
# sd = 0.5 controls how large the random fluctuations are
shocks <- rnorm(n, mean = 0, sd = 0.5)

# create the random walk by cumulatively summing the shocks
# each value equals the previous value plus a random shock
rw_raw <- cumsum(shocks)

# rescale the random walk to the same range as the CSS index (0–10)
# this allows a meaningful visual comparison with the CSS variable
rw_scaled <- scales::rescale(rw_raw, to = c(0,10))

# create dataframe for plotting
rw_data <- data.frame(
  Year = CSS$Year,
  RandomWalk = rw_scaled
)

# plot the simulated random walk
ggplot(rw_data, aes(x = Year, y = RandomWalk)) +
  
  # draw the random walk trajectory
  geom_line(color = "grey40", linewidth = 1) +
  
  # set y-axis limits to match CSS scale
  coord_cartesian(ylim = c(0,10)) +
  
  # clean theme
  theme_classic() +
  
  labs(
    x = "Year",
    y = "Simulated Value (0–10 scale)",
    title = "Simulated Random Walk (Rescaled to CSS Range)"
  )