# carregar bibliotecas necessárias
library(tidyverse)
library(readxl)

# importar o dataset
CSS <- read_excel("C:/Users/isabe/Downloads/CSS.xlsx")

# criar variável de década
CSS <- CSS %>%
  mutate(decade = floor(Year/10)*10)

# calcular média real de CSS por década
real_decade <- CSS %>%
  group_by(decade) %>%
  summarise(mean_css = mean(CSS, na.rm = TRUE))

# número de simulações
n_sim <- 1000

# criar lista vazia para armazenar resultados das simulações
sim_results <- vector("list", n_sim)

# iniciar loop de simulação
for(i in 1:n_sim){
  
  # embaralhar aleatoriamente os anos do banco
  shuffled_data <- CSS %>%
    mutate(Year_perm = sample(Year))
  
  # recriar a década usando os anos embaralhados
  shuffled_data <- shuffled_data %>%
    mutate(decade_perm = floor(Year_perm/10)*10)
  
  # calcular média de CSS por década no banco embaralhado
  sim_results[[i]] <- shuffled_data %>%
    group_by(decade_perm) %>%
    summarise(mean_css = mean(CSS, na.rm = TRUE)) %>%
    mutate(simulation = i)
}

# juntar todas as simulações em um único dataframe
sim_results <- bind_rows(sim_results)

# renomear coluna de década para facilitar o gráfico
sim_results <- sim_results %>%
  rename(decade = decade_perm)

# plotar gráfico comparando simulações e dados reais
ggplot() +
  
  # linhas cinza = cenários aleatórios simulados
  geom_line(data = sim_results,
            aes(x = decade, y = mean_css, group = simulation),
            color = "grey70",
            alpha = 0.2) +
  
  # linha azul = padrão real observado
  geom_line(data = real_decade,
            aes(x = decade, y = mean_css),
            color = "grey35",
            linewidth = 0.8) +
  
  # pontos do padrão real
  geom_point(data = real_decade,
             aes(x = decade, y = mean_css),
             color = "black",
             size = 2) +
  
  labs(
    x = "Decade",
    y = "Average CSS",
    title = "Observed CSS Trend vs Random Temporal Permutations"
  ) +
  
  theme_minimal()