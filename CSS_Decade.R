# pacotes
library(readxl)
library(tidyverse)   # dplyr + ggplot2 + tidyr

# --- preparar dados (cria cópia para evitar confusão de nomes) ---
css_df <- CSS %>%
  # renomeia a coluna do score para evitar ambiguidade com o objeto 'CSS'
  rename(css_score = CSS) %>%
  mutate(
    Year = as.integer(Year),
    decade = floor(Year / 10) * 10
  )

# --- resumo por década: média, sd, n, erro padrão ---
summary_decade <- css_df %>%
  filter(!is.na(css_score)) %>%
  group_by(decade) %>%
  summarise(
    mean_css = mean(css_score, na.rm = TRUE),
    sd_css   = sd(css_score, na.rm = TRUE),
    n        = n(),
    se       = if_else(n > 0, sd_css / sqrt(n), NA_real_)
  ) %>%
  ungroup() %>%
  # garante décadas contínuas (preenche com n = 0 quando não há observações)
  complete(decade = full_seq(decade, 10), fill = list(mean_css = NA_real_, sd_css = NA_real_, n = 0L, se = NA_real_))

# --- gráfico: pontos brutos (jitter) + fita (±1 SE) + linha e pontos da média ---
ggplot() +
  # pontos individuais por década (opcional: visualizar dispersão)
  geom_jitter(
    data = css_df %>% filter(!is.na(css_score)),
    aes(x = decade, y = css_score),
    width = 3,   # espalha os pontos no eixo x (em anos) para visualização
    alpha = 0.25,
    size = 1
  ) +
  # fita de incerteza: média +/- 1 SE (aparece só para décadas com n>1)
  geom_ribbon(
    data = summary_decade %>% filter(!is.na(mean_css)),
    aes(x = decade, ymin = mean_css - se, ymax = mean_css + se),
    alpha = 0.18
  ) +
  # linha e pontos das médias por década
  geom_line(data = summary_decade, aes(x = decade, y = mean_css), size = 0.8) +
  geom_point(data = summary_decade, aes(x = decade, y = mean_css, size = pmax(n, 1)), color = "black") +
  scale_size_continuous(name = "N por década", range = c(2,6)) +
  scale_x_continuous(
    breaks = seq(min(summary_decade$decade, na.rm = TRUE),
                 max(summary_decade$decade, na.rm = TRUE),
                 by = 10)
  ) +
  labs(
    x = "Década",
    y = "Média do CSS (Constitutional Social Score, 0–10)",
    title = "Variação do CSS por década",
    subtitle = "Linha: média por década • Fita: ±1 erro padrão • Pontos brutos: observações individuais"
  ) +
  theme_minimal()