tuesdata <- tidytuesdayR::tt_load(2026, week = 24)

library(tidyverse)
library(janitor)
library(plotly)
library(ggiraph)
library(ggbeeswarm)

england_wales_names <- tuesdata$england_wales_names |> 
  mutate(country = "England & Wales") |> 
  clean_names()
  
ni_names <- tuesdata$ni_names|> 
  mutate(country = "Northern Ireland") |> 
  clean_names()

scotland_names <- tuesdata$scotland_names|> 
  mutate(country = "Scotland") |> 
  clean_names()

names = england_wales_names |> 
  bind_rows(ni_names) |> 
  bind_rows(scotland_names) |> 
  na.omit()

names

plot = ggplot(names |> 
                filter(rank <= 20,
                       sex == "Girl",
                       country == "England & Wales") |> 
                group_by(name) |> 
                mutate(dups = factor(if_else(n() > 1, 1, 0))) |> 
                ungroup(), 
              aes(x = year, y = rank, colour = dups,
                  text = paste0(name, "\n", year))) +
  geom_point_interactive(
    # position = position_quasirandom(),
    mapping = aes(tooltip = name, data_id = name),
    show.legend = FALSE, 
    alpha = 0.4) +
  theme_void() +
  scale_y_continuous(transform = "reverse") +
  labs(x = "Year", y = "Rank")

girafe(plot)


opening_df = england_wales_names |> 
  group_by(name, sex) |> 
  filter(any(rank <=100)) |> 
  mutate(first_100 = min(year[rank<=100], na.rm = TRUE),
         opening_rank = first(rank[year == first_100])) |> 
  slice(1) |> 
  ungroup() |> 
  select(sex, name, country, first_100, opening_rank) |> 
  na.omit()

opening_plot = ggplot(opening_df,
       aes(x = first_100, y = opening_rank, colour = sex,
           text = paste0(name, 
                         "\nRank: ", opening_rank,
                         "\nYear: ", first_100))) +
  geom_jitter(alpha = 0.9, size = 2)+
  theme_minimal() +
  scale_y_continuous(transform = "reverse", breaks = c(1,10,25, 50, 75, 100)) +
  scale_color_manual(values = c("lightblue", "lightpink")) +
  labs(x = "Year When The Name Debuted in Top 100",
       y = "Rank",
       colour = "Sex",
       title = "Alro has the highest top 100 opening rank for annual baby names") +
  theme(plot.background = element_rect(fill = "black"),
        panel.background = element_rect(fill = "black"),
        text = element_text(colour = "white"),
        axis.title = element_text(colour = "white"),
        axis.text = element_text(colour = "white"),
        panel.grid = element_blank()
        )

ggplotly(opening_plot, tooltip = "text")
