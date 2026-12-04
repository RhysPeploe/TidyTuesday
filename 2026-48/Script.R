tuesdata <- tidytuesdayR::tt_load(2026, week = 48)

library(tidyverse)

catholic_miracles <- tuesdata$catholic_miracles

library(readxl)
library(worlddatr)
library(ggwaffle)
library(janitor)
library(ggtext)

catholic_countries <- read_excel("2026-48/catholic_countries.xlsx") |> 
  clean_names() |> 
  mutate(country = str_sub(country, end = -11),
         country = case_when(
           # str_detect(country," Switzerland") ~ "Switzerland",
           # country == "  Nepal" ~ "Nepal",
           country == "Vatican City" ~ "Vatican",
           country == "Congo, Republic of the" ~ "Congo, Rep.",
           TRUE ~ country
         ),
         percent_catholic = str_replace_all(percent_catholic, "\\[[0-9]{2}]", ""),
         percent_catholic = str_replace_all(percent_catholic, "\\[[0-9]{3}]", ""),
         percent_catholic = str_replace_all(percent_catholic, "%", ""),
         percent_catholic = str_split_i(percent_catholic, "–", -1),
         percent_catholic = str_replace_all(percent_catholic, "<", ""),
         percent_catholic = str_replace_all(percent_catholic, "\\(15\\+\\)", ""),
         percent_catholic = str_replace_all(percent_catholic, "\\[a\\]", ""),
         percent_catholic = case_when(
           str_detect(percent_catholic, "E-") ~ "0",
           TRUE ~ percent_catholic
         ),
         percent_catholic = as.numeric(percent_catholic),
         catholic_majority = factor(if_else(percent_catholic >= 50, 1, 0))
         ) |> 
  convert_country_to_iso(country_name_col = "country") |> 
  select(alpha_3_code, percent_catholic, catholic_majority)

miracles = catholic_miracles |> 
  mutate(
    country = case_when(
      country == "Asia Minor" ~ "Turkey",
      country == "Alexandria" ~ "Egypt",
      country == "Constantinople" ~ "Turkey",
      country == "Istanbul" ~ "Turkey",
      country == "Venice" ~ "Italy",
      country == "Lazio" ~ "Italy",
      country == "Tuscany" ~ "Italy",
      country == "Marche" ~ "Italy",
      country == "Umbria" ~ "Italy",
      country == "Levora" ~ "Portugal",
      country == "Lower Egypt" ~ "Egypt",
      country == "Holland" ~ "Netherlands",
      country == "Lt" ~ "Lithuania",
      country == "Lombardy" ~ "Italy",
      country == "Rhodes" ~ "Greece",
      country == "Calabria" ~ "Italy",
      # country == "Africa" ~ NA_character_,
      country == "Italiy" ~ "Italy",
      country == "Francia" ~ "France",
      country == "Lombardia" ~ "Italy",
      country == "Phillipines" ~ "Philippines",
      country == "Phllipines" ~ "Philippines",
      country == "Czechoslovakia" & (city == "PRAGUE" | city == "Zischowicz" | city == "Warta, Bohemia") ~ "Czech Republic", 
      country == "Czechoslovakia" & (city == "Turzovka" | city == "Maria-Thal") ~ "Slovakia", 
      country == "Trento" ~ "Italy",
      country == "Apulia" ~ "Italy",
      country == "Trentino Alto Adige" ~ "Italy",
      country == "Bavaria" ~ "Germany",
      country == "Alsace" ~ "France",
      country == "Gozo" ~ "Malta",
      country == "Veneto" ~ "Italy",
      country == "Budapest" ~ "Hungary",
      country == "Irelande" ~ "Ireland",
      country == "Yugoslavia" ~ "Serbia",
      country == "Korea" ~ "South Korea",
      country == "Sardinia" ~ "Italy",
      country == "Campania" ~ "Italy",
      country == "Autria" ~ "Austria",
      # country == "Isabel" ~ NA_character_,
      country == "N. Ireland" ~ "United Kingdom",
      country == "Liguria" ~ "Italy",
      country == "Syroa" ~ "Syria",
      country == "Piemonte" ~ "Italy",
      country == "Columbia" ~ "Colombia",
      country == "Siberia" ~ "Russia",
      country == "U.s.s.r." ~ "Russia",
      country == "Beirut" ~ "Lebanon",
      country == "Chili" ~ "Chile",
      country == "Zaire" ~ "Democratic Republic of the Congo",
      country == "Paesi Bassi" ~ "Netherlands",
      country == "Laibach" ~ "Slovenia",
      country == "San Salvador" ~ "El Salvador",
      country == "Later Argentina" ~ "Argentina",
      country == "Canada " ~ "Canada",
      country == "Can" ~ "Canada",
      country == "Ca" ~ "Canada",
      country == "Valvasone" ~ "Italy",
      country == "Naples" ~ "Italy",
      country == "Pibrac" ~ "France",
      country == "Grosseto" ~ "Italy",
      country == "South Tyroi" ~ "Italy",
      country == "Piedmont" ~ "Italy",
      country == "Crotia" ~ "Croatia",
      country == "Emilia Romagna" ~ "Italy",
      TRUE ~ country
    )
  ) |> 
  convert_country_to_iso(country_name_col = "country") |> 
  left_join(catholic_countries, by = join_by(alpha_3_code)) |> 
  mutate(catholic_majority = case_when(
    is.na(catholic_majority) ~ "Unknown",
    catholic_majority == 0 ~ "Non-Catholic Majority",
    catholic_majority == 1 ~ "Catholic Majority",
    TRUE ~ NA
  ),
  catholic_majority_ITA = factor(case_when(
    catholic_majority == "Unknown" ~ "Unknown",
    alpha_3_code == "ITA" ~ "Italy",
    catholic_majority == "Non-Catholic Majority" ~ "Non-Catholic Majority",
    catholic_majority == "Catholic Majority" & alpha_3_code != "Italy"~ "Catholic Majority",
    TRUE ~ NA
  ), levels = c("Italy", "Catholic Majority", "Non-Catholic Majority", "Unknown")))

miracles |> 
  tabyl(catholic_majority)

waffle_data = waffle_iron(miracles |> 
                            # filter(!is.na(catholic_majority)) |> 
                            group_by(catholic_majority) |>  
                            slice(seq(1, n(), by= 5)) |> 
                            ungroup(), 
                          aes_d(group = catholic_majority))

ggplot(waffle_data, aes(x = x, y = y, colour = group)) +
  geom_waffle(tile_shape = 'circle', size = 2) + 
  coord_equal() +
  scale_colour_manual(values = c("red", "lightgray", "white")) +
  theme_waffle() +
  theme(panel.background = element_rect(fill = "#FFF7EB"),
        plot.background = element_rect(fill = "#FFF7EB"),
        legend.background = element_rect(fill = "#FFF7EB")) +
  labs(x = "", y = "")

miracles |> filter(catholic_majority_ITA != "Unknown") |> 
  tabyl(catholic_majority_ITA)

waffle_data = waffle_iron(miracles |> 
                            # filter(!is.na(catholic_majority)) |> 
                            group_by(catholic_majority_ITA) |>  
                            slice(seq(1, n(), by= 5)) |> 
                            ungroup(), 
                          aes_d(group = catholic_majority_ITA))


cross_grid <-
  expand_grid(
    x = 1:23,
    y = 1:35
  ) |>
  filter(
    # Vertical stem
    x %in% 8:16 |
      # Crossbeam positioned in upper third
      (y %in% 21:27)
  ) |>
  arrange(desc(y), x)

# Remove 4 cells from the very bottom
cross_grid <-
  cross_grid |>
  anti_join(
    tibble(
      x = c(8, 9, 15, 16,
            8, 16,
            8, 9, 15, 16,
            8, 16),
      y = c(1, 1, 1, 1,
            2, 2,
            35, 35, 35, 35,
            34, 34)
    ),
    by = c("x", "y")
  )

nrow(cross_grid)

ggplot(cross_grid, aes(x, y)) +
  geom_point(size = 4) +
  coord_equal() +
  theme_void()

cross_grid <- cross_grid |>
  mutate(
    group = waffle_data$group[seq_len(n())]
  )

ggplot(cross_grid, aes(x = x, y = y, fill = group)) +
  geom_waffle(tile_shape = 'square', size = 2, show.legend = FALSE,
              colour = NA) + 
  coord_equal() +
  scale_fill_manual(values = c("gold","red", "gray60", "gray90")) +
  theme_waffle() +
  theme(panel.background = element_rect(fill = "#FFF7EB"),
        plot.background = element_rect(fill = "#FFF7EB"),
        legend.background = element_rect(fill = "#FFF7EB"),
        plot.title = element_markdown(size = 14, face = "bold"),
        plot.subtitle = element_markdown(size = 12)) +
  labs(x = "", y = "",
       title = "Most Catholic miracles occur in <span style='color:gray60;'> non-Catholic majority </span> countries",
       subtitle = "Though over a quarter of all miracles occured in <span style='color:gold;'><b> Italy </b></span>, more than all other<br> 
       <span style='color:red;'> <b>Catholic majority </b></span> countries combined.  <span style='color:gray80;'><b>
       Unknown </b></span> locations included. <br>Each square represents 5 miracles."
       )

ggsave("2026-48/miracles.png")
