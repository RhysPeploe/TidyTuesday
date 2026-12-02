tuesdata <- tidytuesdayR::tt_load(2026, week = 48)

library(tidyverse)

catholic_miracles <- tuesdata$catholic_miracles

library(readxl)
library(worlddatr)
library(ggwaffle)
library(janitor)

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
  ))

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
  theme(panel.background = element_rect(fill = "#ffdb9f"),
        plot.background = element_rect(fill = "#ffdb9f"),
        legend.background = element_rect(fill = "#ffdb9f")) +
  labs(x = "", y = "")
