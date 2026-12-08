library(readr)
library(dplyr)
library(tidyr)
library(ggplot2)

SSCB_plot <- function(
    show_lm = FALSE,
    top_n = 10,
    ranks = 1:10
) {
  
  SSCB_2022 <- read_csv(
    "data/SpecificEvents/Event Visitors By Origin SSCB 2022 zcta.csv",
    col_types = cols(
      Zipcode = col_number(),
      `% of Visits` = col_number(),
      Visits = col_number(),
      `% YoY Change in Visits` = col_number()
    )
  ) %>%
    group_by(City) %>%
    summarise(
      `% of Visits` = sum(`% of Visits`, na.rm = TRUE),
      Visits = sum(Visits, na.rm = TRUE),
      .groups = "drop"
    )
  
  SSCB_2023 <- read_csv(
    "data/SpecificEvents/Event Visitors By Origin SSCB 2023 zcta.csv",
    col_types = cols(
      `% of Visits` = col_number(),
      Visits = col_number(),
      `% YoY Change in Visits` = col_number()
    )
  ) %>%
    group_by(City) %>%
    summarise(
      `% of Visits` = sum(`% of Visits`, na.rm = TRUE),
      Visits = sum(Visits, na.rm = TRUE),
      .groups = "drop"
    )
  
  SSCB_2024 <- read_csv(
    "data/SpecificEvents/Event Visitors By Origin SSCB 2024 zcta.csv",
    col_types = cols(
      `% of Visits` = col_number(),
      Visits = col_number(),
      `% YoY Change in Visits` = col_number()
    )
  ) %>%
    group_by(City) %>%
    summarise(
      `% of Visits` = sum(`% of Visits`, na.rm = TRUE),
      Visits = sum(Visits, na.rm = TRUE),
      .groups = "drop"
    )
  
  SSCB_2025 <- read_csv(
    "data/SpecificEvents/Event Visitors By Origin SSCB 2025 zcta.csv",
    col_types = cols(
      `% of Visits` = col_number(),
      Visits = col_number(),
      `% YoY Change in Visits` = col_number()
    )
  ) %>%
    group_by(City) %>%
    summarise(
      `% of Visits` = sum(`% of Visits`, na.rm = TRUE),
      Visits = sum(Visits, na.rm = TRUE),
      .groups = "drop"
    )
  
  SSCB_2026 <- read_csv(
    "data/SpecificEvents/Event Visitors By Origin SSCB 2026 zcta.csv",
    col_types = cols(
      `% of Visits` = col_number(),
      Visits = col_number(),
      `% YoY Change in Visits` = col_number()
    )
  ) %>%
    group_by(City) %>%
    summarise(
      `% of Visits` = sum(`% of Visits`, na.rm = TRUE),
      Visits = sum(Visits, na.rm = TRUE),
      .groups = "drop"
    )
  
  SSCBAll <- bind_rows(
    mutate(SSCB_2022, Year = 2022),
    mutate(SSCB_2023, Year = 2023),
    mutate(SSCB_2024, Year = 2024),
    mutate(SSCB_2025, Year = 2025),
    mutate(SSCB_2026, Year = 2026)
  )
  
  ranked_cities <- SSCB_2026 %>%
    arrange(desc(Visits)) %>%
    slice_head(n = top_n)
  
  selected_cities <- ranked_cities %>%
    slice(intersect(ranks, seq_len(n()))) %>%
    pull(City)
  
  city_order <- ranked_cities %>%
    slice(intersect(ranks, seq_len(n()))) %>%
    pull(City)
  
  top_long <- SSCBAll %>%
    filter(City %in% selected_cities) %>%
    mutate(
      City = factor(City, levels = city_order)
    )
  
  p <- ggplot(
    top_long,
    aes(
      x = Year,
      y = Visits,
      group = City,
      color = City,
      linetype = City
    )
  ) +
    geom_line(linewidth = 1.2) +
    geom_point(size = 3) +
    scale_y_log10() +
    guides(linetype = "none") +
    labs(
      title = "SSCB Visits",
      x = "Year",
      y = "Visits (log scale)"
    )
  
  if(show_lm) {
    p <- p +
      geom_smooth(
        method = "lm",
        se = FALSE,
        linewidth = 0.75
      )
  }
  
  p
}


SSCB_numbers <- function(
    top_n = 10,
    ranks = 1:10
) {
  
  SSCB_2022 <- read_csv(
    "data/SpecificEvents/Event Visitors By Origin SSCB 2022 zcta.csv",
    col_types = cols(
      Zipcode = col_number(),
      `% of Visits` = col_number(),
      Visits = col_number(),
      `% YoY Change in Visits` = col_number()
    )
  ) %>%
    group_by(City) %>%
    summarise(
      Visits = sum(Visits, na.rm = TRUE),
      .groups = "drop"
    )
  
  SSCB_2023 <- read_csv(
    "data/SpecificEvents/Event Visitors By Origin SSCB 2023 zcta.csv",
    col_types = cols(
      `% of Visits` = col_number(),
      Visits = col_number(),
      `% YoY Change in Visits` = col_number()
    )
  ) %>%
    group_by(City) %>%
    summarise(
      Visits = sum(Visits, na.rm = TRUE),
      .groups = "drop"
    )
  
  SSCB_2024 <- read_csv(
    "data/SpecificEvents/Event Visitors By Origin SSCB 2024 zcta.csv",
    col_types = cols(
      `% of Visits` = col_number(),
      Visits = col_number(),
      `% YoY Change in Visits` = col_number()
    )
  ) %>%
    group_by(City) %>%
    summarise(
      Visits = sum(Visits, na.rm = TRUE),
      .groups = "drop"
    )
  
  SSCB_2025 <- read_csv(
    "data/SpecificEvents/Event Visitors By Origin SSCB 2025 zcta.csv",
    col_types = cols(
      `% of Visits` = col_number(),
      Visits = col_number(),
      `% YoY Change in Visits` = col_number()
    )
  ) %>%
    group_by(City) %>%
    summarise(
      Visits = sum(Visits, na.rm = TRUE),
      .groups = "drop"
    )
  
  SSCB_2026 <- read_csv(
    "data/SpecificEvents/Event Visitors By Origin SSCB 2026 zcta.csv",
    col_types = cols(
      `% of Visits` = col_number(),
      Visits = col_number(),
      `% YoY Change in Visits` = col_number()
    )
  ) %>%
    group_by(City) %>%
    summarise(
      Visits = sum(Visits, na.rm = TRUE),
      .groups = "drop"
    )
  
  SSCBAll <- bind_rows(
    mutate(SSCB_2022, Year = 2022),
    mutate(SSCB_2023, Year = 2023),
    mutate(SSCB_2024, Year = 2024),
    mutate(SSCB_2025, Year = 2025),
    mutate(SSCB_2026, Year = 2026)
  )
  
  ranked_cities <- SSCB_2026 %>%
    arrange(desc(Visits)) %>%
    slice_head(n = top_n)
  
  selected_cities <- ranked_cities %>%
    slice(intersect(ranks, seq_len(n()))) %>%
    pull(City)
  
  city_ranks <- ranked_cities %>%
    mutate(Rank = row_number()) %>%
    filter(City %in% selected_cities) %>%
    select(Rank, City)
  
   slopes <- SSCBAll %>%
    filter(City %in% selected_cities) %>%
    group_by(City) %>%
    summarise(
      `Visitors/Year` = coef(lm(Visits ~ Year))[2],
      `Trend Strength` = summary(lm(Visits ~ Year))$r.squared,
      .groups = "drop"
    )
   
   growth <- SSCBAll %>%
     filter(City %in% selected_cities) %>%
     arrange(Year) %>%
     group_by(City) %>%
     summarise(
       `Growth %/Year` =
         (((last(Visits) / first(Visits)) ^
             (1 / (n() - 1))) - 1) * 100,
       .groups = "drop"
     )
  
  table_2022 <- SSCB_2022 %>%
    filter(City %in% selected_cities) %>%
    rename(`2022` = Visits)
  
  table_2023 <- SSCB_2023 %>%
    filter(City %in% selected_cities) %>%
    rename(`2023` = Visits)
  
  table_2024 <- SSCB_2024 %>%
    filter(City %in% selected_cities) %>%
    rename(`2024` = Visits)
  
  table_2025 <- SSCB_2025 %>%
    filter(City %in% selected_cities) %>%
    rename(`2025` = Visits)
  
  table_2026 <- SSCB_2026 %>%
    filter(City %in% selected_cities) %>%
    rename(`2026` = Visits)
  
  table_2026 %>%
    left_join(table_2025, by = "City") %>%
    left_join(table_2024, by = "City") %>%
    left_join(table_2023, by = "City") %>%
    left_join(table_2022, by = "City") %>%
    left_join(slopes, by = "City") %>%
    left_join(growth, by = "City") %>%
    left_join(city_ranks, by = "City") %>%
    mutate(
      across(`2022`:`2026`, ~ as.integer(round(.))),
      `Net Gain` = `2026` - `2022`,
      `Visitors/Year` = round(`Visitors/Year`, 1),
      `Growth %/Year` = round(`Growth %/Year`, 1),
      `Trend Strength` = round(`Trend Strength`, 3)
    ) %>%
    arrange(Rank) %>%
    select(
      Rank,
      City,
      `2022`,
      `2023`,
      `2024`,
      `2025`,
      `2026`,
      `Net Gain`,
      `Growth %/Year`,
      `Visitors/Year`,
      `Trend Strength`
    )
}