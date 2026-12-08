library(readr)
library(dplyr)
library(ggplot2)

unbroken_plot <- function(
    show_lm = FALSE,
    top_n = 10,
    ranks = 1:10
) {
  
  Origin_Unbroken_2025 <- read_csv(
    "data/SpecificEvents/Event Visitors By Origin Unbroken 2025 zcta.csv",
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
  
  Origin_Unbroken_2026 <- read_csv(
    "data/SpecificEvents/Event Visitors By Origin Unbroken 2026 zcta.csv",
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
  
  OriginAll <- bind_rows(
    mutate(Origin_Unbroken_2025, Year = 2025),
    mutate(Origin_Unbroken_2026, Year = 2026)
  )
  
  ranked_cities <- Origin_Unbroken_2026 %>%
    arrange(desc(Visits)) %>%
    slice_head(n = top_n)
  
  selected_cities <- ranked_cities %>%
    slice(ranks) %>%
    pull(City)
  
  city_order <- ranked_cities %>%
    slice(ranks) %>%
    pull(City)
  
  top_long <- OriginAll %>%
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
      title = "Unbroken Visits",
      x = "Year",
      y = "Visits (log scale)"
    )
  
  if (show_lm) {
    p <- p +
      geom_smooth(
        method = "lm",
        se = FALSE,
        linewidth = 0.75
      )
  }
  
  p
}

unbroken_numbers <- function(
    top_n = 10,
    ranks = 1:10
) {
  
  Origin_Unbroken_2025 <- read_csv(
    "data/SpecificEvents/Event Visitors By Origin Unbroken 2025 zcta.csv",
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
  
  Origin_Unbroken_2026 <- read_csv(
    "data/SpecificEvents/Event Visitors By Origin Unbroken 2026 zcta.csv",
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
  
  UnbrokenAll <- bind_rows(
    mutate(Origin_Unbroken_2025, Year = 2025),
    mutate(Origin_Unbroken_2026, Year = 2026)
  )
  
  ranked_cities <- Origin_Unbroken_2026 %>%
    arrange(desc(Visits)) %>%
    slice_head(n = top_n)
  
  selected_cities <- ranked_cities %>%
    slice(ranks) %>%
    pull(City)
  
  city_ranks <- ranked_cities %>%
    mutate(Rank = row_number()) %>%
    filter(City %in% selected_cities) %>%
    select(Rank, City)
  
  slopes <- UnbrokenAll %>%
    filter(City %in% selected_cities) %>%
    group_by(City) %>%
    summarise(
      `Visitors/Year` = coef(lm(Visits ~ Year))[2],
      .groups = "drop"
    )
  
  growth <- UnbrokenAll %>%
    filter(City %in% selected_cities) %>%
    arrange(Year) %>%
    group_by(City) %>%
    summarise(
      `Growth %/Year` =
        (((last(Visits) / first(Visits)) ^
            (1 / (n() - 1))) - 1) * 100,
      .groups = "drop"
    )

  table_2025 <- Origin_Unbroken_2025 %>%
    filter(City %in% selected_cities) %>%
    rename(`2025` = Visits)
  
  table_2026 <- Origin_Unbroken_2026 %>%
    filter(City %in% selected_cities) %>%
    rename(`2026` = Visits)
  
  table_2026 %>%
    left_join(table_2025, by = "City") %>%
    left_join(slopes, by = "City") %>%
    left_join(growth, by = "City") %>%
    left_join(city_ranks, by = "City") %>%
    arrange(desc(`2026`)) %>%
    mutate(
      `2025` = as.integer(round(`2025`)),
      `2026` = as.integer(round(`2026`)),
      `Net Gain` = `2026` - `2025`,
      `Visitors/Year` = round(`Visitors/Year`, 1),
      `Growth %/Year` = round(`Growth %/Year`, 1)
    ) %>%
    arrange(Rank) %>%
    select(
      Rank,
      City,
      `2025`,
      `2026`,
      `Net Gain`,
      `Growth %/Year`,
      `Visitors/Year`
    )
}