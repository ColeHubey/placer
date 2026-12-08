library(readr)
library(dplyr)
library(ggplot2)

correlation_data <- function(year, event1, event2) {
  if (
    year == 2024 &&
    ("Unbroken" %in% c(event1, event2))
  ) {
    return(NULL)
  }
  build_event_table(
    year = year,
    events = c(event1, event2),
    top_n = 100000
  )
  
}

correlation_plot <- function(year, event1, event2) {
  
  df <- correlation_data(year, event1, event2)
  df2 <- df %>% slice(-c(1, 2))
  
  xcol <- event1
  ycol <- event2
  
  ggplot(
    df2,
    aes_string(
      x = xcol,
      y = ycol
    )
  ) +
    geom_point() +
    geom_text(
      aes(label = City),
      hjust = -0.1,
      vjust = 0.5,
      size = 3
    ) +
    geom_smooth(
      method = "lm",
      se = FALSE,
      color = "red"
    ) +
    labs(
      title = paste(event1, "vs", event2),
      x = event1,
      y = event2
    )
  
}

correlation_value <- function(year, event1, event2) {
  
  df <- correlation_data(year, event1, event2) %>%
    slice(-c(1, 2))
  
  xcol <- event1
  ycol <- event2
  
  cor(
    df[[xcol]],
    df[[ycol]],
    use = "complete.obs"
  )
  
}
