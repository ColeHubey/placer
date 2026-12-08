library(dplyr)
library(fmsb)

radar_plot <- function(year, city) {
  
  events <- c(
    "Chautauqua",
    "Regatta",
    "SSCB",
    "Unbroken"
  )
  
  df <- build_event_table(
    year = year,
    events = events,
    top_n = 100000,
    ranks = 1:100000
  )
  
  required_cols <- c(
    "ChautauquaPct",
    "RegattaPct",
    "SSCBPct",
    "UnbrokenPct"
  )
  
  for(col in required_cols) {
    if(!(col %in% names(df))) {
      df[[col]] <- 0
    }
  }
  
  city_data <- df %>%
    filter(City == city)
  
  if(nrow(city_data) == 0) {
    
    values <- data.frame(
      ChautauquaPct = 0,
      RegattaPct = 0,
      SSCBPct = 0,
      UnbrokenPct = 0
    )
    
  } else {
    
    values <- city_data %>%
      select(
        ChautauquaPct,
        RegattaPct,
        SSCBPct,
        UnbrokenPct
      )
    
  }
  
  max_city_value <- max(
    unlist(values),
    na.rm = TRUE
  )
  
  if(max_city_value > 0) {
    
    values <- values %>%
      mutate(
        across(
          everything(),
          ~ (.x / max_city_value) * 100
        )
      )
    
  }
  
  radar_df <- data.frame(
    rbind(
      c(100, 100, 100, 100),
      c(0, 0, 0, 0),
      values
    )
  )
  
  colnames(radar_df) <- c(
    "Chautauqua",
    "Regatta",
    "SSCB",
    "Unbroken"
  )
  
  radarchart(
    radar_df,
    axistype = 1,
    seg = 5,
    pcol = "#d73027",
    pfcol = rgb(
      215,
      48,
      39,
      alpha = 80,
      maxColorValue = 255
    ),
    plwd = 3,
    cglcol = "red",
    cglty = 1,
    cglwd = 0.8,
    vlcex = 1.2
  )
  
  title(
    main = paste(
      city,
      "-",
      year,
      "Event Profile (Normalized)"
    )
  )
  
  legend(
    "topright",
    legend = c(
      paste(
        "Strongest Event =",
        round(max_city_value, 2),
        "%"
      )
    ),
    bty = "n"
  )
  
}