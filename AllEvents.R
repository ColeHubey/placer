library(readr)
library(dplyr)
library(tidyr)

build_event_table <- function(
    year,
    events,
    top_n = 25,
    ranks = 1:25
) {
  
  if (length(events) == 0) {
    return(NULL)
  }
  
  load_event <- function(event) {
    
    file <- paste0(
      "data/SpecificEvents/Event Visitors By Origin ",
      event,
      " ",
      year,
      " zcta.csv"
    )
    
    if (!file.exists(file)) {
      
      return(
        tibble(
          City = character(),
          Value = numeric(),
          Pct = numeric()
        ) %>%
          rename(
            !!event := Value,
            !!paste0(event, "Pct") := Pct
          )
      )
      
    }
    
    read_csv(
      file,
      col_types = cols(
        `% of Visits` = col_number(),
        Visits = col_number(),
        `% YoY Change in Visits` = col_number()
      )
    ) %>%
      group_by(City) %>%
      summarise(
        Visits = sum(Visits, na.rm = TRUE),
        Pct = sum(`% of Visits`, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      rename(
        !!event := Visits,
        !!paste0(event, "Pct") := Pct
      )
    
  }
  
  event_tables <- lapply(
    events,
    load_event
  )
  
  Reduce(
    function(x, y) full_join(x, y, by = "City"),
    event_tables
  ) %>%
    mutate(
      across(
        -City,
        ~ replace_na(.x, 0)
      )
    ) %>%
    mutate(
      TotalVisits = rowSums(
        across(
          all_of(events)
        ),
        na.rm = TRUE
      )
    ) %>%
    arrange(desc(TotalVisits)) %>%
    slice_head(n = top_n) %>%
    mutate(
      Rank = row_number()
    ) %>%
    filter(
      Rank %in% ranks
    ) %>%
    mutate(
      across(
        all_of(events),
        as.integer
      ),
      across(
        ends_with("Pct"),
        ~ round(.x, 2)
      )
    ) %>%
    select(
      Rank,
      City,
      everything(),
      -TotalVisits
    )
  
}

all2024 <- function(
    top_n = 25,
    ranks = 1:25
) {
  
  build_event_table(
    year = 2024,
    events = c(
      "Chautauqua",
      "Regatta",
      "SSCB"
    ),
    top_n = top_n,
    ranks = ranks
  )
  
}

all2025 <- function(
    top_n = 25,
    ranks = 1:25
) {
  
  build_event_table(
    year = 2025,
    events = c(
      "Chautauqua",
      "Regatta",
      "SSCB",
      "Unbroken"
    ),
    top_n = top_n,
    ranks = ranks
  )
  
}

all2026 <- function(
    top_n = 25,
    ranks = 1:25
) {
  
  build_event_table(
    year = 2026,
    events = c(
      "Chautauqua",
      "Regatta",
      "SSCB",
      "Unbroken"
    ),
    top_n = top_n,
    ranks = ranks
  )
}
