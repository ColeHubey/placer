# This file shows some basic data processing steps.
# It also produces files for use by the shiny app and RMarkdown report

library(hanoverbase)
library(readr)
library(tigris)
library(zipcodeR)
library(sf)

# Now we will pull in the normal weekends. We have names that vary with 2 things:
# The year (2024, 2025, 2026) and the month (January, April, July, October)

## NOTE: For this to work you need to rename those file names that say By with
## a capital B, and instead lower-case it to "by" for consistency.
readNormal <- function(year, month) {
  # We form the path by pasting together the common parts and the year and month values
  path <- paste0("data/WholeMarketWeekend/Market Visitors by Origin ", month, " ", year ,".csv")
  data <- read_csv(path, na=c("N/A", "NA", ""), 
                   col_types = cols(`% of Visits` = col_number(), 
                                    `Visits` = col_number(), 
                                    Zipcode = col_character()))
  # We add the specific year/month as columns
  data$Year <- year
  data$Month <- month
  # Last thing executed is returned. invisible prevents it from getting printed
  invisible(data)
}

years <- c(2024, 2025, 2026)
months <- c("January", "April", "July", "October")
# This does the magic of generating all 12  combinations, run the function, 
# on each combination and row-bind the results
weekends <- expand_grid(year = years, month = months) |>
  pmap(readNormal) |>
  list_rbind()
# This weekends is our main dataset. We'll save it so we can load it up later.
save(weekends, file="weekends.rda")

weekendsByState <- weekends %>% group_by(State) %>% summarise(Visits = sum(Visits, na.rm=TRUE))
weekendsByStateMonthYear <- weekends %>% group_by(Year, Month, State) %>% summarise(Visits = sum(Visits, na.rm=TRUE))
# To average we don't use "mean" because some states might not show up on each year/month combination
# So we instead add values then divide by the expected 12
weekendsByStateAvg <- weekendsByStateMonthYear %>% group_by(State) %>% summarise(VisitsAvg = sum(Visits, na.rm=TRUE)/12, VisitsMax=max(Visits, na.rm=TRUE))
# This included both average and max for comparison. We will create a new dataset that turns those into one column:
# but first we drop states where the max #visits is less than 20
weekendsByStateAvgVsMax <- weekendsByStateAvg |> 
  subset(VisitsMax >= 20)  |>
  pivot_longer(cols=c("VisitsAvg", "VisitsMax"), 
               names_to="Value Type", 
               names_prefix="Visits",
               values_to="Visits")

# States where max is far from average are interesting. They are states with a single entry
ggplot(weekendsByStateAvgVsMax) + aes(y=reorder(State, Visits), x=Visits, color=`Value Type`) + 
  geom_point() +
  scale_x_log10( breaks = c(32, 64, 128), labels = scales::label_comma() )

# States that appeared in only 1-2 periods will show up high on this graph:
ggplot(weekendsByStateAvg) + aes(y=reorder(State, VisitsMax/VisitsAvg), x=VisitsMax/VisitsAvg) + geom_point()

###############################################################################
# Interesting story? States with few but large occurrences

# Let's look at how often states show up for each kind of data. We expect 12 for regular cases
tally(~State, data=weekendsByStateMonthYear) %>% sort()
# Of interest: Those that show up with just a few
rareStates <- names(which(tally(~State, data=weekendsByStateMonthYear) < 4))
rareStatesData <- subset(weekendsByStateMonthYear, State %in% rareStates)
rareStatesDataByCity <- subset(weekends, State %in% rareStates & Visits > 0) |>
  group_by(City, State, Month, Year) |> 
  summarise(Visits = sum(Visits, na.rm=TRUE))

ggplot(rareStatesDataByCity) + aes(x=Visits, y=reorder(paste(City, State, Month, Year), Visits)) + geom_point()


########################################################################
# Generating a map

options(tigris_use_cache = TRUE)
in_zips <- zctas(cb = TRUE, year = 2020, starts_with = c("46", "47"))
map_df <- in_zips %>%
  left_join(weekends, by = c("ZCTA5CE20" = "Zipcode"))

ggplot(map_df) +
  aes(fill = log10(Visits)) +
  geom_sf(color = "white", linewidth = 0.1) +
  scale_fill_viridis_c(option = "plasma", na.value = "grey90", name = "Count") +
  theme_void()

hanoverMadisonZips <- c(47243, 47250)

# Same map with madison and hanover removed
ggplot(map_df %>% subset( !(ZCTA5CE20 %in% hanoverMadisonZips))) +
  aes(fill = log10(Visits)) +
  geom_sf(color = "white", linewidth = 0.1) +
  scale_fill_viridis_c(option = "plasma", na.value = "grey90", name = "Count") +
  theme_void()

madison <- subset(weekends, City == "Madison" & State == "IN")

# Now we'll generate a tri-state area map
target_states <- c("IN", "OH", "KY")

# Fetch boundaries for those states
state_bounds <- states(cb = TRUE, year = 2020) %>% filter(STUSPS %in% target_states)

# Fetch 2020 ZCTAs (pre-filtering with starts_with speeds up the download)
# IN = 46-47, OH = 43-45, KY = 40-42
region_zips <- zctas(
  cb = TRUE, 
  year = 2020, 
  starts_with = c("40", "41", "42", "43", "44", "45", "46", "47")
) %>%
  # Keep only ZCTAs that fall within or touch your target states
  st_filter(state_bounds)

# Plot ZIP codes with thicker state borders overlaid for clarity
# This also filters the coords to within about 70 miles
ggplot() +
  geom_sf(aes(fill=log10(Visits)), data = region_zips %>%
            left_join(weekends, by = c("ZCTA5CE20" = "Zipcode"))
          , color = "white", linewidth = 0.05) +
  geom_sf(data = state_bounds, fill = NA, color = "black", linewidth = 0.6) +
  scale_fill_viridis_c(option = "plasma", na.value = "grey90", name = "Count") +
  coord_sf(
    xlim = madison$lng[1] + c(-1, 1),  # Longitude (West to East)
    ylim = madison$lat[1] + c(-1, 1)     # Latitude (South to North)
  ) +
  theme_void()

#########################################################

