# Pre-calculates everything the app needs from `all_data_table_strava` and
# stores it as internal package data (R/sysdata.rda):
#
# - the distance of every STRAVA segment to the center of each city
# - the segments the app shows per city (with an average speed and a location)
# - the statistics of the "About" page
#
# The app then never loads the full data set (421,685 rows, about 240 MB in
# memory), it only filters the small per-city tables by radius.
#
# Run from the package root, with the package installed, whenever
# `all_data_table_strava` or the list of cities changes:
#
#   Rscript _dev/precalculate_city_distances.R [output file]

output_file <- commandArgs(trailingOnly = TRUE)[1]
if (is.na(output_file)) output_file <- "R/sysdata.rda"

cities <- c("London", "Berlin", "Paris", "Munich")

# Largest radius (m) the app offers (radius slider in R/city.R: 30 km)
city_segment_max_radius <- 30000

city_segment_rows <- nrow(stravachaser::all_data_table_strava)

city_segment_distances <- lapply(
  stats::setNames(cities, cities),
  function(city) {
    points_to <- stravachaser:::geocode_limited(city)
    points_to$lng <- points_to$lon
    distance <- stravachaser::calc_distance(
      points_from = stravachaser::all_data_table_strava,
      points_to = points_to
    )$nn.dists[, 1]
    index <- which(distance <= city_segment_max_radius)
    data.frame(index = index, distance = distance[index])
  }
)

print(sapply(city_segment_distances, nrow))

# The rows the app shows per city: segments with an average speed and a
# location, including their distance to the city center
all_data <- stravachaser::all_data_table_strava
usable <- intersect(
  which(as.numeric(all_data$average) > 0),
  which(!is.na(all_data$lng))
)
city_segment_data <- lapply(city_segment_distances, function(distances) {
  keep <- distances$index %in% usable
  segments <- all_data[distances$index[keep], ]
  segments$city_distance <- distances$distance[keep]
  segments
})

print(sapply(city_segment_data, nrow))

# Statistics of the whole data set shown on the "About" page
mean_speed <- function(column) {
  average <- as.numeric(all_data[[column]])
  average <- average[!is.na(average)]
  average <- average[average > 0]
  average <- average[average < 100]
  as.character(round(mean(average), 2))
}
distance <- as.numeric(all_data$distance)
distance <- distance[!is.na(distance)]
distance <- distance[distance > 0]
about_statistics <- list(
  average = mean_speed("average"),
  average_M = mean_speed("average_M"),
  average_F = mean_speed("average_F"),
  distance = as.character(round(mean(distance), 2)),
  variables = ncol(all_data)
)

print(unlist(about_statistics))

save(
  city_segment_distances, city_segment_max_radius, city_segment_rows,
  city_segment_data, about_statistics,
  file = output_file, compress = "xz", version = 2
)
