# Pre-calculates the distance of every STRAVA segment to the center of each
# city of the app and stores it as internal package data (R/sysdata.rda).
#
# The app then only filters this table by radius instead of projecting all
# segments on every request (which needs several hundred MB of memory).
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

save(
  city_segment_distances, city_segment_max_radius, city_segment_rows,
  file = output_file, compress = "xz", version = 2
)
