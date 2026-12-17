#' Calculate the distance between two places in m
#' 
#' @param points_from \code{data.frame} A data frame with a 'lng' at 'lat' column
#'  containing a list of points from where the distance shall be calculated
#' @param points_to \code{data.frame} A data frame with a 'lng' at 'lat' column
#'  with just a single point that the distance shall be calculated to
#' @import RANN tibble
#' @importFrom sp proj4string coordinates spTransform CRS
#' @details 
#' 
#' Can be found at https://stackoverflow.com/questions/39454249/checking-whether-coordinates-fall-within-a-given-radius?noredirect=1&lq=1
#' 
#' @return A table of the distances inside the 'nn.dists' column of the table for each point of the \code{points_from} input
#' 
#' @export
#' @author Sebastian Wolf \email{sebastian@@mail-wolf.de} 
calc_distance <- function(
  points_from = data.frame(lng=c(),lat=c()),
  points_to = data.frame(lng=c(),lat=c())
){
  if(!"lng" %in% names(points_to)){
    stop("longitude needed in 'points_to' as lng")
  }
  if(!"lat" %in% names(points_to)){
    stop("latitude needed in 'points_to' as lat")
  }
  
  if(!"lng" %in% names(points_from)){
    stop("longitude needed in 'points_from' as lng")
  }
  if(!"lat" %in% names(points_from)){
    stop("latitude needed in 'points_from' as lat")
  }
  
  ## First define a function from Josh OBrien's answer to convert
  ## a longitude to its UTM zone
  long2UTM <- function(long) {
    (floor((long + 180)/6) %% 60) + 1
  }
  
  ## Assuming that all points are within a zone (within 6 degrees in longitude),
  ## we use the first shop's longitude to get the zone.
  z <- long2UTM(points_from[ceiling(dim(points_from)[1]/2),"lng"])
  
  ## Only points close to 'points_to' can be within a city radius. Projecting
  ## all points costs several hundred MB of memory, so all others are skipped
  ## and get an infinite distance. The margin (in degrees) is far larger than
  ## the maximum radius of the app (30 km).
  margin_lat <- 1.5
  margin_lng <- 3
  n_from <- dim(points_from)[1]
  near <- which(
    !is.na(points_from$lat) & !is.na(points_from$lng) &
      points_from$lat >= min(points_to$lat) - margin_lat &
      points_from$lat <= max(points_to$lat) + margin_lat &
      points_from$lng >= min(points_to$lng) - margin_lng &
      points_from$lng <= max(points_to$lng) + margin_lng
  )
  res <- list(
    nn.idx = matrix(NA_integer_, nrow = n_from, ncol = 1),
    nn.dists = matrix(Inf, nrow = n_from, ncol = 1)
  )
  if (length(near) == 0) {
    return(res)
  }
  
  ## convert the bus lat/long coordinates to UTM for the computed zone
  ## using the other Josh O'Brien linked answer
  bus2 <- as.data.frame(points_from[near,c("lng","lat")])
  names(bus2) <- c("lng","lat")
  
  sp::coordinates(bus2) <- c("lng", "lat")
  sp::proj4string(bus2) <- sp::CRS("+proj=longlat +datum=WGS84")
  bus.xy <- sp::spTransform(bus2, sp::CRS(paste0("+proj=utm +zone=",z," ellps=WGS84")))
  
  # Create a Pointsmap
  points_to <- points_to[,c("lng","lat")]
  sp::coordinates(points_to) <- c("lng", "lat")
  sp::proj4string(points_to) <- sp::CRS("+proj=longlat +datum=WGS84")
  city.xy <- sp::spTransform(points_to, sp::CRS(paste0("+proj=utm +zone=",z," ellps=WGS84")))
  
  ## Compile the distance between Berlin and all Segments
  res_near <- nn2(city.xy@coords, bus.xy@coords,1)
  res$nn.idx[near, 1] <- res_near$nn.idx[, 1]
  res$nn.dists[near, 1] <- res_near$nn.dists[, 1]
  return(res)
}

#' Function returning the lines of strava segments within a city radius
#'
#' @param city Name of the city
#' @param radius Radius in m
#' 
#' @export
#' @details To use this function you need to call \code{data(all_data_table_strava)}
#' 
#' For the cities of the app the distances are pre-calculated (see
#' \code{_dev/precalculate_city_distances.R}), so this is just a filter.
#' Any other city or radius is calculated on the fly.
calc_distance_city_stravasegments <- function(city = "London", radius = 3000){
  
  precalculated <- city_segment_distances[[city]]
  if (!is.null(precalculated) &&
      radius <= city_segment_max_radius &&
      city_segment_rows == nrow(stravachaser::all_data_table_strava)) {
    return(precalculated$index[precalculated$distance <= radius])
  }
  
  points_to <- geocode_limited(city) # old colde:prettymapr::geocode(city)[1,c("lon","lat")]
  
  points_to$lng <- points_to$lon
  
  distance <- calc_distance(
    points_from = stravachaser::all_data_table_strava,
    points_to = points_to
  )
  
  segment_indeces <- which(distance$nn.dists <= radius)
  
  return(segment_indeces)
}

#' Segments with a leaderboard within a city radius
#' 
#' For the cities of the app the segments are pre-calculated (see
#' \code{_dev/precalculate_city_distances.R}). In this case the large
#' \code{all_data_table_strava} data set is not loaded at all, which saves
#' several hundred MB of memory.
#'
#' @param city Name of the city
#' @param radius Radius in m
#' 
#' @return The rows of \code{all_data_table_strava} within the radius that
#'   have an average speed and a location
city_segments <- function(city = "London", radius = 3000){
  
  precalculated <- city_segment_data[[city]]
  if (!is.null(precalculated) && radius <= city_segment_max_radius) {
    return(
      precalculated[precalculated$city_distance <= radius, names(precalculated) != "city_distance"]
    )
  }
  
  segment_indeces <- calc_distance_city_stravasegments(city, radius) %>% intersect(
    which(as.numeric(stravachaser::all_data_table_strava$average)>0)) %>%
    intersect(
      which(!is.na(stravachaser::all_data_table_strava$lng))
    )
  
  return(stravachaser::all_data_table_strava[segment_indeces,])
}

#' Calculate the score for a given segment
#' 
#' SCORE is calculated as MEDIAN + ELEVATION_STATS * 0.5 * CLIMB
#' OR AVERAGE + ELEVATION_STATS * 0.5 * CLIMB
#' 
#' CLIMB shall represent the average slope of the segment
#' 
#' @param statistics \code{med} or \code{avg}
#' @param elevation_factor \code{numeric} between 0 and 5
#' @param city_data_sets \code{data.frame} DF containing columns 'median', 'average' and 'climb' 
#' 
#' @return  \code{city_data_sets} with an an additional column 'score'
#' 
#' @importFrom rlang .data
#' @importFrom stats median
#' @author Sebastian Wolf
#' @export
calc_score <- function(statistics = "med", elevation_factor = 1,  city_data_sets = data.frame(median=c(),average=c(),climb=c()) ){
  switch(
    statistics,
    "med" = city_data_sets %>% dplyr::mutate(score = as.numeric(.data$median)) %>%
      dplyr::filter(.data$score>0) %>% dplyr::filter(.data$score<100) %>% 
      dplyr::mutate(score = .data$score + abs(!!elevation_factor*0.1*.data$climb)),
    "avg" = city_data_sets %>% dplyr::mutate(score = as.numeric(.data$average)) %>%
      dplyr::filter(.data$score>0)  %>% dplyr::filter(.data$score<100) %>% 
      dplyr::mutate(score = .data$score + abs(!!elevation_factor*0.1*.data$climb))
  )
}

geocode_limited <- function(city_name){
  
  switch(city_name,
         "London" = data.frame("lon" =  -0.1276474, "lat" = 51.50732),
         "Berlin" = data.frame("lon" =  13.38886, "lat" = 52.51704),
         "Paris" = data.frame("lon" =  2.351499, "lat" = 48.85661),
         "Munich" = data.frame("lon" =  11.57538, "lat" = 48.13711)
         
         )
  
}