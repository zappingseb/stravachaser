#' City Selection Module

#' UI Function to select a city + Range
#' 
#' @param id \code{character} ID of the element
#' @param selected \code{character} Name of the city that shall be selected
#' @param selections \code{character}  named vector to allow cities to go into
#'    the select input
#' 
#' @author Sebastian Wolf
#' @import shiny 
citySelect <- function(id, selected = "London", selections = c(
  "London" = "London",
  "Paris" = "Paris",
  "Berlin" = "Berlin",
  "Munich" = "Munich"
)) {
  # Create a namespace function using the provided id
  ns <- NS(id)
  
  div(class="city-select",
    selectInput(ns("name"), "", choices = selections ,selected = selected),
    sliderInput(ns("radius"), label = "Radius (km)",min = 1,max=30,value=20)
   # textOutput(ns("mytext"))
  )
  
}


#' city Module server function
#' 
#' @param input shiny input object
#' @param output shiny output object
#' @param session shiny session 
#' 
#' @return The data for all segments of the city
#' 
#' @importFrom glue glue
#' @import leaflet
#' @importFrom rlang .data
city <- function(input, output, session) {
  
  # Get the radius in km
  radius <- eventReactive(input$radius, {
    input$radius*1000
  })
  
  # Derive the data of the strava segments within the radius
  segment_data <- reactive({
    output_table <- city_segments(input$name, radius())
    output_table$city_name <- input$name
    output_table$radius <- radius()
    
    return(output_table)
  })
  
 # output$mytext <- renderText(paste0("You see ",segment_nr()," segments."))
  
  return(
    segment_data
  )
}

