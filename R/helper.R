filter_pixar_films = function(data, date_range, pg) {
  data = data %>%
    filter(release_date >= date_range[1],
           release_date <= date_range[2])
  
  if (!pg) {
    data = data %>%
      filter(film_rating == "G")
  }
  return(data)
}