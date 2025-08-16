calc_average = function(data) {
  data %>%
    group_by(year) %>%
    summarise(avgPrice = round(mean(price), 2))
}