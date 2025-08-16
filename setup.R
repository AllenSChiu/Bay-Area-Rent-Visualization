library(tidyverse)

rent = readr::read_csv('https://raw.githubusercontent.com/rfordatascience/tidytuesday/master/data/2022/2022-07-05/rent.csv')

# view(rent)
# n_distinct(rent$city)
# rent_noNa = rent %>%
#   filter(!is.na(sqft)) %>%
#   arrange(desc(sqft))
# view(rent_noNa)
# 
# quantile(rent_noNa$sqft)

rent = rent %>%
  select(-c("post_id","date","nhood", "county", 'baths', "room_in_apt", 
            "address","lat","lon","title", "descr", "details")) %>%
  arrange(beds) %>%
  filter(!is.na(price)) %>%
  filter(!is.na(sqft)) %>%
  filter(!is.na(beds))

count(readr::read_csv('https://raw.githubusercontent.com/rfordatascience/tidytuesday/master/data/2022/2022-07-05/rent.csv'))
count(rent)
quantile(rent$sqft)
quantile(rent$sqft, 0.99)
view(rent %>%
       arrange(desc(sqft)))

# view(rent %>%
#        filter(beds > 1) %>%
#        arrange(sqft))

# view(rent %>%
#        arrange(desc(beds)))



write_csv(x = rent, file = "data/rent.csv")

rent %>%
  group_by(year) %>%
  summarise(avgPrice = mean(price)) %>%
  ggplot() +
  aes(x = year, y = avgPrice) +
  geom_line()

# go back to around 1:03:00 in the video for bedrooms depend on sqft
# 1:05:40 reactive() possibly change beds to single select?