treasure <- readr::read_csv('https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-12-22/treasure.csv')

library(tidyverse)

# Question 1
## Which areas contain the most treasure?
treasure %>% 
  group_by(Area) %>% 
  summarise(count = n(),sum(n)) %>% 
  arrange(desc(`sum(n)`))

# Question 2
## Did Covid-19 lockdowns have an impact on the amount of treasure found?
### Answer: It appears that the number of finds was not impacted by coivd.
###         There was increase from 2019 to 2020, but overall increase in treasure finds
treasure %>% 
  group_by(Year) %>% 
  summarise(year_count = sum(n)) %>% 
  arrange(desc(year_count))

ggplot(treasure,aes(x=Year,y=n))+
  geom_col()


# Question 3
## Which areas are increasing in finds and which are decreasing?
ggplot(treasure,aes(x=Year,y=n))+
  geom_col()+
  facet_wrap(vars(Area))