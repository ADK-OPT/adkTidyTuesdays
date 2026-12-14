library(tidyverse)
clean_table <- readr::read_csv('https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-12-15/clean_table.csv')


# Question 1
## How Many women have been named Person of the Year (POTY) by Time Magazine compared to men?
table(clean_table$gender)

clean_table  %>% 
  count(gender)
#   gender                    n
#   <chr>                 <int>
# 1 Group, idea or object    20
# 2 Man                      78
# 3 Woman                     8

clean_table %>% 
  group_by(gender) %>% 
  summarise(count = n())



# Question 2
## What kinds of roles have POTY had throughout the decades?
### For example, look at key words like "President", "Athlete", "CEO", etc. and see if there are patterns throughout the years.


# Question 3
## How many were under 30 when named POTY?
### Winners not  including group,idea, or object
v1_under30 <- clean_table %>% 
  filter(gender != "Group, idea or object") %>% 
  mutate(lifetime = str_replace(lifetime,"Born ",replacement = "")) %>% 
  separate_wider_delim(lifetime, 
                     delim = "–", #hypven vs dash
                     names = c("born", "dead_current"),too_few = "align_start") %>% 
  mutate(dead_current = case_when(is.na(dead_current) ~ "2026", TRUE ~ dead_current)) %>%
  mutate(across(c(born,dead_current), as.numeric)) %>% 
  mutate(age = dead_current - born) %>% 
  mutate(age_at_POTY= year - born)

v1_under30 %>% 
  filter(age_at_POTY <= 30)

# this excludes Apollo 8 astronauts that were listed in one line. 
