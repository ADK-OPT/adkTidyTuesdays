
library(tidyverse)

apc <- readr::read_csv('https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-12-29/apc.csv')
countries <- readr::read_csv('https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-12-29/countries.csv')
oecd <- readr::read_csv('https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-12-29/oecd.csv')


apc_oced <- left_join(apc,oecd,by="source_id")


# Which publishers make the most from APCs, and does it come from gold or hybrid journals?
ggplot(apc_oced, aes(x=parent_publisher.x,y=apc_upper_total,color=parent_publisher.x))+
  geom_col()

# How have APCs changed over this period?
q2 <- apc_oced  %>% 
  mutate(apc_rate = apc_total/n_doi)

ggplot(q2, aes(x=pub_year.y,y=apc_rate))+
  geom_point()+
  facet_wrap(vars(parent_publisher.x))

# Which disciplines pay the most to publish open access?
ggplot(q2, aes(x=pub_year.y,y=apc_rate,color=oecd_major))+
  geom_point()
