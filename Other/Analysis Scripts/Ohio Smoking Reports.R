library(tidyverse)
library(scales)

# Ohio workplace smoking reports
# Source: Data Ohio
# https://data.ohio.gov/wps/portal/gov/data/view/workplace-smoking-complaints-report
## This Data refreshed in 12/31/2026

Smoking_complaints <- read_csv("Other/Data/complaintviolationreport.csv")

# Question 1
# How many complaints by year?
Smoking_complaints_v2 <-Smoking_complaints %>% 
  mutate(date_fmt = mdy(ALLEGEDVIOLATIONDATE)) %>%
  mutate(year = as_factor(year(date_fmt))) %>% 
  mutate(month = month(date_fmt))

ggplot(Smoking_complaints_v2,aes(x=year))+
  geom_bar(fill="darkblue")+
  scale_y_continuous(labels = label_number(scale_cut = cut_short_scale()))+
  labs(x="Year",y="Complaints",title = "Ohio Workplace Smoking Complaints")+
  theme_bw()+
  theme(axis.text.x = element_text(angle = 45),
        panel.grid = element_blank(),
        panel.border = element_blank(),
        plot.title = element_text(hjust = 0.5))

table(Smoking_complaints_v2$year)
complaint_counts_table <- Smoking_complaints_v2 %>% 
  group_by(year) %>% 
  summarise(count= n()) %>% 
  arrange(desc(count))




# Question 2
# What counties have the most complaints?
complaint_county_counts_table <- Smoking_complaints_v2 %>% 
  group_by(COUNTY) %>% 
  summarise(count= n()) %>% 
  arrange(desc(count))


ggplot(Smoking_complaints_v2 %>% filter(COUNTY != is.na(COUNTY)), aes(x=fct_infreq(COUNTY)))+
  geom_bar(fill="darkblue")+
  theme_bw()+
  labs(x="County",y="Reported Counts",title = "Smoking Complaints by County")+
  theme(axis.text.x = element_text(angle = 90),
        panel.grid = element_blank(),
        panel.border = element_blank(),
        plot.title = element_text(hjust = 0.5))