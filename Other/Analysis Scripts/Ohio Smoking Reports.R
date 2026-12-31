library(tidyverse)
library(scales)
library(gt)
library(gtExtras)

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
  labs(x="Year",y="Complaints",title = "Ohio Workplace Smoking Complaints",subtitle = "Complaints as of 12/31/2026",caption = "Source: Data.Ohio.gov")+
  theme_bw()+
  theme(axis.text.x = element_text(angle = 45),
        panel.grid = element_blank(),
        panel.border = element_blank(),
        plot.title = element_text(hjust = 0.5),
      plot.subtitle = element_text(hjust = 0.5))
ggsave(filename = "Smoking Complaints by Year.png",plot = last_plot(),path = "Other/Output/Ohio Smoking Reports Outputs")

table(Smoking_complaints_v2$year)
complaint_counts_table <- Smoking_complaints_v2 %>% 
  group_by(year) %>% 
  summarise(count= n()) %>% 
  arrange(desc(count))

year_table_count <- complaint_counts_table %>% 
  arrange(year) %>% 
  gt() %>% 
  tab_header("Workplace Smoking Complaints by Year") %>% 
  cols_width(count ~ px(90),
            year ~ px(90)) %>% 
  fmt_number(columns = count, decimals = 0) %>% 
  cols_label(year= "Year", count="Complaints")

gtsave(filename = "Smoking Complaints by Year Table.png",data = year_table_count,path = "Other/Output/Ohio Smoking Reports Outputs")


# Question 2
# What counties have the most complaints?
complaint_county_counts_table <- Smoking_complaints_v2 %>% 
  group_by(COUNTY) %>% 
  summarise(count= n()) %>% 
  arrange(desc(count))


ggplot(Smoking_complaints_v2 %>% filter(COUNTY != is.na(COUNTY)), aes(x=fct_infreq(COUNTY)))+
  geom_bar(fill="darkblue")+
  scale_y_continuous(n.breaks=10,
                      labels = label_comma())+
  theme_bw()+
  labs(x="County",y="Reported Counts",title = "Smoking Complaints by County",subtitle = "Data as of 12/31/2026",caption = "Source: Data Ohio")+
  theme(axis.text.x = element_text(angle = 90),
        panel.grid = element_blank(),
        panel.border = element_blank(),
        plot.title = element_text(hjust = 0.5),
        plot.subtitle = element_text(hjust = 0.5))
ggsave(filename = "Smoking Complaints by County Plot.png",plot = last_plot(),path = "Other/Output/Ohio Smoking Reports Outputs")


gt_complaint_county <- complaint_county_counts_table %>% 
  filter(COUNTY != is.na(COUNTY)) %>% 
  mutate(COUNTY=str_to_title(string = COUNTY,locale = "en"),
        odd_row = row_number() %% 2 == 1) %>% 
  gt() %>% 
  gt::cols_label(COUNTY=md("**County**"),count=md("**Complaints**")) %>% 
  fmt_number(columns = count,decimals = 0,sep_mark = ",") %>% 
  tab_style(
    style = cell_fill(color = "lightblue"),
    locations = cells_body(rows = odd_row)
  ) %>% 
  cols_hide(columns = odd_row)  %>% 
  tab_source_note(source_note = "Source: Data.Ohio.gov as of 12/31/2026") %>% 
  tab_header(title = "Total Workplace Smoking Complaints by County") %>% 
  cols_width(COUNTY ~ px(100),
             count ~ px(90))

gtsave(filename = "Smoking Complaints by County Table.png",data = gt_complaint_county,path = "Other/Output/Ohio Smoking Reports Outputs")


# Question 3
# Are there any places with more than one complaint?

Smoking_complaints_v2 %>% 
  group_by(ADDRESS1) %>% 
  summarise(count = n(),across(everything(), first)) %>% 
  arrange(desc(count))

Smoking_complaints_v2 %>% 
  mutate(address_occurances = n(), .by = ADDRESS1) %>% 
  mutate(busName_occurances = n(), .by = BUSINESS_NAME) %>% view()