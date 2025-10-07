library(haven)
library(readxl)
library(dplyr)
library(ggplot2)
library(shiny)
library(bs4Dash)
library(eulerr)
library(sf)
library(plotly)
library(shinydashboard)
library(shinydashboardPlus)
library(labelled)
library(survey)
library(highcharter)
library(DT)

###########DHS FOR 2014-2015===============================================

kids<-read_dta("C:/Users/user/Downloads/RWKR70FL.DTA")
kids$stunted<-ifelse(kids$hw70 < -200,1,0)
stunting_rate15<-mean(kids$stunted,na.rm = T)*100
stunting_rate15 
kids$underweight <- ifelse(kids$hw71 < -200, 1, 0)#underweight
kids$wasted <- ifelse(kids$hw72 < -200, 1, 0)#wasted
kids$malnutrition <- ifelse(
  kids$stunted == 1 | kids$underweight == 1 | kids$wasted == 1,
  1, 0
)
mean(kids$malnutrition,na.rm=T)*100
  
###

library(survey)
options(survey.lonely.psu = "adjust")
kids_u5 <- subset(kids, hw1 < 60 & !is.na(hw70),
                  select = c(v005, v001, v023, hw70,hw71,hw72,sdistrict,v025,v190,v130,v151, hw1))  # keep necessary vars

kids_u5$v001 <- as.numeric(as.character(kids_u5$v001))
kids_u5$v023 <- as.numeric(as.character(kids_u5$v023))
kids_u5$wt <- as.numeric(as.character(kids_u5$v005)) / 1000000

dstrat <- svydesign(
  ids = ~v001,
  strata = ~v023,
  weights = ~wt,
  data = kids_u5,
  nest = TRUE
)

# Stunting: height-for-age z-score < -2
kids_u5$stunted <- ifelse(kids_u5$hw70 < -200, 1, 0)
table(kids_u5$stunted)
stunted<-svymean(~stunted,dstrat,na.rm = T)
coef(stunted)*100 #estimated stunting rate
confint(stunted)*100

# Underweight: weight-for-age z-score < -2
kids_u5$underweight <- ifelse(kids_u5$hw71 < -200, 1, 0)
table(kids_u5$underweight)
underweight<-svymean(~underweight,dstrat,na.rm = T)
coef(underweight)*100 #estimated stunting rate
confint(underweight)*100
underweight_rate

# Wasting: weight-for-height z-score < -2
kids_u5$wasted <- ifelse(kids_u5$hw72 < -200, 1, 0)
table(kids_u5$wasted)
wasted<-svymean(~wasted,dstrat,na.rm = T)
coef(wasted)*100 #estimated stunting rate
confint(wasted)*100
wasted_rate

## We define malnutrition among under age5 as having at least one of stunting, wasting, or underweight:

kids_u5$malnutrition <- ifelse(
  kids_u5$stunted == 1 | kids_u5$underweight == 1 | kids_u5$wasted == 1,
  1, 0
)
##weighted prevalence
malnutrition<-svymean(~malnutrition,dstrat,na.rm = T)
coef(malnutrition) * 100 ## estimated malnutrition percent
confint(malnutrition) * 100 ## this is is confidence interval
stunting_rate
####From manipulation let create malnutrition indicators for Both DHS
maln_indic<-data.frame(Stuntuted=c(38.3,33.34),
                       Wasted=c(2.45,1.18),
                       Underweight=c(9.2,7.52),
                       Year=c(2015,2020))
maln_indic

write.csv(maln_indic,"maln_indic.csv")

##### Stunting by district
stunting_data_distr15<-kids_u5%>%
  group_by(sdistrict)%>%
  summarise(stunted_2015=mean(stunted,na.rm=T)*100)
stunting_data_distr15
stunting_data_distr20<-data1%>%
  group_by(sdistrict)%>%
  summarise(stunted_2020=mean(stunted,na.rm=T)*100)
stunting_data_distr20
   ####stunting with both DHS
stunting_both<-stunting_data_distr20%>%
  left_join(stunting_data_distr15,by=c("sdistrict"="sdistrict"))
stunting_both

 ##### this dataset combine both DHSyears,shape file, and malnutrition and stunting
District1 <- Bothmul_stunt %>%
  pivot_longer(
    cols = c(percentage2015, percentage2020, stunted_2015, stunted_2020),
    names_to = c("Indicator", "Year"),
    names_pattern = "([a-zA-Z]+)_?(\\d+)"   # handles both with/without underscore
  ) %>%
  mutate(
    Year = as.integer(Year),
    Indicator = case_when(
      Indicator %in% c("percentage") ~ "Malnutrition",
      Indicator %in% c("stunted") ~ "Stunting",
      TRUE ~ Indicator
    )
  ) %>%
  tidyr::pivot_wider(
    names_from = Indicator,
    values_from = value
  )
District1

st_write(District1,"District1.shp")


##malnutrition by district 
malnutrition_Distr_15<-kids_u5%>%
  group_by(sdistrict)%>%
  summarise(percentage2015=mean(malnutrition,na.rm = TRUE)*100)
###create malnutrition category Problem
kids_u5 <- kids_u5 %>%
  mutate(
    malnutrition_cat = case_when(
      stunted + underweight + wasted == 0 ~ "None",
      stunted + underweight + wasted == 1 ~ "One problem",
      stunted + underweight + wasted == 2 ~ "Two problems",
      stunted + underweight + wasted == 3 ~ "Three problems"
    )
  )
table(data1$malnutrition_cat)

data1 <- data1 %>% 
  mutate(malnutrition_cat = case_when(
    stunted + underweight + wasted == 0 ~ "None",
    stunted + underweight + wasted == 1 ~ "One problem",
    stunted + underweight + wasted == 2 ~ "Two problems",
    stunted + underweight + wasted == 3 ~ "Three problems"
  ))
data1 <- data1 %>% filter(!is.na(malnutrition_cat))
kids_both <- bind_rows(kids_u5, data1)

mal_distribution <- kids_both %>%
  group_by(Year, malnutrition_cat) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(Year) %>%
  mutate(prop = n / sum(n))

mal_distribution
write.csv(mal_distribution, "mal_distribution.csv")


ggplot(mal_dist, aes(x = factor(Year), y = prop, fill = malnutrition_cat)) +
  geom_bar(stat = "identity", position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_manual(values = c(
    "None" = "#2ca02c",
    "One problem" = "#092CA0",
    "Two problems" = "#431d85",
    "Three problems" = "#9e086f"
  )) +
  labs(
    title = "Distribution of Malnutrition Severity in Children (2015 vs 2020)",
    x = "Survey Year",
    y = "Proportion of Children",
    fill = "Malnutrition Severity"
  ) +
  theme_minimal(base_size = 14)
  #####use highchart

mal_dist2 <- kids_both %>%
  filter(!is.na(malnutrition_cat)) %>%
  group_by(Year, malnutrition_cat) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(Year) %>%
  mutate(prop = n / sum(n)) %>%
  select(Year, malnutrition_cat, prop)

mal_wide2 <- mal_dist2 %>%
  pivot_wider(names_from = malnutrition_cat, values_from = prop, values_fill = 0)

# Step 3: plot stacked bar
highchart() %>%
  hc_chart(type = "column") %>%
  hc_title(text = "Malnutrition Severity in Children (2015 vs 2020)") %>%
  hc_xAxis(categories = mal_wide2$Year, title = list(text = "Year")) %>%
  hc_yAxis(
    title = list(text = "Proportion of Children"),
    labels = list(format = "{value:.1%}")
  ) %>%
  hc_plotOptions(column = list(stacking = "percent")) %>%
  hc_add_series(name = "None", data = mal_wide2$None, color = "#2ca02c") %>%
  hc_add_series(name = "One problem", data = mal_wide2$`One problem`, color = "#092CA0") %>%
  hc_add_series(name = "Two problems", data = mal_wide2$`Two problems`, color = "#431d85") %>%
  hc_add_series(name = "Three problems", data = mal_wide2$`Three problems`, color = "#9e086f") %>%
  hc_tooltip(pointFormat = "{series.name}: <b>{point.y:.1%}</b>")






mal_dist_wide <- mal_dist %>%
  tidyr::pivot_wider(names_from = malnutrition_cat, values_from = prop)

# Create highchart
highchart() %>%
  hc_chart(type = "column") %>%
  hc_title(text = "Distribution of Malnutrition Severity in Children (2015 vs 2020)") %>%
  hc_xAxis(categories = mal_dist_wide$Year, title = list(text = "Survey Year")) %>%
  hc_yAxis(title = list(text = "Proportion of Children"), labels = list(format = "{value}%")) %>%
  hc_plotOptions(column = list(stacking = "percent")) %>%
  hc_add_series(name = "None", data = mal_dist_wide$None, color = "#2ca02c") %>%
  hc_add_series(name = "One problem", data = mal_dist_wide$`One problem`, color = "#092CA0") %>%
  hc_add_series(name = "Two problems", data = mal_dist_wide$`Two problems`, color = "#431d85") %>%
  hc_add_series(name = "Three problems", data = mal_dist_wide$`Three problems`, color = "#9e086f") %>%
  hc_tooltip(pointFormat = '{series.name}: {point.percentage:.1f}%<br/>', shared = TRUE)

#####create malnutrition district for both DHS(2015 and 2020)
District1_malnautrition<-District1_maln%>% 
  left_join(malnutrition_Distr_15,by=c("Dist_ID"="sdistrict"))
District1_malnautrition


View(District1_malnautrition)
District1_malnautrition1<-District1_malnautrition %>%
  select(Dist_ID, District, percentage2015, percentage2020) %>%
  tidyr::pivot_longer(
    cols = starts_with("percentage"),
    names_to = "Year",
    values_to = "Percentage"
  ) %>%
  mutate(Year = ifelse(Year == "percentage2015", 2015, 2020)) %>%
  group_by(Year)
District1_malnautrition1
View(District1_malnautrition1)

######the take top 10 districts with malnutrition for both DHS(2015 and 2020)

top_both_dist<- District1_malnautrition %>%
  select(Dist_ID, District, percentage2015, percentage2020) %>%
  tidyr::pivot_longer(
    cols = starts_with("percentage"),
    names_to = "Year",
    values_to = "Percentage"
  ) %>%
  mutate(Year = ifelse(Year == "percentage2015", 2015, 2020)) %>%
  group_by(Year) %>%
  slice_max(order_by = Percentage, n = 10)
top_both_dist

######high risk for Region
prov0<-kids%>%
  group_by(v024)%>%
  summarise(percentage=mean(malnutrition,na.rm=T)*100)
prov0
plot_ly(prov0, labels = ~v024, values = ~percentage, type = "pie",
        textinfo = "label+percent",
        insidetextorientation = "radial") %>%
  layout(title = "High Risk Regions in 2015")
prov01<-kids%>%
  group_by(v024)%>%
  summarise(rate=mean(stunted,na.rm=T)*100)
prov01
prov1<-data1%>%
  group_by(v024)%>%
  summarise(rate=mean(stunted,na.rm=T)*100)
prov1

#### From data manipulation we can obtain percentage of malnutrition for both DHS
region_both<-data.frame(Region=c("kigali city ","south","west","north","east","kigali city ","south","west","north","east"),
                     Year=c(2015,2015,2015,2015,2015,2020,2020,2020,2020,2020),
                     Malnutrition=c(13.1,22.2,24.3,21.0,19.4,13.7,20.0,23.8,24.3,18.2),
                     Stunting=c(12.7,22.2,24.7,21.3,19.1,13.1,19.7,24.3,24.6,18.3 ))

region_both
write.csv(region_both,"region_both.csv")

##Anemia level among the child
kids$anemia_child<-ifelse(kids$hw57==4,0,1)
mean(kids$anemia_child,na.rm=T)*100###anemia_chli_rate
kids$anaemia_women<-ifelse(kids$v457==4,0,1)
mean(kids$anaemia_women,na.rm=T)*100
###From manipulation anemia level among women age 15-49 and anemia level among children children 6–59 months are anemic
Anemia<-data.frame(Year=c(2015,2020),
                   children=c(35.85,36.58),
                   women=c(18.43,12.55))
Anemia

women15<-read_dta("C:/Users/user/Downloads/RWIR70FL.DTA")
women15$bmi_val<-women15$v445/100
women15$thin <- ifelse(women15$bmi_val < 18.5, 1, 0)
prop.table(table(women15$thin))
percent_women_thin15<-mean(women15$thin,na.rm = T)*100 ## percent of Thin among reproductive women
percent_women_thin15
women15$overweight_obese<-ifelse(women15$bmi_val>=25,1,0)##### percent of 
percent_overweight_obese15<-mean(women15$overweight_obese,na.rm = T)*100
percent_overweight_obese15
percent_overweight_obese
women15$obese<-ifelse(women15$bmi_val>=30,1,0)## percent of obese among reproductive women
prop.table(table(women15$obese))
women_mul<-data.frame(Year=c(2015,2020),
                      Thin=c(6.08,5.78),
                      Overweight_obese=c(23.14,27.14),
                      obese=c(4.27,5.96))
women_mul
write.csv(women_mul,"women_mul.csv")

######## malnutrition distribution by types of residence 
residense_mal_stun<-data1%>%
  group_by(v025)%>%
  summarise(Malnutrition=mean(malnutrition,na.rm=T)*100)
residense_mal_stun
residense_stun<-data1%>%
  group_by(v025)%>%
  summarise(Stunted=mean(stunted,na.rm=T)*100)
residense_mal_stun<-residense_mal_stun%>%
  left_join(residense_stun,by=c("v025"="v025"))
residense_mal_stun$Year<-2020
residense_mal_stun15<-kids%>%
  group_by(v025)%>%
  summarise(Malnutrition=mean(malnutrition,na.rm=T)*100)
residense_stun15<-kids%>%
  group_by(v025)%>%
  summarise(Stunted=mean(stunted,na.rm=T)*100)
residense_mal_stun15<-residense_mal_stun15%>%
 left_join( residense_stun15,by=c("v025"="v025"))
residense_mal_stun15
###From manipulation
residense<-data.frame(residence=c("urban","rural","urban","rural"),
                      Malnutrition=c(37.9,62.1,36.4,63.6),
                      Stunted=c(37.3,62.7,35.3,64.7),
                      Year=c(2015,2015,2020,2020))
residense
write.csv(residense,"residense.csv")

##### malnutrition vary by wealth index
wealth_index_mal15<-kids%>%
  group_by(v190)%>%
  summarise(malnutrition=mean(malnutrition,na.rm=T)*100)
wealth_index_mal15
wealth_mal_stu15<-kids%>%
  group_by(v190)%>%
  summarise(stunted=mean(stunted,na.rm=T)*100)
wealth_mal_stu15<-wealth_index_mal15%>%
  left_join(wealth_mal_stu15,by=c("v190"="v190"))
wealth_mal_stu15$Year<-2015
wealth_mal_stu15
#From data manipulation we get
wealth_index<-data.frame(Wealth_Index=c("poorest","poorer","middle","richer","richest","poorest","poorer","middle","richer","richest"),
                         Malnutrition=c(26.0,24.9,21.3,16.3,11.5,29.5,25.2,20.1,17.9,6.9),
                         Stunted=c(26.6,25.1,20.9,16.3,11.1,29.7,25.3,20.6,17.9,6.5),
                         Year=c(2015,2015,2015,2015,2015,2020,2020,2020,2020,2020))
wealth_index
write.csv(wealth_index,"wealth_index.csv")

###########DHS FOR 2020-2019===============================================

setwd("D:/Books/Project")
data1<-read_dta("D:/Books/Project/RELATED_DATASETS/RWKR81FL.DTA") # kids dataset
glimpse(data1)
View(data1)
#according to Global hunger index, we do have three indicators for malnutrition among children
#create stunted variable=============== by using global standard hw70/100

data1$stunted<-ifelse(data1$hw70 < -200, 1, 0)
stunting_rate<-mean(data1$stunted,na.rm = T)*100
stunting_rate
# create underweight variable=================

data1$underweight<-ifelse(data1$hw71 < -200,1,0)
underweight_rate<-mean(data1$underweight,na.rm = T)*100
underweight_rate

# create wasted variable=================

data1$wasted<-ifelse(data1$hw72 < -200,1,0)
wasted_rate<-mean(data1$wasted,na.rm = T)*100
wasted_rate
str(data1$hw72)

# create malnutrition variable based on Global hunger index===============

data1$malnutrition<-ifelse(data1$stunted==1 | data1$wasted==1 | data1$underweight==1,1,0)

malnutrition_rate<-mean(data1$malnutrition,na.rm = T)*100
malnutrition_rate
# create micro nutrient_deficiency ===================

data1$micronutrient_deficiency<-ifelse(data1$v404==1 |
                                         data1$v411==1 |
                                         data1$v414g==1|
                                         data1$v414h==1| 
                                         data1$v414i==1|
                                         data1$v414j==1|
                                         data1$v414k==1|
                                         data1$v414o==1|
                                         data1$v414v==1 ,0,1)
prop.table(table(data1$micronutrient_deficiency))

#anemia level among children children 6–59 months are anemic

data1$anaemia_chlidreen<-ifelse(data1$hw57==4,0,1)
prop.table(table(data1$anaemia_chlidreen))
anaemia_chli_rate<-mean(data1$anaemia_chlidreen,na.rm = T)*100
anaemia_chli_rate

#anemia level among women age 15-49 are anemic

data1$anaemia_women<-ifelse(data1$v457==4,0,1)
anaemia_women_rate<-mean(data1$anaemia_women,na.rm = T)*100
anaemia_women_rate
str(data1$v457)

#### Obese and thin in Kids and Women
data1$bmi_val<-data1$v445/100
data1$thin <- ifelse(data1$bmi_val < 18.5, 1, 0)
table(data1$thin)
data1$obese<-ifelse(data1$bmi_val>=30,1,0)
prop.table(table(data1$obese))
                #women dataset
women<-read_dta("D:/Books/Project/RELATED_DATASETS/RWIR81FL.DTA")
women
look_for(women, "birth interval")

View(women)






View(women)
women$bmi_val<-women$v445/100
women$thin <- ifelse(women$bmi_val < 18.5, 1, 0)
prop.table(table(women$thin))
percent_women_thin<-mean(women$thin,na.rm = T)*100 ## percent of Thin among reproductive women
percent_women_thin
women$overweight_obese<-ifelse(women$bmi_val>=25,1,0)##### percent of 
percent_overweight_obese<-mean(women$overweight_obese,na.rm = T)*100
percent_overweight_obese

women$obese<-ifelse(women$bmi_val>=30,1,0)## percent of obese among reproductive women
prop.table(table(women$obese))
percent_women_obese<-mean(women$obese,na.rm = T)*100
percent_women_obese


# create violence variable based on women
data1$violence<-ifelse(data1$v744a==1 |
                         data1$v744b==1 |
                         data1$v744c==1 |
                         data1$v744d==1 |
                         data1$v744e==1 ,1,0)
prop.table(table(data1$violence))

#####create smoker
data1$smoker_any<-ifelse(data1$v463a==1|
                        data1$v463b==1|
                        data1$v463c==1|
                        data1$v463d==1|
                        data1$v463e==1|
                        data1$v463f==1|
                        data1$v463g==1|
                        data1$v463h==1|
                        data1$v463i==1,1,0)
table(data1$smoker_any)

# Geospartial analysis by district==========================

malnutrition_Distr<-data1%>%
  group_by(sdistrict)%>%
  summarise(percentage2020=mean(malnutrition,na.rm = TRUE)*100)
malnutrition_Distr
View(malnutrition_Distr)
setwd("D:/Books/Project/rwa_district")
District1<-st_read("District.shp") 
District1
District1_maln<-District1%>%
  left_join(malnutrition_Distr,by =c("Dist_ID"="sdistrict"))
District1_maln

#Malnutrition Rates by District plot====

plot1<-ggplot(District1_maln) +
  geom_sf(aes(fill = percentage2020), color = "black", size = 0.2) + # boundaries
  scale_fill_gradient(low = "green", high = "red", 
                      name = "Malnutrition %") +
  geom_sf_text(aes(label = District), size = 3, color = "black") + # labels
  theme_minimal() +
  labs(title = "Malnutrition Rates by District",
       subtitle = "Green = lower malnutrition, Red = higher") +
  theme(legend.position = "right",
        plot.title = element_text(size = 16, face = "bold"),
        plot.subtitle = element_text(size = 10))
ggplotly(plot1, tooltip = "text")


#the highest take top 10 districts with malnutrition
top_10<-District1_maln%>%
  arrange(desc(percentage))%>%
  slice_head(n=10)
top_10
ploty3<-ggplot(top_10, aes(x = reorder(District, percentage), y = percentage)) +
  geom_bar(stat = "identity", fill = "#092CA0") +
  coord_flip() +
  labs(title = "Top 10 Districts with Highest Malnutrition",
       x = "District",
       y = "Malnutrition Percentage") +
  theme_minimal(base_size = 15)
ggplotly(ploty3)




##=== plotting stunting time series
stunting_data<-read_xlsx("D:/Books/Project/stunting rate.xlsx")
stunting_data
ploty2<- ggplot(stunting_data, aes(x = Year, y = `Stunting Prevalence (under-5)`)) +
  geom_line(color = "blue", size = 1.2) +
  geom_point(color = "green", size = 1.2) +
  scale_y_continuous(
    limits = c(0, 100),        # set range 0–100
    breaks = seq(0, 100,10)   # tick marks every 10
  ) +
  labs(title = "Trends in average stunting rate among children under 5 years rate of Rwanda over DHS year",
       x = "DHS Year",
       y = "Prevalence (%)") +
  theme_minimal(base_size = 13)
ggplotly(ploty2)
stunting_rate
##### malnutrition distribution by types of residence 
residense_mal<-data1%>%
  group_by(v025)%>%
  summarise(malnutrition_rate=mean(malnutrition,na.rm = TRUE)*100)
prop.table(table(residense_mal))
residense_mal
residense_mal$percentage<-c(36.4,63.6)
residense_mal$v025<-as.factor(residense_mal$v025)
residense_mal <- residense_mal %>%
  mutate(v025 = recode(as.integer(v025),
                       `1` = "Urban",
                       `2` = "Rural"))

ploty4<-plot_ly(
  residense_mal,
  labels = ~v025,
  values = ~percentage,
  type = "pie",
  hole = 0.5,
  marker = list(colors = c("#092CA0", "#2ca02c"))
) %>%
  layout(title = "Malnutrition by Residence (Donut Chart)")

ploty4
##### malnutrition vary by wealth index
wealth_index_mal<-data1%>%
  group_by(v190)%>%
  summarise(malnutrition=mean(malnutrition,na.rm=T)*100)
wealth_index_mal
wealth_mal_stu<-data1%>%
  group_by(v190)%>%
  summarise(stunted=mean(stunted,na.rm=T)*100)
wealth_mal_stu<-wealth_index_mal%>%
  left_join(wealth_mal_stu,by=c("v190"="v190"))
wealth_mal_stu$Year<-2020
wealth_mal_stu
  
######## Religion
Rerigion_mal<-data1%>%
  group_by(v130)%>%
  summarise(rate=mean(malnutrition,na.rm=T)*100)
Rerigion_mal
####### how malnutrition vary to the sex of household head
household_sex_mal<-data1%>%
  group_by(v151)%>%
  summarise(rate=mean(malnutrition,na.rm=T)*100)
household_sex_mal
########
prov<-data1%>%
  group_by(v024)%>%
  summarise(rate=mean(malnutrition,na.rm=T)*100)
prov

###########east Africa
setwd("C:/Users/user/Downloads/Africa")
africa<-st_read("afr_g2014_2013_0.shp")
View(africa)
plot(st_geometry(africa), col = "lightblue", border = "darkblue")
world<-read_excel("C:/Users/user/Downloads/World.xlsx")
world
african_countries <- c(
  "Algeria", "Angola", "Benin", "Botswana", "Burkina Faso", "Burundi",
  "Cabo Verde", "Cameroon", "Central African Republic", "Chad", "Comoros",
  "Congo", "Côte d'Ivoire", "Democratic Republic of the Congo", "Djibouti",
  "Egypt", "Equatorial Guinea", "Eritrea", "Eswatini", "Ethiopia", "Gabon",
  "Gambia", "Ghana", "Guinea", "Guinea-Bissau", "Kenya", "Lesotho",
  "Liberia", "Libya", "Madagascar", "Malawi", "Mali", "Mauritania",
  "Mauritius", "Morocco", "Mozambique", "Namibia", "Niger", "Nigeria",
  "Rwanda", "Sao Tome and Principe", "Senegal", "Seychelles", "Sierra Leone",
  "Somalia", "South Africa", "South Sudan", "Sudan", "Togo",
  "Tunisia", "Uganda", "United Republic of Tanzania", "Zambia", "Zimbabwe"
)
africa_df <- world %>% 
  filter(`Member State` %in% african_countries)
africa_df
africa_stunt<-africa%>%
  left_join(africa_df,by=c("ADM0_NAME"="Member State"))
africa_stunt$stunting <- as.numeric(africa_stunt$stunting)
africa_stunt$ADM0_NAME <- stri_enc_toutf8(africa_stunt$ADM0_NAME)


# Fix encoding for names
africa_stunt$ADM0_NAME <- iconv(africa_stunt$ADM0_NAME, from = "", to = "UTF-8")
africa_stunt$ADM0_NAME <- stri_enc_toutf8(africa_stunt$ADM0_NAME)
num_clean <- function(x) as.numeric(gsub("-", NA, x))

africa_stunt$wasting <- num_clean(africa_stunt$wasting)
africa_stunt$overweight <- num_clean(africa_stunt$overweight)
africa_stunt$`anaemia in women` <- num_clean(africa_stunt$`anaemia in women`)

plot1 <- ggplot(africa_stunt) +
  geom_sf(aes(fill = stunting, 
              text = paste0("Country: ", ADM0_NAME, 
                            "<br>Stunting: ", stunting, "%")), 
          color = "black", size = 0.2) +
  scale_fill_gradient(low = "green", high = "red", name = "Stunting %") +
  theme_minimal() +
  labs(title = "Stunting Rates by Nation",
       subtitle = "Green = lower stunting, Red = higher") +
  theme(legend.position = "right",
        plot.title = element_text(size = 16, face = "bold"),
        plot.subtitle = element_text(size = 10))

east_africa <- africa_stunt %>%
  dplyr::filter(ADM0_NAME %in% c(
    "Burundi", "Comoros", "Djibouti", "Eritrea", "Ethiopia",
    "Kenya", "Madagascar", "Malawi", "Mauritius", "Mozambique",
    "Rwanda", "Seychelles", "Somalia", "South Sudan",
    "United Republic of Tanzania", "Uganda", "Zambia", "Zimbabwe"
  ))

east_africa
unique(east_africa$ADM0_NAME)
plot_east <- ggplot(east_africa) +
  geom_sf(aes(fill = stunting,
              text = paste0("Country: ", ADM0_NAME,
                            "<br>Stunting: ", stunting, "%")),
          color = "black", size = 0.2) +
  scale_fill_gradient(low = "green", high = "red", name = "Stunting %") +
  theme_minimal() +
  labs(title = "Stunting Rates in East Africa",
       subtitle = "Green = lower stunting, Red = higher") +
  theme(legend.position = "right",
        plot.title = element_text(size = 16, face = "bold"),
        plot.subtitle = element_text(size = 10))

ggplotly(plot_east, tooltip = "text")

east_africa
glimpse(east_africa)
st_write(east_africa,"east_africa.shp")

View(data1)
names(east_africa)

########MODEL==================================================
getwd()
household<-read_dta("D:/Books/Project/RELATED_DATASETS/RWPR81FL.DTA")
household
household <- household%>%
  mutate(hh_id = paste(hv001, hv002, sep = "_"))%>%
  select(hh_id,hv206,hv219,hv220,hv025,hv009,hv237,sh112aa,hv024)
household 


women2<-women%>%
  select(caseid,v012,v502,v714)
women2
data1<- data1 %>%
  mutate(hh_id = paste(v001, v002, sep = "_"))

kids20<-data1%>%
  select(caseid,b11,b4,b19,bord,h11,h22,h31,v190,v106,bmi_val,hh_id,stunted,wasted,underweight,malnutrition,
         smoker_any,violence,micronutrient_deficiency)

kids20_wom<-kids20%>%
left_join(women2,by="caseid")
kids20_wom

kids_full<-kids20_wom%>%
  left_join(household,by="hh_id")
glimpse(kids_full)
View(kids_full)

logit_model<-glm(malnutrition~b11+b4+b19+bord+h11+h22+h31+v190+v106+bmi_val+smoker_any+violence+
                   micronutrient_deficiency+v012+v502+v714+hv206+hv220+hv025+hv009+hv237+sh112aa+hv024,
                 data = kids_full,
                 family = binomial(link = "logit"))
logit_model2<-glm(malnutrition~b4+b19+bord+h11+h22+v190+v106+bmi_val+smoker_any+violence+v012+hv025+hv220+hv237+
                    sh112aa+hv024,
                  data = kids_full,
                  family = binomial(link = "logit"))

summary(logit_model2)

summary(logit_model)
vif(logit_model)
or_table <- exp(cbind(OR = coef(logit_model), confint(logit_model)))

or_df <- as.data.frame(or_table) %>%
  rownames_to_column("Variable") %>%
  filter(Variable != "(Intercept)")
ggplot(or_df, aes(x = reorder(Variable, OR), y = OR)) +
  geom_col(fill = "#2C7BB6") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red") +
  coord_flip() +
  labs(
    title = "Root Causes of Malnutrition (Odds Ratios)",
    x = "Predictor",
    y = "Odds Ratio (Log Scale)"
  ) +
  scale_y_log10()

sig_vars <- names(coef(logit_model))[summary(logit_model)$coefficients[,4] < 0.05]
sig_vars <- sig_vars[sig_vars != "(Intercept)"]  # remove intercept
sig_vars
step_model <- stepAIC(logit_model, direction = "both")

library(MASS)

# Keep only rows with no missing values in the variables used
kids_full_complete <- kids_full[, c("malnutrition", "b11", "b4", "b19", "bord", "h11", "h22", "h31",
                                    "v190", "v106", "bmi_val", "smoker_any", "violence",
                                    "micronutrient_deficiency", "v012", "v502", "v714",
                                    "hv206", "hv220", "hv025", "hv009", "hv237", "sh112aa", "hv024")]

kids_full_complete <- na.omit(kids_full_complete)  # remove rows with any NA

logit_model_complete <- glm(
  malnutrition ~ b11 + b4 + b19 + bord + h11 + h22 + h31 + v190 + v106 + bmi_val +
    smoker_any + violence + micronutrient_deficiency + v012 + v502 + v714 +
    hv206 + hv220 + hv025 + hv009 + hv237 + sh112aa + hv024,
  data = kids_full_complete,
  family = binomial(link = "logit")
)
step_model <- stepAIC(logit_model_complete, direction = "both")
summary(step_model)

dashboard_vars <- names(coef(step_model))
dashboard_vars <- dashboard_vars[dashboard_vars != "(Intercept)"]
dashboard_vars

idy_model <- broom::tidy(step_model)
tidy_model <- idy_model %>%
  dplyr::mutate(OR = exp(estimate)) %>%
  dplyr::arrange(desc(abs(OR - 1))) 
tidy_model

kids_full
kids_full <- kids_full %>%
  mutate(
    child_age_cat = case_when(
      b19 < 6 ~ 0,
      b19 >= 6 & b19 < 12 ~ 1,
      b19 >= 12 & b19 < 24 ~ 2,
      b19 >= 24 & b19 < 36 ~ 3,
      b19 >= 36 & b19 < 60 ~ 4,
      TRUE ~ 5
    )
  )
kids_full$child_age_cat <- labelled(
  kids_full$child_age_cat,
  labels = c(
    "0–5 months"   = 0,
    "6–11 months"  = 1,
    "12–23 months" = 2,
    "24–35 months" = 3,
    "36–59 months" = 4,
    "60+ months"   = 5
  )
)
str(kids_full$child_age_cat)

kids_full <- kids_full %>%
  mutate(
    mother_age_cat = case_when(
      v012 < 20 ~ 0,
      v012 >= 20 & v012 < 30 ~ 1,
      v012 >= 30 & v012 < 40 ~ 2,
      v012 >= 40 & v012 < 50 ~ 3,
      TRUE ~ 4
    )
  )
kids_full$mother_age_cat <- labelled(
  kids_full$mother_age_cat,
  labels = c(
    "<20 years"   = 0,
    "20–29 years" = 1,
    "30–39 years" = 2,
    "40–49 years" = 3,
    "50+ years"   = 4
  )
)
kids_full <- kids_full %>%
  mutate(
    bmi_cat = case_when(
      bmi_val < 18.5 ~ 0,
      bmi_val >= 18.5 & bmi_val < 25 ~ 1,
      bmi_val >= 25 & bmi_val < 30 ~ 2,
      bmi_val >= 30 ~ 3,
      TRUE ~ NA_real_
    )
  )
kids_full$bmi_cat <- labelled(
  kids_full$bmi_cat,
  labels = c(
    "Underweight (<18.5)" = 0,
    "Normal (18.5–24.9)"  = 1,
    "Overweight (25–29.9)" = 2,
    "Obese (30+)"          = 3
  )
)
kids_full<-kids_full%>%
  mutate(household_aca=case_when(
    hv220<30~0,
    hv220>=30&hv220<50~1,
    TRUE~2
  ))
kids_full$household_aca<-labelled(
  kids_full$household_aca,
  labels = c(
    "<30 years"  = 0,
    "30-50 years"=1,
    "50+ years"=2
  )
)


str(kids_full$mother_age_cat)

logit_model2<-glm(malnutrition~b11+b4+child_age_cat+bord+h11+h22+h31+v190+v106+bmi_cat+smoker_any+violence+
                   micronutrient_deficiency+mother_age_cat+v502+v714+hv206+household_aca+hv025+hv009+hv237+sh112aa+hv024,
                 data = kids_full,
                 family = binomial(link = "logit"))
summary(logit_model2)
kids_full_complete <- kids_full[, c("malnutrition", "b11", "b4", "child_age_cat", "bord", "h11", "h22", "h31",
                                    "v190", "v106", "bmi_cat", "smoker_any", "violence",
                                    "micronutrient_deficiency", "mother_age_cat", "v502", "v714",
                                    "hv206", "household_aca", "hv025", "hv009", "hv237", "sh112aa", "hv024")]
kids_full_complete<-kids_full_complete%>%
  mutate(h11=case_when(
    h11==0~0,
    h11==2~1
  ))

kids_full_complete <- na.omit(kids_full_complete)  # remove rows with any NA

write.csv(kids_full_complete,"kids_full_complete.csv")

logit_model2<-glm(malnutrition~b11+b4+child_age_cat+bord+h11+h22+h31+v190+v106+bmi_cat+smoker_any+violence+
                    micronutrient_deficiency+mother_age_cat+v502+v714+hv206+household_aca+hv025+hv009+hv237+sh112aa+hv024,
                  data = kids_full_complete,
                  family = binomial(link = "logit"))
summary(logit_model2)

### the second model is going to help me iterate to the final important variable
step_model <- stepAIC(logit_model2, direction = "both")
summary(step_model)   
dashboard_vars <- names(coef(step_model))
dashboard_vars <- dashboard_vars[dashboard_vars != "(Intercept)"]
dashboard_vars


table(kids_full_complete$h22)
summary(step_model)
max(kids_full_complete$smoker_any)

######model distribution
diarrea<-kids_full_complete%>%
  group_by(h11)%>%
  summarise(rate=mean(malnutrition,na.rm = T)*100)
Fever<-kids_full_complete%>%
  group_by(h22)%>%
  summarise(rate=mean(malnutrition,na.rm = T)*100)
Violence<-kids_full_complete%>%
  group_by(violence)%>%
  summarise(rate=mean(malnutrition,na.rm = T)*100)
water<-kids_full_complete%>%
  group_by(hv237)%>%
  summarise(rate=mean(malnutrition,na.rm = T)*100)
toilet<-kids_full_complete%>%
  group_by(sh112aa)%>%
  summarise(rate=mean(malnutrition,na.rm = T)*100)
smoke<-kids_full_complete%>%
  group_by(smoker_any)%>%
  summarise(rate=mean(malnutrition,na.rm = T)*100)


Distribution <- data.frame(
  category = c("Diarrea", "Diarrea", "Fever", "Fever", "Violence", "Violence","Safe water","Safe water","Clean toilet","Clean toilet"),
  group = c("No", "Yes", "No", "Yes", "No", "Yes","No","Yes","No","Yes"),
  value = c(43.4,56.6, 46.1, 53.9, 44.2, 55.8,57.8,42.2,60.4,39.6)
)
write.csv(Distribution,"Distribution.csv")

highchart() %>%
  hc_chart(type = "column") %>% # Specify chart type
  hc_title(text = "Binary variable destribution") %>% # Add a title
  hc_xAxis(categories = unique(Distribution$category)) %>% # Set x-axis categories
  hc_yAxis(title = list(text = "Value")) %>% # Set y-axis title
  hc_plotOptions(column = list(stacking = "normal")) %>% # Enable stacking
  hc_colors(c("#2ca02c","#092CA0"))%>%
  hc_add_series(name = "No", data = Distribution$value[Distribution$group == "No"]) %>% # Add series for group X
  hc_add_series(name = "Yes", data = Distribution$value[Distribution$group == "Yes"]) # Add series for group Y

Birth_order1<-kids_full_complete%>%
  group_by(bord)%>%
  summarise(rate=mean(malnutrition,na.rm = T)*100)

age_child<-kids_full_complete%>%
  group_by(child_age_cat)%>%
  summarise(rate=mean(malnutrition,na.rm = T)*100)

age_child

plot3<-ggplot(age_child,aes(x=child_age_cat,y=rate,fill = as.factor(child_age_cat)))+
  geom_bar(stat = "identity",position = "dodge")+
  labs(x="Age category",y="Malnutrition",
       title = "Effect of Child Category in Months on Malnutrition",fill="Age category")+
  scale_fill_manual(
    values = c("#092ca0","#1f77b4","#509e2f","#FFA500", "#9e086f"),
    labels=c("0–5 months(0)","6–11 months(1)","12–23 months(2)","24–35 months(3)","36–59 months(4)")
  )

ggplotly(plot3)
mother_ed<-kids_full_complete%>%
  group_by(v106)%>%
  summarise(rate=mean(malnutrition,na.rm = T)*100)
mother_ed$category<-c("No education","Primary","Secondary","Higher")

highchart()%>%
  hc_chart(type="column")%>%
  hc_xAxis(categories= mother_BMI$category )%>%
  hc_yAxis(title=list(text="Malnutrition (%)"))%>%
  hc_add_series(name="probability",
  data=list_parse(
    data.frame(
      y = mother_BMI$rate,
      color = c("#092ca0", "#FFA500", "#509e2f", "#1f77b4")
    )))

mother_BMI<-kids_full_complete%>%
  group_by(bmi_cat)%>%
  summarise(rate=mean(malnutrition,na.rm = T)*100)
mother_BMI$category<-c("Underweight (<18.5)","Normal (18.5–24.9)","Overweight (25–29.9)" ,"Obese (30+)")

highchart()%>%
  hc_chart(type="column")%>%
  hc_xAxis(categories= mother_BMI$category )%>%
  hc_yAxis(title=list(text="Malnutrition (%)"))%>%
  hc_add_series(name="probability",
                data=list_parse(
                  data.frame(
                    y = mother_BMI$rate,
                    color = c("#092ca0", "#FFA500", "#509e2f", "#1f77b4")
                  )))


mother_age<-kids_full_complete%>%
  group_by(mother_age_cat)%>%
  summarise(rate=mean(malnutrition,na.rm = T)*100)
mother_age$category<-c("<20 years","20–29 years","30–39 years" ,"40–49 years")
highchart()%>%
  hc_chart(type="bar")%>%
  hc_xAxis(categories=mother_age$category)%>%
  hc_yAxis(title=list(text="Malnutrition (%)"))%>%
  hc_add_series(name="probability",
                data=list_parse(
                  data.frame(
                    y = mother_age$rate,
                    color = c("#092ca0", "#FFA500", "#509e2f", "#1f77b4")
                  )))


hosehold_age<-kids_full_complete%>%
  group_by(household_aca)%>%
  summarise(rate=mean(malnutrition,na.rm = T)*100)
hosehold_age$category<-c("<30 years","30-50 years","50+ years")
highchart()%>%
  hc_chart(type="bar")%>%
  hc_xAxis(categories=hosehold_age$category)%>%
  hc_yAxis(title=list(text="Malnutrition (%)"))%>%
  hc_add_series(name="probability",
                data=list_parse(
                  data.frame(
                    y = hosehold_age$rate,
                    color = c("#092ca0", "#FFA500", "#509e2f")
                  )))



highchart()%>%
  hc_chart(type="bar")%>%
  hc_xAxis(categories=mother_age$category)%>%
  hc_yAxis(title=list(text="Malnutrition (%)"))%>%
  hc_add_series(name="probability",mother_age$rate)
            