#Load in Datasets/Packages
library(tidyverse)
library(dplyr)
library(haven)
library(estimatr)
library(texreg)

lfs <- read_dta("lfs0124.dta")
gdp <- read_dta("gdp0124.dta")
min_wage <- read_dta("minwage0124.dta")
#Change Prov values so that it is easier to read and meragable
lfs = lfs %>% 
  mutate(prov = case_when( prov == 10 ~ "New Foundland",
                           prov == 11 ~ "PEI",
                           prov == 12 ~ "Nova Scotia",
                           prov == 13 ~ "New Brunswick",
                           prov == 24 ~ "Quebec",
                           prov == 35 ~ "Ontario",
                           prov == 46 ~ "Manitoba",
                           prov == 47 ~ "Saskatchewan",
                           prov == 48 ~ "Alberta",
                           prov == 59 ~ "British Columbia"))
min_wage = min_wage %>% 
  mutate(prov = case_when( prov == 10 ~ "New Foundland",
                           prov == 11 ~ "PEI",
                           prov == 12 ~ "Nova Scotia",
                           prov == 13 ~ "New Brunswick",
                           prov == 24 ~ "Quebec",
                           prov == 35 ~ "Ontario",
                           prov == 46 ~ "Manitoba",
                           prov == 47 ~ "Saskatchewan",
                           prov == 48 ~ "Alberta",
                           prov == 59 ~ "British Columbia"))
gdp = gdp %>%
  mutate(prov = case_when( prov == 10 ~ "New Foundland",
                           prov == 11 ~ "PEI",
                           prov == 12 ~ "Nova Scotia",
                           prov == 13 ~ "New Brunswick",
                           prov == 24 ~ "Quebec",
                           prov == 35 ~ "Ontario",
                           prov == 46 ~ "Manitoba",
                           prov == 47 ~ "Saskatchewan",
                           prov == 48 ~ "Alberta",
                           prov == 59 ~ "British Columbia"))

#Add gdp to lfs dataset
lfs <- lfs %>%
  left_join(gdp %>% select(c("prov", "survyear"), gdp), by = c("prov", "survyear"))

# Covert union to just be if person had access to union or not
lfs = lfs %>% 
  mutate(union = case_when( union %in% c(1,2) ~ 1,
                            (union != 1 & union != 2) ~ 0))

#Changed how I did ln so just ignore
colnames(min_wage)[colnames(min_wage) == "minwage"] <- "lnminwage"

#Making on column to be time so it is easier to pick rows
lfs$time <- lfs$survyear + (lfs$survmnth/12)
min_wage$time <- min_wage$survyear + (min_wage$survmnth/12)

#add minwage to lfs
lfs <- lfs %>%
  left_join(min_wage %>% select(c("prov", "time"), lnminwage), by = c("prov", "time"))
#Only make dataset consist of Alberta and PEI
lfs <- lfs %>%
  filter(prov %in% c("Alberta", "PEI"))

#Calculate bite of minimum wage at monthly level for each province and employment rate
lfs2 <- lfs %>%
  group_by(time, prov) %>%
  summarise(
    avgwage = mean(hrlyearn, na.rm = TRUE),
    lnminwage = mean(lnminwage),
    employment = ((sum(lfsstat == 1) + sum(lfsstat == 2)) / length(lfsstat))
  )
lfs2$bite <- log(lfs2$lnminwage / lfs2$avgwage)

#Add Bite and employment rate to lfs
lfs <- lfs %>%
  left_join(lfs2 %>% select(c("prov", "time"), c(bite, employment)), by = c("prov", "time"))

#Creating Pie Charts
################################## Low Wage Employees #########################
low_employees <- lfs %>%
  filter(hrlyearn <= median(hrlyearn, na.rm = TRUE), time >= 2005.001)
####################################### age_12 ################################
low_employees %>%
  count(age_12)

slices <- c() 
for (i in unique(low_employees$age_12)){
  slices <- c(slices, sum(low_employees$age_12 == i, na.rm = TRUE))
}
pct <- round(slices / length(low_employees$age_12) * 100)
categories <- c("15 to 19", "45 to 49", "25 to 29", "30 to 34", "20 to 24", "35 to 39", 
                "50 to 54", "40 to 44", "60 to 64", "55 to 59", "65 to 69", "70+")
labels <- paste0(categories, " (", pct, "%)")
pie(slices,
    labels = labels,
    main = "Age Breakdown",
    col = rainbow(length(slices)))

######################################## age_6 ################################
low_employees %>%
  count(age_6, sort = TRUE)

slices <- c() 
for (i in unique(low_employees$age_6)){
  slices <- c(slices, sum(low_employees$age_6 == i, na.rm = TRUE))
}
pct <- round(slices / (length(low_employees$age_6) - (length(low_employees$age_6) - sum(slices))) * 100)
categories <- c("17 to 19", "NA", "25 to 26", "22 to 24", "20 to 21", "15 to 16", "27 to 29")
labels <- paste0(categories, " (", pct, "%)")
pie(slices,
    labels = labels,
    main = "Age Breakdown",
    col = rainbow(length(slices)))

######################################## educ ##################################
low_employees %>%
  count(educ)

slices <- c() 
for (i in unique(low_employees$educ)){
  slices <- c(slices, sum(low_employees$educ == i, na.rm = TRUE))
}
pct <- round(slices / length(low_employees$educ) * 100)
categories <- c("Some post secondary", "Post secondary certificate or diploma", 
                "Gr 11 to 13, graduate", "Some secondary", " 0 to 8 years", 
                "University: bachelors degree",  "University: graduate degree")
labels <- paste0(categories, " (", pct, "%)")
pie(slices,
    labels = labels,
    main = "Level of Education Breakdown",
    col = rainbow(length(slices)))

######################################## sex ###################################
low_employees %>%
  count(sex)

slices <- c() 
for (i in unique(low_employees$sex)){
  slices <- c(slices, sum(low_employees$sex == i, na.rm = TRUE))
}
pct <- round(slices / length(low_employees$sex) * 100)
categories <- c("Female", "Male")
labels <- paste0(categories, " (", pct, "%)")
pie(slices,
    labels = labels,
    main = "Gender Breakdown",
    col = rainbow(length(slices)))

######################################## union #################################
low_employees %>%
  count(union)

slices <- c() 
for (i in unique(low_employees$union)){
  slices <- c(slices, sum(low_employees$union == i, na.rm = TRUE))
}
pct <- round(slices / length(low_employees$union) * 100)
categories <- c("No Union", "Union")
labels <- paste0(categories, " (", pct, "%)")
pie(slices,
    labels = labels,
    main = "Union Presence Breakdown",
    col = rainbow(length(slices)))

################################## Minimum Wage Employees #####################
min_employees <- lfs %>%
  filter(hrlyearn == lnminwage, time >= 2005.001) 

####################################### age_12 ################################
min_employees %>%
  count(age_12)

slices <- c() 
for (i in unique(min_employees$age_12)){
  slices <- c(slices, sum(min_employees$age_12 == i, na.rm = TRUE))
}
pct <- round(slices / length(min_employees$age_12) * 100)
categories <- c("35 to 29", "15 to 19", "30 to 34", "60 to 64", "45 to 49", "20 to 24", 
                "35 to 39", "40 to 44", "55 to 59", "50 to 54", "65 to 69", "70+")
labels <- paste0(categories, " (", pct, "%)")
pie(slices,
    labels = labels,
    main = "Age Breakdown",
    col = rainbow(length(slices)))

######################################## age_6 ################################
min_employees %>%
  count(age_6, sort = TRUE)

slices <- c() 
for (i in unique(min_employees$age_6)){
  slices <- c(slices, sum(min_employees$age_6 == i, na.rm = TRUE))
}
pct <- round(slices / (length(min_employees$age_6) - (length(min_employees$age_6) - sum(slices))) * 100)
categories <- c("25 to 26", "17 to 19", "15 to 16", "NA", "20 to 21", "22 to 24", "27 to 29")
labels <- paste0(categories, " (", pct, "%)")
pie(slices,
    labels = labels,
    main = "Age Breakdown",
    col = rainbow(length(slices)))

######################################## educ ##################################
min_employees %>%
  count(educ)

slices <- c() 
for (i in unique(min_employees$educ)){
  slices <- c(slices, sum(min_employees$educ == i, na.rm = TRUE))
}
pct <- round(slices / length(min_employees$educ) * 100)
categories <- c("Gr 11 to 13, graduate", "Some Secondary", "University: graduate degree", 
                "Post secondary certificate or diploma", "Some post secondary", 
                "0 to 8 years", "University: bachelors degree")
labels <- paste0(categories, " (", pct, "%)")
pie(slices,
    labels = labels,
    main = "Level of Education Breakdown",
    col = rainbow(length(slices)))

######################################## sex ###################################
min_employees %>%
  count(sex)

slices <- c() 
for (i in unique(min_employees$sex)){
  slices <- c(slices, sum(min_employees$sex == i, na.rm = TRUE))
}
pct <- round(slices / length(min_employees$sex) * 100)
categories <- c("Female", "Male")
labels <- paste0(categories, " (", pct, "%)")
pie(slices,
    labels = labels,
    main = "Gender Breakdown",
    col = rainbow(length(slices)))

######################################## union #################################
min_employees %>%
  count(union)

slices <- c() 
for (i in unique(min_employees$union)){
  slices <- c(slices, sum(min_employees$union == i, na.rm = TRUE))
}
pct <- round(slices / length(min_employees$union) * 100)
categories <- c("No Union", "Union")
labels <- paste0(categories, " (", pct, "%)")
pie(slices,
    labels = labels,
    main = "Union Presence Breakdown",
    col = rainbow(length(slices)))

#################################### regression data ###########################

#Dropping low represented demographics and making variables for models
low_employees <- low_employees %>%
  filter(educ %in% c(1,2,3,4,5), age_12 %in% c(1,2,3,4,5,6,7,8), firmsize != 3) %>%
  mutate(small_firm = case_when (firmsize %in% c(1,2) ~ 0,
                                 firmsize == 4 ~ 1),
         region = case_when (prov == "PEI" ~ 0,
                             prov == "Alberta" ~ 1),
         time = case_when (time < 2015.001 ~ 0,
                           time >= 2015.001 ~ 1))

regression_data <- low_employees %>%
  subset(select = -c(survyear, survmnth, prov, age_12, age_6, sex, educ, lfsstat,
                     hrlyearn, firmsize, fweight, hrlyearn, lnminwage, gdp))

regression_data$Region_x_Post <- regression_data$region * regression_data$time
range(regression_data$employment, na.rm = TRUE)

colnames(regression_data)[colnames(regression_data) == "time"] <- "Post"
colnames(regression_data)[colnames(regression_data) == "region"] <- "Region"
colnames(regression_data)[colnames(regression_data) == "small_firm"] <- "Large_Firm"
colnames(regression_data)[colnames(regression_data) == "union"] <- "Union"
colnames(regression_data)[colnames(regression_data) == "employment"] <- "Employment"
colnames(regression_data)[colnames(regression_data) == "bite"] <- "Bite"

table(regression_data$Post, regression_data$Region)
############################## regression models + graphs ######################
model_1 <- lm_robust(Employment ~ Bite + Region + Post + Region_x_Post, data = regression_data)
summary(model_1)
model_1$coefficients

model_2 <- lm_robust(Employment ~ Bite + Region + Post + Large_Firm + Region_x_Post, data = regression_data)
model_2$coefficients

model_3 <- lm_robust(Employment ~ Bite + Region + Post + Union + Region_x_Post, data = regression_data)
model_3$coefficients

model_4 <- lm_robust(Employment ~ Bite + Region + Post + Large_Firm + Union + Region_x_Post, data = regression_data)
model_4$coefficients

#Creates table 1
my.html = htmlreg( list(model_1, model_2, model_3, model_4), include.ci = FALSE)
write(my.html, "Firms_mytable.html")

#Creating Cofidence interval charts 
model_1 <- model_1 %>% tidy()
model_1 <- filter(model_1, term!="(Intercept)")

model_2 <- model_2 %>% tidy()
model_2 <- filter(model_2, term!="(Intercept)")

model_3 <- model_3 %>% tidy()
model_3 <- filter(model_3, term!="(Intercept)")

model_4 <- model_4 %>% tidy()
model_4 <- filter(model_4, term!="(Intercept)")

ggplot(model_1, aes(x=term, y=estimate)) +
  geom_hline(yintercept = 0) + 
  geom_point() +
  geom_errorbar(aes(ymin=conf.low, ymax=conf.high), width=0) +
  coord_flip() 

ggplot(model_2, aes(x=term, y=estimate)) +
  geom_hline(yintercept = 0) + 
  geom_point() +
  geom_errorbar(aes(ymin=conf.low, ymax=conf.high), width=0) +
  coord_flip() 

ggplot(model_3, aes(x=term, y=estimate)) +
  geom_hline(yintercept = 0) + 
  geom_point() +
  geom_errorbar(aes(ymin=conf.low, ymax=conf.high), width=0) +
  coord_flip()

ggplot(model_4, aes(x=term, y=estimate)) +
  geom_hline(yintercept = 0) + 
  geom_point() +
  geom_errorbar(aes(ymin=conf.low, ymax=conf.high), width=0) +
  coord_flip()

################################### province graphs ############################

#Making figures for comparing Alberta and PEI

firms <- lfs %>%
  filter(prov %in% c("PEI", "Alberta"), hrlyearn <= median(hrlyearn, na.rm = TRUE)) %>%
  group_by(survyear,prov) %>%
  summarize(
    Percentage_of_Small_Firms = ((sum(firmsize == 1, na.rm = TRUE) + sum(firmsize == 2, na.rm = TRUE)) / length(firmsize)) * 100,
    Percentage_of_Large_Firm = (sum(firmsize == 4, na.rm = TRUE) / length(firmsize)) * 100,
    Minimum_Wage = mean(lnminwage),
    Bite = mean(bite)
    )

firms <- na.omit(firms)

ggplot(firms, aes(x = survyear, y = Percentage_of_Small_Firms, color = prov)) +
  geom_line(linewidth = 1)
ggplot(firms, aes(x = survyear, y = Percentage_of_Large_Firm, color = prov)) +
  geom_line(linewidth = 1)
ggplot(firms, aes(x = survyear, y = Minimum_Wage, color = prov)) +
  geom_line(linewidth = 1)
ggplot(firms, aes(x = survyear, y = Bite, color = prov)) +
  geom_line(linewidth = 1)

#Show it's Normally Distributed
ggplot(lfs2, aes(x = employment)) +
  geom_histogram(binwidth = 0.025)

