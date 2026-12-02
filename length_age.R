rm(list=ls())
dir.exists("//storage-dh.slu.se/home$/sedi0002/My Documents/Job/FORCE/Data")
setwd("//storage-dh.slu.se/home$/sedi0002/My Documents/Job/FORCE/Data")
# setwd("G:/My Drive/FORCE/Data")
# setwd("C:/Users/sedi0002/Google Drive/FORCE/Data")


# Libraries ---------------------------------------------------------------
library(ggplot2)
library(dplyr)
#library(tidyr)
library(gplots)
library(lattice)
library(nlme)
# library(MASS) # potenital name clash problem for function select in dplyr
library(piecewiseSEM)
library(lme4)
library(car)
library(visreg)
library(ggeffects)

library(ExcelFunctionsR)
#library(plyr)


#####
# Read Datasets
#####

# read the whole dataset with Swedish cHaracters 
# if ANSI doesn't work, try: encoding = "UTF-8", or encoding ="ISO-8859-1", or "latin1"

# to calculate the probability of a file of being encoded in several encodings
library(readr)
guess_encoding("BIAS_stickleback.csv", n_max = 1000)
# try both encoding = "" and fileEncoding = ""

### 1) length age dataset
length_age <- read.csv2("perch-length-age.csv",fileEncoding ="ISO-8859-1",  header=TRUE, sep=",", dec=".") 

head(length_age)

# make column with only month
head(length_age$catch_date)
length_age$month<-as.numeric(LEFT(RIGHT(length_age$catch_date,7),2))
summary(length_age$month)
hist(length_age$month)

# make column with only day of the month
length_age$day_of_month<-as.numeric(LEFT(length_age$catch_date,2))
summary(length_age$day_of_month)
hist(length_age$day_of_month)

### 2) read stsp data:
stsp <- read.csv2("BIAS_stickleback.csv",fileEncoding ="ISO-8859-1",  header=TRUE, sep=",", dec=".") 
head(stsp)

### 3) read distance from open sea data:
dist_offshore <- read.csv2("distance_from_open_sea.csv",fileEncoding ="ISO-8859-1",  header=TRUE, sep=",", dec=".") 
head(dist_offshore)

### 4) additional distance from open sea data:
dist_offshore_additional <- read.csv2("missing-distance.csv",fileEncoding ="ISO-8859-1",  header=TRUE, sep=",", dec=".")

# Thoughts:
# does it matter how the fish was taken? E.g. gear, program, disturbance...not really if I need the age for length classes, 
# but I need time and space variables (year, month, location), and sex and aging method. 
# Consider only female! Or separate analysis for male, as male responds different to temp (Lundgren 2015, van Dorst 2024)
# exclude growth during the catch year, since this did not represent a full year of growth, van Dorst 2024)
summary(length_age)
unique(length_age$aging_method) # 5 levels
unique(length_age$comments)
hist(length_age$age)

# Questions:
unique(length_age$sex) 
length_age %>% 
  filter(sex == "Båda kön")

# are different method for aging comparable? boh. ask Martina Blass or Yvette

# what does it mean "båda kön"?? Comments: "Hermafrodit - underutvecklade gonader". Exclude it? consider only F
# in the gillnets dataset there is no gender reported. How to go about it? maybe compare M vs F and see whether differences are significant
# in "sampling method" I find "Stratifierat på honor i 2,5 cm-klasser", "Stratifierat cm-klasser enl. blankett 80"..relevant?
# what do gonad status levels correspond to? relevant for us? I don't think so but better to confirm

# how to use age-lenth info to assign age to the gillnets data?
# gillnets dataset is meant to be used only for covariates and length distribution!

#####
# Subsets and merge
#####

# exclude obs with missing age and missing length:
length_age1<-length_age[!is.na(length_age$age),]
length_age2<-length_age1[!is.na(length_age1$total_length),]

# exclude obs not approved
unique(length_age2$approved) # no NAs
length_age3<-subset(length_age2, approved != "NEJ")

# check/exclude weird stuff based on "comments": 
unique(length_age3$comments)
#####
# "Längden i originalprotokoll 152, ändrad till 252 baserat på ålder och somatisk vikt (samt totalvikt på originalprotokollet)." Ok
#"längd lite osäker" OK
#"OBS! Ändra tot.längd till 241mm\n"  OK
# "Antingen felaktig vikt eller längd, NM 2018-11-12" REMOVE
# "Antingen felaktig vikt eller längd, NM 2018-11-20" REMOVE
# "Sektion 1/längden eller vikten stämmer ej"         REMOVE to be safe                                                                          

length_age3 %>% 
  filter(comments == "Längden i originalprotokoll 152, ändrad till 252 baserat på ålder och somatisk vikt (samt totalvikt på originalprotokollet).")
ggplot(length_age3, aes(x = somatic_weight , y = total_length, color = year)) +
  geom_point()+
  theme_minimal()
ggplot(subset(length_age3, year %in% "2021"), aes(x = somatic_weight , y = total_length)) +
  geom_point()+
  theme_minimal()

length_age3 %>% 
  filter(comments == "längd lite osäker")
ggplot(subset(length_age3, year %in% "2007"), aes(x = age , y = total_length)) +
  geom_point()+
  theme_minimal()

length_age3 %>% 
  filter(comments == "OBS! Ändra tot.längd till 241mm\n")
ggplot(subset(length_age3, year %in% "2022"), aes(x = somatic_weight , y = total_length)) +
  geom_point()+
  theme_minimal()

length_age3 %>% 
  filter(comments == "Antingen felaktig vikt eller längd, NM 2018-11-20")
ggplot(subset(length_age3, year %in% "2018"), aes(x = somatic_weight , y = total_length)) +
  geom_point()+
  theme_minimal()

length_age3 %>% 
  filter(comments == "Sektion 1/längden eller vikten stämmer ej")
ggplot(subset(length_age3, year %in% "2004"), aes(x = age , y = total_length)) +
  geom_point()+
  theme_minimal()
#####
length_age4<-subset(length_age3, !(comments == "Antingen felaktig vikt eller längd, NM 2018-11-12" |
                                     comments == "Antingen felaktig vikt eller längd, NM 2018-11-20" |
                                     comments == "Sektion 1/längden eller vikten stämmer ej"))

# exclude Simpevarp and Biotest Forsmark (but not "Forsmark"), as here water is almost 10 degrees warmer
length_age4 %>%
  filter(location =="Simpevarp") # ca 7600 obs
length_age4 %>%
  filter(location =="Biotestsjön, Forsmark") #ca 2300 obs
length_age5 = subset(length_age4, !(location == "Simpevarp"))
length_age6 = subset(length_age5, !(location == "Biotestsjön, Forsmark"))

# check aging methods: 
table(length_age6$aging_method) # 5 levels
# OBS: Gällock can be ok, unless the perch is old.
# Magnus Kokkin says that Fjäll/Gällock med stödstruktur otolit is ok
# YH suggests to exclude samples were no method is reported:
length_age7 = subset(length_age6, !(aging_method == ""))

##### check frozen samples - skip #####
# some is unclear whether freezing occurred after length measures
length_age3 %>% 
  filter(comments == "fryst") #ca 538 obs. Asköfjärden 2005, Norrbyn 2004 and 2006
ggplot(subset(length_age3, comments %in% "fryst"), aes(x = year , y = total_length, color = age)) +
  facet_wrap(~location)+
  geom_point()+
  theme_minimal()

length_age3 %>% 
  filter(comments == "Har varit fryst") #ca 100 ob. Asköfjärden 2009
ggplot(subset(length_age3, comments %in% "Har varit fryst"), aes(x = year , y = total_length, color = age)) +
  facet_wrap(~location)+
  geom_point()+
  theme_minimal()

length_age3 %>% 
  filter(comments == "Alla har varit frysta.") #ca 200 ob. Asköfjärden 2010
ggplot(subset(length_age3, comments %in% "Alla har varit frysta."), aes(x = year , y = total_length, color = age)) +
  facet_wrap(~location)+
  geom_point()+
  theme_minimal()

length_age3 %>% 
  filter(comments == "Alla har varit frysta. Somatisk vikt ej rimlig, struken, KerSod 20101112.") #1 obs. Asköfjärden 2010

length_age3 %>% 
  filter(comments == "Fryst för isotopprov.") #ca 180 ob. Forsmark 2021
ggplot(subset(length_age3, comments %in% "Fryst för isotopprov."), aes(x = year , y = total_length, color = age)) +
  facet_wrap(~location)+
  geom_point()+
  theme_minimal()
# many other "Fryst för isotopprov.bla bla bla"

# studies point to a length decline of 1-2% after freezing for percids. 
# https://www.tandfonline.com/doi/abs/10.1577/1548-8659(1974)103%3C136%3AEOFAFO%3E2.0.CO%3B2
# https://www.sciencedirect.com/science/article/pii/S0165783609001763
# https://onlinelibrary.wiley.com/doi/full/10.1111/j.1439-0426.2012.01958.x.
# If so, that is small enough to ignore - but this of course depends on how big this is in relation to any size 
# differences/changes/effects we may find.if we suspect that freezing is inconsistently reported it may make more 
# sense to not apply any correction factor. however, Since there seems to be some patterns in which locations froze 
# their fish (or in who reports freezing…) it may also be good to compare these patterns to our results 
# -> maybe good to keep info on frozen fish

# check with Noora about the methodology (were the fish frozen before or after the length measurements) and the 
# accuracy in recording freezing by field staff

#####
# select only august samples? I think so
length_age8<-length_age7 %>% 
  filter(month == 8)

summary(length_age8)

# take only female
length_age9<-length_age8 %>% 
  filter(sex == "Hona")

# take only samples >2000
table(length_age9$year)
length_age10<-length_age9 %>% 
  filter(year > 2000)

# set the format for date: may not be right, I saw a mismatch between "year" and "catch date" after transformation of the layout
# length_age10$catch_date<-as.Date(length_age10$catch_date, "%d/%m/%y")

##### extract datasets for Ingrid and for Agnes ####
# extrcat only date*location (lat and long) and export for Ingrid to extract temperature data from loggers
length_age10_to_Ingrid<-length_age10 %>%
  select(c(year,catch_date ,location,long, lat,sub.location)) 
# remove duplicates
duplicated(length_age10_to_Ingrid)
length_age10_to_Ingrid2 = length_age10_to_Ingrid[!duplicated(length_age10_to_Ingrid),]
head(length_age10_to_Ingrid2)
library(openxlsx)
write.xlsx(length_age10_to_Ingrid2, file="C:/Users/sedi0002/Google Drive/FORCE/Output/length_age10_to_Ingrid2.xlsx",
           sheetName = "", colNames = TRUE, rowNames = TRUE, append = F)
# if I want only the coordinates:
length_age10_coordinates<-length_age10 %>%
  select(c(location,long, lat,sub.location))
# remove duplicates
length_age10_coordinates2 = length_age10_coordinates[!duplicated(length_age10_coordinates),]
write.xlsx(length_age10_coordinates2, file="G:/My Drive/FORCE/Output/length_age10_coordinates2.xlsx",
           sheetName = "", colNames = TRUE, rowNames = TRUE, append = F)

# check overlap with gillnet:
overlap_check<-inner_join(length_age10_to_Ingrid2, gillnets7_to_Ingrid2, by = c("year", "location"), relationship = "many-to-many")

head(length_age10_to_Ingrid2)
head(gillnets7_to_Ingrid2)
# boh...is null...

# exctract dataset for Agnes to get stsp estimates:
write.xlsx(length_age10, file="G:/My Drive/FORCE/Output/length_age10.xlsx",
           sheetName = "", colNames = TRUE, rowNames = TRUE, append = F)


##### check differences in F vs M####
ggplot(length_age5, aes(x = age , y = total_length)) +
  geom_point()+
  facet_wrap(~sex)+
  geom_smooth()+ 
  theme_classic(base_size=13)

# calculate mean length at age for F and M:
avg<-tapply(length_age5$total_length,list(length_age5$sex,length_age5$age),mean)
sdpl<-tapply(length_age5$total_length,list(length_age5$sex,length_age5$age),sd)
l<-tapply(length_age5$total_length,list(length_age5$sex,length_age5$age),length)
ci<-sdpl/sqrt(l)
barplot2(avg, beside=T,legend=T,plot.ci=T,ci.l=avg-ci,ci.u=avg+ci, ci.lwd=1,cex.axis=1.5,main = "total_length") 

#####
# merge with stsp, distance from offshore, temp (from satellite) and CPUE of spp (from gillnet data)
#####
# are there any locations in the length dataset that are not in the gillnets dataset? Mönsterås - 1 location will have no CPUE and population data 

unique(length_age10$location) # 28
unique(gillnets_pool$location) # 51
length_age10 %>%
  filter(!(location %in% gillnets_pool$location)) %>%
  select(location) %>%
  unique()
# is there a location called Mönsterås in the original dataset? or maybe under Fångstområde? NO
sort(unique(gillnets1a$Fångstområde ))
sort(unique(gillnets1a$location))
gillnets1a %>%
  filter(location %in% c("Mönsterås"))
# and location*year?
length_age10 %>%
  filter(!(location %in% gillnets_pool$location & year %in% gillnets_pool$year)) %>%
  select(location, year) %>%
  unique()
# out of how many location*year:
length_age10 %>%
  select(location, year) %>%
  unique() %>%
  count()
  
# and sub.location?
unique(length_age10$sub.location) # 37
unique(gillnets_indiv$Fångstområde) #77
length_age10 %>%
  filter(!(sub.location %in% gillnets_indiv$Fångstområde)) %>%
  select(sub.location) %>%
  unique()
# and sub.location*year?
length_age10 %>%
  filter(!(sub.location %in% gillnets_indiv$Fångstområde & year %in% gillnets_indiv$year)) %>%
  select(sub.location, year) %>%
  unique()
#out of how many sub.location*year:
length_age10 %>%
  select(sub.location, year) %>%
  unique()

table(length_age10$gear_code,length_age10$sub.location, length_age10$year)

# however, in some cases, even though I have the location in both datasets, the year is not the same, so I get no
# covariates for the length at age data analysis

length_age10 %>%
  filter(location == "Aspöja")
gillnets_pool %>%
  filter(location == "Aspöja")

table(length_age10$location, length_age10$year)
table(gillnets_pool$location, gillnets_pool$year)

#different gear, in gillnets we have filterd out based on K064. Now fixed

# check coordinates for Kvädöfjärden:
length_age10 %>%
  filter(location == "Kvädöfjärden") %>%
  select(sub.location, lat, long) %>%
  unique()

#####
# merge with stsp data and dist from offshore. 

# convert gear to factor, rename it and rename its levels:
stsp$gear_code <- as.factor(stsp$gear)
# Check the current levels
levels(stsp$gear_code)
# Rename the levels
levels(as.factor(length_age10$gear_code))
levels(stsp$gear_code) <- c("K009","K053", "K059","K064")
# delete  column gear
stsp$gear <- NULL

# calculate lag and cumulative estimates for stsp
# sort, if needed, by consecutive years per location
stsp_lag<-stsp %>% 
  arrange(location,sub.location,gear_code,year) 
head(stsp_lag)

stsp_lag <- stsp_lag %>%
  group_by(location, sub.location,gear_code) %>%
  mutate(BIASmean_1YearBefore = dplyr::lag(BIASmean, n = 1, default = NA)) %>%
  mutate(BIASmean_2YearBefore = dplyr::lag(BIASmean, n = 2, default = NA)) %>%
  mutate(BIASmean_3YearBefore = dplyr::lag(BIASmean, n = 3, default = NA)) %>%
  mutate(BIASmean_4YearBefore = dplyr::lag(BIASmean, n = 4, default = NA)) %>%
  mutate(BIASmean_5YearBefore = dplyr::lag(BIASmean, n = 5, default = NA)) 

stsp_lag$BIASmean_avg_since_1YearBefore<-(stsp_lag$BIASmean+
                                            stsp_lag$BIASmean_1YearBefore)/2
stsp_lag$BIASmean_avg_since_2YearBefore<-(stsp_lag$BIASmean+
                                                         stsp_lag$BIASmean_1YearBefore+
                                                         stsp_lag$BIASmean_2YearBefore)/3
stsp_lag$BIASmean_avg_since_3YearBefore<-(stsp_lag$BIASmean+
                                                         stsp_lag$BIASmean_1YearBefore+
                                                         stsp_lag$BIASmean_2YearBefore+
                                                         stsp_lag$BIASmean_3YearBefore)/4
stsp_lag$BIASmean_avg_since_4YearBefore<-(stsp_lag$BIASmean+
                                                         stsp_lag$BIASmean_1YearBefore+
                                                         stsp_lag$BIASmean_2YearBefore+
                                                         stsp_lag$BIASmean_3YearBefore+
                                                         stsp_lag$BIASmean_4YearBefore)/5
stsp_lag$BIASmean_avg_since_5YearBefore<-(stsp_lag$BIASmean+
                                                         stsp_lag$BIASmean_1YearBefore+
                                                         stsp_lag$BIASmean_2YearBefore+
                                                         stsp_lag$BIASmean_3YearBefore+
                                                         stsp_lag$BIASmean_4YearBefore+
                                                         stsp_lag$BIASmean_5YearBefore)/6

stsp_lag$BIASmean_sum_since_1YearBefore<-(stsp_lag$BIASmean+
                                            stsp_lag$BIASmean_1YearBefore)
stsp_lag$BIASmean_sum_since_2YearBefore<-(stsp_lag$BIASmean+
                                            stsp_lag$BIASmean_1YearBefore+
                                            stsp_lag$BIASmean_2YearBefore)
stsp_lag$BIASmean_sum_since_3YearBefore<-(stsp_lag$BIASmean+
                                            stsp_lag$BIASmean_1YearBefore+
                                            stsp_lag$BIASmean_2YearBefore+
                                            stsp_lag$BIASmean_3YearBefore)
stsp_lag$BIASmean_sum_since_4YearBefore<-(stsp_lag$BIASmean+
                                            stsp_lag$BIASmean_1YearBefore+
                                            stsp_lag$BIASmean_2YearBefore+
                                            stsp_lag$BIASmean_3YearBefore+
                                            stsp_lag$BIASmean_4YearBefore)
stsp_lag$BIASmean_sum_since_5YearBefore<-(stsp_lag$BIASmean+
                                            stsp_lag$BIASmean_1YearBefore+
                                            stsp_lag$BIASmean_2YearBefore+
                                            stsp_lag$BIASmean_3YearBefore+
                                            stsp_lag$BIASmean_4YearBefore+
                                            stsp_lag$BIASmean_5YearBefore)

# merge with stsp data:  merge and keep all records in left dataset, and only matching record in right dataset
length_age10a<-left_join(length_age10, stsp_lag, by = c("year","location","sub.location","gear_code")) 
# same for distance from offshore data:
# convert gear to factor, rename it and rename its levels:
dist_offshore$gear_code <- as.factor(dist_offshore$gear)
# Check the current levels
levels(dist_offshore$gear_code)
# Rename the levels
levels(dist_offshore$gear_code) <- c("K009","K053", "K059","K064")
# delete  column gear
dist_offshore$gear <- NULL

# I got an additional data of distance from offshore:
head(dist_offshore_additional)
#rename column distance:
dist_offshore_additional <- dist_offshore_additional %>%
  rename(distance = dist.to.offshore)
# remove lat and long columns:
dist_offshore_additional <- dist_offshore_additional %>%
  select(-lat, -long)

# check gear in sub.locations: ok
table(dist_offshore_additional$sub.location,dist_offshore_additional$gear_code) 
table(length_age10b$sub.location,length_age10b$gear_code) 

# cacluate avg by sublocations (as now distance varies with stations within sub.locations)
dist_offshore_additional_avg <- dist_offshore_additional %>%
  group_by(location, sub.location, gear_code) %>%
  summarise(distance = mean(distance, na.rm = TRUE)) 
# remove Östra Gotlands m kustvatten, which I already have:
dist_offshore_additional_avg2<-subset(dist_offshore_additional_avg, sub.location != "Ö Gotlands m kustvatten")

# stack the files with distance data:
head(dist_offshore)
head(dist_offshore_additional_avg2)
#Reorder columns of dist_offshore_additional_avg to match df1
dist_offshore_additional_avg_aligned <- dist_offshore_additional_avg2[, names(dist_offshore)]
# Stack the datasets
dist_all <- rbind(dist_offshore, dist_offshore_additional_avg_aligned)
# remove duplicate (NAs):
dist_all2<-na.omit(dist_all)

# export for storing in the repository
library(openxlsx)
write.xlsx(dist_all2, file="G:/My Drive/dist_all2.xlsx",
           sheetName = "", colNames = TRUE, rowNames = TRUE, append = F)


# merge with dist from offshore data:
length_age10b<-left_join(length_age10a, dist_all2, by = c("location","sub.location","gear_code")) 

# merge with satellite temp data:
# calculate lag and cumulative estimates for temp
# sort, if needed, by consecutive years per location
temp_satellite_all_lag<-temp_satellite_all %>% 
  arrange(location,sub.location,gear_code,year) 
head(temp_satellite_all_lag)

temp_satellite_all_lag <- temp_satellite_all_lag %>%
  group_by(location, sub.location,gear_code) %>%
  mutate(avg_temp_year_1YearBefore = dplyr::lag(avg_temp_year, n = 1, default = NA)) %>%
  mutate(avg_temp_year_2YearBefore = dplyr::lag(avg_temp_year, n = 2, default = NA)) %>%
  mutate(avg_temp_year_3YearBefore = dplyr::lag(avg_temp_year, n = 3, default = NA)) %>%
  mutate(avg_temp_year_4YearBefore = dplyr::lag(avg_temp_year, n = 4, default = NA)) %>%
  mutate(avg_temp_year_5YearBefore = dplyr::lag(avg_temp_year, n = 5, default = NA)) %>%
  
  mutate(dd_year_1YearBefore = dplyr::lag(dd_year, n = 1, default = NA)) %>%
  mutate(dd_year_2YearBefore = dplyr::lag(dd_year, n = 2, default = NA)) %>%
  mutate(dd_year_3YearBefore = dplyr::lag(dd_year, n = 3, default = NA)) %>%
  mutate(dd_year_4YearBefore = dplyr::lag(dd_year, n = 4, default = NA)) %>%
  mutate(dd_year_5YearBefore = dplyr::lag(dd_year, n = 5, default = NA)) %>%
  
  mutate(avg_temp_summer_1YearBefore = dplyr::lag(avg_temp_summer, n = 1, default = NA)) %>%
  mutate(avg_temp_summer_2YearBefore = dplyr::lag(avg_temp_summer, n = 2, default = NA)) %>%
  mutate(avg_temp_summer_3YearBefore = dplyr::lag(avg_temp_summer, n = 3, default = NA)) %>%
  mutate(avg_temp_summer_4YearBefore = dplyr::lag(avg_temp_summer, n = 4, default = NA)) %>%
  mutate(avg_temp_summer_5YearBefore = dplyr::lag(avg_temp_summer, n = 5, default = NA)) %>%
  
  mutate(avg_temp_winter_1YearBefore = dplyr::lag(avg_temp_winter, n = 1, default = NA)) %>%
  mutate(avg_temp_winter_2YearBefore = dplyr::lag(avg_temp_winter, n = 2, default = NA)) %>%
  mutate(avg_temp_winter_3YearBefore = dplyr::lag(avg_temp_winter, n = 3, default = NA)) %>%
  mutate(avg_temp_winter_4YearBefore = dplyr::lag(avg_temp_winter, n = 4, default = NA)) %>%
  mutate(avg_temp_winter_5YearBefore = dplyr::lag(avg_temp_winter, n = 5, default = NA)) %>%
  
  mutate(avg_temp_exceeding_10_year_1YearBefore = dplyr::lag(avg_temp_exceeding_10_year, n = 1, default = NA)) %>%
  mutate(avg_temp_exceeding_10_year_2YearBefore = dplyr::lag(avg_temp_exceeding_10_year, n = 2, default = NA)) %>%
  mutate(avg_temp_exceeding_10_year_3YearBefore = dplyr::lag(avg_temp_exceeding_10_year, n = 3, default = NA)) %>%
  mutate(avg_temp_exceeding_10_year_4YearBefore = dplyr::lag(avg_temp_exceeding_10_year, n = 4, default = NA)) %>%
  mutate(avg_temp_exceeding_10_year_5YearBefore = dplyr::lag(avg_temp_exceeding_10_year, n = 5, default = NA)) %>%

  mutate(n_days_exceeding_10_year_1YearBefore = dplyr::lag(n_days_exceeding_10_year, n = 1, default = NA)) %>%
  mutate(n_days_exceeding_10_year_2YearBefore = dplyr::lag(n_days_exceeding_10_year, n = 2, default = NA)) %>%
  mutate(n_days_exceeding_10_year_3YearBefore = dplyr::lag(n_days_exceeding_10_year, n = 3, default = NA)) %>%
  mutate(n_days_exceeding_10_year_4YearBefore = dplyr::lag(n_days_exceeding_10_year, n = 4, default = NA)) %>%
  mutate(n_days_exceeding_10_year_5YearBefore = dplyr::lag(n_days_exceeding_10_year, n = 5, default = NA)) %>%

  mutate(first_day_exceeding_10_julian_1YearBefore = dplyr::lag(first_day_exceeding_10_julian, n = 1, default = NA)) %>%
  mutate(first_day_exceeding_10_julian_2YearBefore = dplyr::lag(first_day_exceeding_10_julian, n = 2, default = NA)) %>%
  mutate(first_day_exceeding_10_julian_3YearBefore = dplyr::lag(first_day_exceeding_10_julian, n = 3, default = NA)) %>%
  mutate(first_day_exceeding_10_julian_4YearBefore = dplyr::lag(first_day_exceeding_10_julian, n = 4, default = NA)) %>%
  mutate(first_day_exceeding_10_julian_5YearBefore = dplyr::lag(first_day_exceeding_10_julian, n = 5, default = NA))

    
temp_satellite_all_lag$temp_year_avg_since_1YearBefore<-(temp_satellite_all_lag$avg_temp_jan_jul+
                                                          temp_satellite_all_lag$avg_temp_year_1YearBefore)/2
temp_satellite_all_lag$temp_year_avg_since_2YearBefore<-(temp_satellite_all_lag$avg_temp_jan_jul+
                                                      temp_satellite_all_lag$avg_temp_year_1YearBefore+
                                                      temp_satellite_all_lag$avg_temp_year_2YearBefore)/3
temp_satellite_all_lag$temp_year_avg_since_3YearBefore<-(temp_satellite_all_lag$avg_temp_jan_jul+
                                                      temp_satellite_all_lag$avg_temp_year_1YearBefore+
                                                      temp_satellite_all_lag$avg_temp_year_2YearBefore+
                                                      temp_satellite_all_lag$avg_temp_year_3YearBefore)/4
temp_satellite_all_lag$temp_year_avg_since_4YearBefore<-(temp_satellite_all_lag$avg_temp_jan_jul+
                                                      temp_satellite_all_lag$avg_temp_year_1YearBefore+
                                                      temp_satellite_all_lag$avg_temp_year_2YearBefore+
                                                      temp_satellite_all_lag$avg_temp_year_3YearBefore+
                                                      temp_satellite_all_lag$avg_temp_year_4YearBefore)/5
temp_satellite_all_lag$temp_year_avg_since_5YearBefore<-(temp_satellite_all_lag$avg_temp_jan_jul+
                                                      temp_satellite_all_lag$avg_temp_year_1YearBefore+
                                                      temp_satellite_all_lag$avg_temp_year_2YearBefore+
                                                      temp_satellite_all_lag$avg_temp_year_3YearBefore+
                                                      temp_satellite_all_lag$avg_temp_year_4YearBefore+
                                                      temp_satellite_all_lag$avg_temp_year_5YearBefore)/6

temp_satellite_all_lag$temp_summer_avg_since_1YearBefore<-(temp_satellite_all_lag$avg_temp_april_jul+
                                                           temp_satellite_all_lag$avg_temp_summer_1YearBefore)/2
temp_satellite_all_lag$temp_summer_avg_since_2YearBefore<-(temp_satellite_all_lag$avg_temp_april_jul+
                                                           temp_satellite_all_lag$avg_temp_summer_1YearBefore+
                                                           temp_satellite_all_lag$avg_temp_summer_2YearBefore)/3
temp_satellite_all_lag$temp_summer_avg_since_3YearBefore<-(temp_satellite_all_lag$avg_temp_april_jul+
                                                           temp_satellite_all_lag$avg_temp_summer_1YearBefore+
                                                           temp_satellite_all_lag$avg_temp_summer_2YearBefore+
                                                           temp_satellite_all_lag$avg_temp_summer_3YearBefore)/4
temp_satellite_all_lag$temp_summer_avg_since_4YearBefore<-(temp_satellite_all_lag$avg_temp_april_jul+
                                                           temp_satellite_all_lag$avg_temp_summer_1YearBefore+
                                                           temp_satellite_all_lag$avg_temp_summer_2YearBefore+
                                                           temp_satellite_all_lag$avg_temp_summer_3YearBefore+
                                                           temp_satellite_all_lag$avg_temp_summer_4YearBefore)/5
temp_satellite_all_lag$temp_summer_avg_since_5YearBefore<-(temp_satellite_all_lag$avg_temp_april_jul+
                                                           temp_satellite_all_lag$avg_temp_summer_1YearBefore+
                                                           temp_satellite_all_lag$avg_temp_summer_2YearBefore+
                                                           temp_satellite_all_lag$avg_temp_summer_3YearBefore+
                                                           temp_satellite_all_lag$avg_temp_summer_4YearBefore+
                                                           temp_satellite_all_lag$avg_temp_summer_5YearBefore)/6

temp_satellite_all_lag$temp_winter_avg_since_1YearBefore<-(temp_satellite_all_lag$avg_temp_jan_mar+
                                                             temp_satellite_all_lag$avg_temp_winter_1YearBefore)/2
temp_satellite_all_lag$temp_winter_avg_since_2YearBefore<-(temp_satellite_all_lag$avg_temp_jan_mar+
                                                             temp_satellite_all_lag$avg_temp_winter_1YearBefore+
                                                             temp_satellite_all_lag$avg_temp_winter_2YearBefore)/3
temp_satellite_all_lag$temp_winter_avg_since_3YearBefore<-(temp_satellite_all_lag$avg_temp_jan_mar+
                                                             temp_satellite_all_lag$avg_temp_winter_1YearBefore+
                                                             temp_satellite_all_lag$avg_temp_winter_2YearBefore+
                                                             temp_satellite_all_lag$avg_temp_winter_3YearBefore)/4
temp_satellite_all_lag$temp_winter_avg_since_4YearBefore<-(temp_satellite_all_lag$avg_temp_jan_mar+
                                                             temp_satellite_all_lag$avg_temp_winter_1YearBefore+
                                                             temp_satellite_all_lag$avg_temp_winter_2YearBefore+
                                                             temp_satellite_all_lag$avg_temp_winter_3YearBefore+
                                                             temp_satellite_all_lag$avg_temp_winter_4YearBefore)/5
temp_satellite_all_lag$temp_winter_avg_since_5YearBefore<-(temp_satellite_all_lag$avg_temp_jan_mar+
                                                             temp_satellite_all_lag$avg_temp_winter_1YearBefore+
                                                             temp_satellite_all_lag$avg_temp_winter_2YearBefore+
                                                             temp_satellite_all_lag$avg_temp_winter_3YearBefore+
                                                             temp_satellite_all_lag$avg_temp_winter_4YearBefore+
                                                             temp_satellite_all_lag$avg_temp_winter_5YearBefore)/6

temp_satellite_all_lag$temp_exceeding_10_year_avg_since_1YearBefore<-(temp_satellite_all_lag$avg_temp_exceeding_10_jan_jul+
                                                           temp_satellite_all_lag$avg_temp_exceeding_10_year_1YearBefore)/2
temp_satellite_all_lag$temp_exceeding_10_year_avg_since_2YearBefore<-(temp_satellite_all_lag$avg_temp_exceeding_10_jan_jul+
                                                           temp_satellite_all_lag$avg_temp_exceeding_10_year_1YearBefore+
                                                           temp_satellite_all_lag$avg_temp_exceeding_10_year_2YearBefore)/3
temp_satellite_all_lag$temp_exceeding_10_year_avg_since_3YearBefore<-(temp_satellite_all_lag$avg_temp_exceeding_10_jan_jul+
                                                           temp_satellite_all_lag$avg_temp_exceeding_10_year_1YearBefore+
                                                           temp_satellite_all_lag$avg_temp_exceeding_10_year_2YearBefore+
                                                           temp_satellite_all_lag$avg_temp_exceeding_10_year_3YearBefore)/4
temp_satellite_all_lag$temp_exceeding_10_year_avg_since_4YearBefore<-(temp_satellite_all_lag$avg_temp_exceeding_10_jan_jul+
                                                           temp_satellite_all_lag$avg_temp_exceeding_10_year_1YearBefore+
                                                           temp_satellite_all_lag$avg_temp_exceeding_10_year_2YearBefore+
                                                           temp_satellite_all_lag$avg_temp_exceeding_10_year_3YearBefore+
                                                           temp_satellite_all_lag$avg_temp_exceeding_10_year_4YearBefore)/5
temp_satellite_all_lag$temp_exceeding_10_year_avg_since_5YearBefore<-(temp_satellite_all_lag$avg_temp_exceeding_10_jan_jul+
                                                           temp_satellite_all_lag$avg_temp_exceeding_10_year_1YearBefore+
                                                           temp_satellite_all_lag$avg_temp_exceeding_10_year_2YearBefore+
                                                           temp_satellite_all_lag$avg_temp_exceeding_10_year_3YearBefore+
                                                           temp_satellite_all_lag$avg_temp_exceeding_10_year_4YearBefore+
                                                           temp_satellite_all_lag$avg_temp_exceeding_10_year_5YearBefore)/6

temp_satellite_all_lag$dd_year_sum_since_1YearBefore<-temp_satellite_all_lag$dd_jan_jul+
                                                           temp_satellite_all_lag$dd_year_1YearBefore
temp_satellite_all_lag$dd_year_sum_since_2YearBefore<-temp_satellite_all_lag$dd_jan_jul+
                                                           temp_satellite_all_lag$dd_year_1YearBefore+
                                                           temp_satellite_all_lag$dd_year_2YearBefore
temp_satellite_all_lag$dd_year_sum_since_3YearBefore<-temp_satellite_all_lag$dd_jan_jul+
                                                           temp_satellite_all_lag$dd_year_1YearBefore+
                                                           temp_satellite_all_lag$dd_year_2YearBefore+
                                                           temp_satellite_all_lag$dd_year_3YearBefore
temp_satellite_all_lag$dd_year_sum_since_4YearBefore<-temp_satellite_all_lag$dd_jan_jul+
                                                           temp_satellite_all_lag$dd_year_1YearBefore+
                                                           temp_satellite_all_lag$dd_year_2YearBefore+
                                                           temp_satellite_all_lag$dd_year_3YearBefore+
                                                           temp_satellite_all_lag$dd_year_4YearBefore
temp_satellite_all_lag$dd_year_sum_since_5YearBefore<-temp_satellite_all_lag$dd_jan_jul+
                                                           temp_satellite_all_lag$dd_year_1YearBefore+
                                                           temp_satellite_all_lag$dd_year_2YearBefore+
                                                           temp_satellite_all_lag$dd_year_3YearBefore+
                                                           temp_satellite_all_lag$dd_year_4YearBefore+
                                                           temp_satellite_all_lag$dd_year_5YearBefore

temp_satellite_all_lag$dd_year_avg_since_1YearBefore<-(temp_satellite_all_lag$dd_jan_jul+
                                                         temp_satellite_all_lag$dd_year_1YearBefore)/2
temp_satellite_all_lag$dd_year_avg_since_2YearBefore<-(temp_satellite_all_lag$dd_jan_jul+
                                                         temp_satellite_all_lag$dd_year_1YearBefore+
                                                         temp_satellite_all_lag$dd_year_2YearBefore)/3
temp_satellite_all_lag$dd_year_avg_since_3YearBefore<-(temp_satellite_all_lag$dd_jan_jul+
                                                         temp_satellite_all_lag$dd_year_1YearBefore+
                                                         temp_satellite_all_lag$dd_year_2YearBefore+
                                                         temp_satellite_all_lag$dd_year_3YearBefore)/4
temp_satellite_all_lag$dd_year_avg_since_4YearBefore<-(temp_satellite_all_lag$dd_jan_jul+
                                                         temp_satellite_all_lag$dd_year_1YearBefore+
                                                         temp_satellite_all_lag$dd_year_2YearBefore+
                                                         temp_satellite_all_lag$dd_year_3YearBefore+
                                                         temp_satellite_all_lag$dd_year_4YearBefore)/5
temp_satellite_all_lag$dd_year_avg_since_5YearBefore<-(temp_satellite_all_lag$dd_jan_jul+
                                                         temp_satellite_all_lag$dd_year_1YearBefore+
                                                         temp_satellite_all_lag$dd_year_2YearBefore+
                                                         temp_satellite_all_lag$dd_year_3YearBefore+
                                                         temp_satellite_all_lag$dd_year_4YearBefore+
                                                         temp_satellite_all_lag$dd_year_5YearBefore)/6

temp_satellite_all_lag$n_days_exceeding_10_year_avg_since_1YearBefore<-(temp_satellite_all_lag$n_days_exceeding_10_jan_jul+
                                                                        temp_satellite_all_lag$n_days_exceeding_10_year_1YearBefore)/2
temp_satellite_all_lag$n_days_exceeding_10_year_avg_since_2YearBefore<-(temp_satellite_all_lag$n_days_exceeding_10_jan_jul+
                                                                        temp_satellite_all_lag$n_days_exceeding_10_year_1YearBefore+
                                                                        temp_satellite_all_lag$n_days_exceeding_10_year_2YearBefore)/3
temp_satellite_all_lag$n_days_exceeding_10_year_avg_since_3YearBefore<-(temp_satellite_all_lag$n_days_exceeding_10_jan_jul+
                                                                        temp_satellite_all_lag$n_days_exceeding_10_year_1YearBefore+
                                                                        temp_satellite_all_lag$n_days_exceeding_10_year_2YearBefore+
                                                                        temp_satellite_all_lag$n_days_exceeding_10_year_3YearBefore)/4
temp_satellite_all_lag$n_days_exceeding_10_year_avg_since_4YearBefore<-(temp_satellite_all_lag$n_days_exceeding_10_jan_jul+
                                                                        temp_satellite_all_lag$n_days_exceeding_10_year_1YearBefore+
                                                                        temp_satellite_all_lag$n_days_exceeding_10_year_2YearBefore+
                                                                        temp_satellite_all_lag$n_days_exceeding_10_year_3YearBefore+
                                                                        temp_satellite_all_lag$n_days_exceeding_10_year_4YearBefore)/5
temp_satellite_all_lag$n_days_exceeding_10_year_avg_since_5YearBefore<-(temp_satellite_all_lag$n_days_exceeding_10_jan_jul+
                                                                        temp_satellite_all_lag$n_days_exceeding_10_year_1YearBefore+
                                                                        temp_satellite_all_lag$n_days_exceeding_10_year_2YearBefore+
                                                                        temp_satellite_all_lag$n_days_exceeding_10_year_3YearBefore+
                                                                        temp_satellite_all_lag$n_days_exceeding_10_year_4YearBefore+
                                                                        temp_satellite_all_lag$n_days_exceeding_10_year_5YearBefore)/6

temp_satellite_all_lag$n_days_exceeding_10_year_sum_since_1YearBefore<-temp_satellite_all_lag$n_days_exceeding_10_jan_jul+
                                                                          temp_satellite_all_lag$n_days_exceeding_10_year_1YearBefore
temp_satellite_all_lag$n_days_exceeding_10_year_sum_since_2YearBefore<-temp_satellite_all_lag$n_days_exceeding_10_jan_jul+
                                                                          temp_satellite_all_lag$n_days_exceeding_10_year_1YearBefore+
                                                                          temp_satellite_all_lag$n_days_exceeding_10_year_2YearBefore
temp_satellite_all_lag$n_days_exceeding_10_year_sum_since_3YearBefore<-temp_satellite_all_lag$n_days_exceeding_10_jan_jul+
                                                                          temp_satellite_all_lag$n_days_exceeding_10_year_1YearBefore+
                                                                          temp_satellite_all_lag$n_days_exceeding_10_year_2YearBefore+
                                                                          temp_satellite_all_lag$n_days_exceeding_10_year_3YearBefore
temp_satellite_all_lag$n_days_exceeding_10_year_sum_since_4YearBefore<-temp_satellite_all_lag$n_days_exceeding_10_jan_jul+
                                                                          temp_satellite_all_lag$n_days_exceeding_10_year_1YearBefore+
                                                                          temp_satellite_all_lag$n_days_exceeding_10_year_2YearBefore+
                                                                          temp_satellite_all_lag$n_days_exceeding_10_year_3YearBefore+
                                                                          temp_satellite_all_lag$n_days_exceeding_10_year_4YearBefore
temp_satellite_all_lag$n_days_exceeding_10_year_sum_since_5YearBefore<-temp_satellite_all_lag$n_days_exceeding_10_jan_jul+
                                                                          temp_satellite_all_lag$n_days_exceeding_10_year_1YearBefore+
                                                                          temp_satellite_all_lag$n_days_exceeding_10_year_2YearBefore+
                                                                          temp_satellite_all_lag$n_days_exceeding_10_year_3YearBefore+
                                                                          temp_satellite_all_lag$n_days_exceeding_10_year_4YearBefore+
                                                                          temp_satellite_all_lag$n_days_exceeding_10_year_5YearBefore

temp_satellite_all_lag$first_day_exceeding_10_julian_avg_since_1YearBefore<-(temp_satellite_all_lag$first_day_exceeding_10_julian+
                                                                          temp_satellite_all_lag$first_day_exceeding_10_julian_1YearBefore)/2
temp_satellite_all_lag$first_day_exceeding_10_julian_avg_since_2YearBefore<-(temp_satellite_all_lag$first_day_exceeding_10_julian+
                                                                          temp_satellite_all_lag$first_day_exceeding_10_julian_1YearBefore+
                                                                          temp_satellite_all_lag$first_day_exceeding_10_julian_2YearBefore)/3
temp_satellite_all_lag$first_day_exceeding_10_julian_avg_since_3YearBefore<-(temp_satellite_all_lag$first_day_exceeding_10_julian+
                                                                          temp_satellite_all_lag$first_day_exceeding_10_julian_1YearBefore+
                                                                          temp_satellite_all_lag$first_day_exceeding_10_julian_2YearBefore+
                                                                          temp_satellite_all_lag$first_day_exceeding_10_julian_3YearBefore)/4
temp_satellite_all_lag$first_day_exceeding_10_julian_avg_since_4YearBefore<-(temp_satellite_all_lag$first_day_exceeding_10_julian+
                                                                          temp_satellite_all_lag$first_day_exceeding_10_julian_1YearBefore+
                                                                          temp_satellite_all_lag$first_day_exceeding_10_julian_2YearBefore+
                                                                          temp_satellite_all_lag$first_day_exceeding_10_julian_3YearBefore+
                                                                          temp_satellite_all_lag$first_day_exceeding_10_julian_4YearBefore)/5
temp_satellite_all_lag$first_day_exceeding_10_julian_avg_since_5YearBefore<-(temp_satellite_all_lag$first_day_exceeding_10_julian+
                                                                          temp_satellite_all_lag$first_day_exceeding_10_julian_1YearBefore+
                                                                          temp_satellite_all_lag$first_day_exceeding_10_julian_2YearBefore+
                                                                          temp_satellite_all_lag$first_day_exceeding_10_julian_3YearBefore+
                                                                          temp_satellite_all_lag$first_day_exceeding_10_julian_4YearBefore+
                                                                          temp_satellite_all_lag$first_day_exceeding_10_julian_5YearBefore)/6


# merge with temp data:  merge and keep all records in left dataset, and only matching record in right dataset
length_age10c<-left_join(length_age10b, temp_satellite_all_lag, by = c("year","location","sub.location","gear_code")) 


# merge with gillnets data:   group by sublocation!
length_age11<-left_join(length_age10c, gillnets_pool_lag, by = c("year","location", "sub.location")) 
head(length_age11)

# remove unnecessary columns:
length_age12<-length_age11 %>%
  select(-c(species,program,survey, gear, gear.code, ID, aging_method,somatic_weight_type,sex, comments,approved,
            sampling_method))

summary(length_age12)

# convert negative values of dist from offshore to zeros:
hist(length_age12$distance)
length_age12$distance[length_age12$distance < 0] <- 0
# check dist from offshore for Gotland: ok
unique(length_age12$sub.location)
length_age12 %>%
  filter(location == "Östra Gotlands m kustvatten") %>%
  select(distance) %>%
  unique()

# assign covariates specifically to each fish based on its size and age:
# create subsets for each age class, work out the covariates, and then stack them:
length_age12_age2<-length_age12 %>% 
  filter(age == 2)
length_age12_age3<-length_age12 %>% 
  filter(age == 3)
length_age12_age4<-length_age12 %>% 
  filter(age == 4)
length_age12_age5<-length_age12 %>% 
  filter(age == 5)

# copy all integrated measurements (avg) of CPUE of spp and conspecifics over the whole life span of that age class:
# age 2
length_age12_age2$BIASmean_avg_lifespan<-length_age12_age2$BIASmean_avg_since_2YearBefore
length_age12_age2$cyprinids_avg_lifespan<-length_age12_age2$cyprinids_avg_since_2YearBefore
length_age12_age2$totCPUE_Mört_avg_lifespan<-length_age12_age2$totCPUE_Mört_avg_since_2YearBefore
length_age12_age2$all_prey_avg_lifespan<-length_age12_age2$all_prey_avg_since_2YearBefore
length_age12_age2$totCPUE_Abborre_avg_lifespan<-length_age12_age2$totCPUE_Abborre_avg_since_2YearBefore

length_age12_age2$temp_year_avg_lifespan<-length_age12_age2$temp_year_avg_since_2YearBefore
length_age12_age2$temp_summer_avg_lifespan<-length_age12_age2$temp_summer_avg_since_2YearBefore
length_age12_age2$temp_winter_avg_lifespan<-length_age12_age2$temp_winter_avg_since_2YearBefore
length_age12_age2$temp_exceeding_10_year_avg_lifespan<-length_age12_age2$temp_exceeding_10_year_avg_since_2YearBefore
length_age12_age2$dd_year_sum_lifespan<-length_age12_age2$dd_year_sum_since_2YearBefore
length_age12_age2$dd_year_avg_lifespan<-length_age12_age2$dd_year_avg_since_2YearBefore
length_age12_age2$n_days_exceeding_10_year_avg_lifespan<-length_age12_age2$n_days_exceeding_10_year_avg_since_2YearBefore
length_age12_age2$n_days_exceeding_10_year_sum_lifespan<-length_age12_age2$n_days_exceeding_10_year_sum_since_2YearBefore
length_age12_age2$first_day_exceeding_10_julian_avg_lifespan<-length_age12_age2$first_day_exceeding_10_julian_avg_since_2YearBefore

# to match each fish with conspecific of the same length, split the dataset:
length_age12_age2_less25<-length_age12_age2 %>%
  filter(total_length < 250)
length_age12_age2_25andabove<-length_age12_age2 %>%
  filter(total_length > 249)
length_age12_age2_less25$CPUE_Abbo_samesize_avg_lifespan<-length_age12_age2_less25$CPUE_Abborre_less25_avg_since_2YearBefore
length_age12_age2_25andabove$CPUE_Abbo_samesize_avg_lifespan<-length_age12_age2_25andabove$CPUE_Abborre_25andabove_avg_since_2YearBefore
# later I will need this too:
length_age12_age2_less25$CPUE_Abbo_samesize<-length_age12_age2_less25$CPUE_Abborre_less25
length_age12_age2_25andabove$CPUE_Abbo_samesize<-length_age12_age2_25andabove$CPUE_Abborre_25andabove

# age3
length_age12_age3$BIASmean_avg_lifespan<-length_age12_age3$BIASmean_avg_since_3YearBefore
length_age12_age3$cyprinids_avg_lifespan<-length_age12_age3$cyprinids_avg_since_3YearBefore
length_age12_age3$totCPUE_Mört_avg_lifespan<-length_age12_age3$totCPUE_Mört_avg_since_3YearBefore
length_age12_age3$all_prey_avg_lifespan<-length_age12_age3$all_prey_avg_since_3YearBefore
length_age12_age3$totCPUE_Abborre_avg_lifespan<-length_age12_age3$totCPUE_Abborre_avg_since_3YearBefore

length_age12_age3$temp_year_avg_lifespan<-length_age12_age3$temp_year_avg_since_3YearBefore
length_age12_age3$temp_summer_avg_lifespan<-length_age12_age3$temp_summer_avg_since_3YearBefore
length_age12_age3$temp_winter_avg_lifespan<-length_age12_age3$temp_winter_avg_since_3YearBefore
length_age12_age3$temp_exceeding_10_year_avg_lifespan<-length_age12_age3$temp_exceeding_10_year_avg_since_3YearBefore
length_age12_age3$dd_year_sum_lifespan<-length_age12_age3$dd_year_sum_since_3YearBefore
length_age12_age3$dd_year_avg_lifespan<-length_age12_age3$dd_year_avg_since_3YearBefore
length_age12_age3$n_days_exceeding_10_year_avg_lifespan<-length_age12_age3$n_days_exceeding_10_year_avg_since_3YearBefore
length_age12_age3$n_days_exceeding_10_year_sum_lifespan<-length_age12_age3$n_days_exceeding_10_year_sum_since_3YearBefore
length_age12_age3$first_day_exceeding_10_julian_avg_lifespan<-length_age12_age3$first_day_exceeding_10_julian_avg_since_3YearBefore

# to match each fish with conspecific of the same length, split the dataset:
length_age12_age3_less25<-length_age12_age3 %>%
  filter(total_length < 250)
length_age12_age3_25andabove<-length_age12_age3 %>%
  filter(total_length > 249)
length_age12_age3_less25$CPUE_Abbo_samesize_avg_lifespan<-length_age12_age3_less25$CPUE_Abborre_less25_avg_since_3YearBefore
length_age12_age3_25andabove$CPUE_Abbo_samesize_avg_lifespan<-length_age12_age3_25andabove$CPUE_Abborre_25andabove_avg_since_3YearBefore
# later I will need this too:
length_age12_age3_less25$CPUE_Abbo_samesize<-length_age12_age3_less25$CPUE_Abborre_less25
length_age12_age3_25andabove$CPUE_Abbo_samesize<-length_age12_age3_25andabove$CPUE_Abborre_25andabove

# age4
length_age12_age4$BIASmean_avg_lifespan<-length_age12_age4$BIASmean_avg_since_4YearBefore
length_age12_age4$cyprinids_avg_lifespan<-length_age12_age4$cyprinids_avg_since_4YearBefore
length_age12_age4$totCPUE_Mört_avg_lifespan<-length_age12_age4$totCPUE_Mört_avg_since_4YearBefore
length_age12_age4$all_prey_avg_lifespan<-length_age12_age4$all_prey_avg_since_4YearBefore
length_age12_age4$totCPUE_Abborre_avg_lifespan<-length_age12_age4$totCPUE_Abborre_avg_since_4YearBefore

length_age12_age4$temp_year_avg_lifespan<-length_age12_age4$temp_year_avg_since_4YearBefore
length_age12_age4$temp_summer_avg_lifespan<-length_age12_age4$temp_summer_avg_since_4YearBefore
length_age12_age4$temp_winter_avg_lifespan<-length_age12_age4$temp_winter_avg_since_4YearBefore
length_age12_age4$temp_exceeding_10_year_avg_lifespan<-length_age12_age4$temp_exceeding_10_year_avg_since_4YearBefore
length_age12_age4$dd_year_sum_lifespan<-length_age12_age4$dd_year_sum_since_4YearBefore
length_age12_age4$dd_year_avg_lifespan<-length_age12_age4$dd_year_avg_since_4YearBefore
length_age12_age4$n_days_exceeding_10_year_avg_lifespan<-length_age12_age4$n_days_exceeding_10_year_avg_since_4YearBefore
length_age12_age4$n_days_exceeding_10_year_sum_lifespan<-length_age12_age4$n_days_exceeding_10_year_sum_since_4YearBefore
length_age12_age4$first_day_exceeding_10_julian_avg_lifespan<-length_age12_age4$first_day_exceeding_10_julian_avg_since_4YearBefore

# to match each fish with conspecific of the same length, split the dataset:
length_age12_age4_less25<-length_age12_age4 %>%
  filter(total_length < 250)
length_age12_age4_25andabove<-length_age12_age4 %>%
  filter(total_length > 249)
length_age12_age4_less25$CPUE_Abbo_samesize_avg_lifespan<-length_age12_age4_less25$CPUE_Abborre_less25_avg_since_4YearBefore
length_age12_age4_25andabove$CPUE_Abbo_samesize_avg_lifespan<-length_age12_age4_25andabove$CPUE_Abborre_25andabove_avg_since_4YearBefore
# later I will need this too:
length_age12_age4_less25$CPUE_Abbo_samesize<-length_age12_age4_less25$CPUE_Abborre_less25
length_age12_age4_25andabove$CPUE_Abbo_samesize<-length_age12_age4_25andabove$CPUE_Abborre_25andabove

# age 5
length_age12_age5$BIASmean_avg_lifespan<-length_age12_age5$BIASmean_avg_since_5YearBefore
length_age12_age5$cyprinids_avg_lifespan<-length_age12_age5$cyprinids_avg_since_5YearBefore
length_age12_age5$totCPUE_Mört_avg_lifespan<-length_age12_age5$totCPUE_Mört_avg_since_5YearBefore
length_age12_age5$all_prey_avg_lifespan<-length_age12_age5$all_prey_avg_since_5YearBefore
length_age12_age5$totCPUE_Abborre_avg_lifespan<-length_age12_age5$totCPUE_Abborre_avg_since_5YearBefore

length_age12_age5$temp_year_avg_lifespan<-length_age12_age5$temp_year_avg_since_5YearBefore
length_age12_age5$temp_summer_avg_lifespan<-length_age12_age5$temp_summer_avg_since_5YearBefore
length_age12_age5$temp_winter_avg_lifespan<-length_age12_age5$temp_winter_avg_since_5YearBefore
length_age12_age5$temp_exceeding_10_year_avg_lifespan<-length_age12_age5$temp_exceeding_10_year_avg_since_5YearBefore
length_age12_age5$dd_year_sum_lifespan<-length_age12_age5$dd_year_sum_since_5YearBefore
length_age12_age5$dd_year_avg_lifespan<-length_age12_age5$dd_year_avg_since_5YearBefore
length_age12_age5$n_days_exceeding_10_year_avg_lifespan<-length_age12_age5$n_days_exceeding_10_year_avg_since_5YearBefore
length_age12_age5$n_days_exceeding_10_year_sum_lifespan<-length_age12_age5$n_days_exceeding_10_year_sum_since_5YearBefore
length_age12_age5$first_day_exceeding_10_julian_avg_lifespan<-length_age12_age5$first_day_exceeding_10_julian_avg_since_5YearBefore

# to match each fish with conspecific of the same length, split the dataset:
length_age12_age5_less25<-length_age12_age5 %>%
  filter(total_length < 250)
length_age12_age5_25andabove<-length_age12_age5 %>%
  filter(total_length > 249)
length_age12_age5_less25$CPUE_Abbo_samesize_avg_lifespan<-length_age12_age5_less25$CPUE_Abborre_less25_avg_since_5YearBefore
length_age12_age5_25andabove$CPUE_Abbo_samesize_avg_lifespan<-length_age12_age5_25andabove$CPUE_Abborre_25andabove_avg_since_5YearBefore
# later I will need this too:
length_age12_age5_less25$CPUE_Abbo_samesize<-length_age12_age5_less25$CPUE_Abborre_less25
length_age12_age5_25andabove$CPUE_Abbo_samesize<-length_age12_age5_25andabove$CPUE_Abborre_25andabove

# stack all subsets:
length_age12_stack<-rbind(length_age12_age2_less25, length_age12_age2_25andabove, 
                          length_age12_age3_less25, length_age12_age3_25andabove,
                          length_age12_age4_less25, length_age12_age4_25andabove,
                          length_age12_age5_less25, length_age12_age5_25andabove)



unique(sort(length_age12$location))
table(length_age12$location, length_age12$year)

#####
# exploration plots
#####

# temp variables vs length split by age
ggplot(length_age12_stack, aes(x = first_day_exceeding_10_julian_avg_lifespan , y = total_length)) +
  geom_point()+
  facet_wrap(~age)+
  geom_smooth(method ="lm")+ 
  theme_classic(base_size=13)

# temp variables vs length split by sublocation
ggplot(length_age12_stack, aes(x = temp_year_avg_lifespan , y = total_length)) +
  geom_point()+
  facet_wrap(~sub.location)+
  geom_smooth(method ="lm")+ 
  theme_classic(base_size=13)

df <- data.frame(length_age12_stack[,c("temp_year_avg_lifespan","temp_summer_avg_lifespan",
                                       "temp_winter_avg_lifespan","temp_exceeding_10_year_avg_lifespan",
                                       "dd_year_sum_lifespan","dd_year_avg_lifespan",
                                       "n_days_exceeding_10_year_avg_lifespan", "n_days_exceeding_10_year_sum_lifespan",
                                       "first_day_exceeding_10_julian_avg_lifespan")])
# plot pairwise scatterplots of covariates:
pairs(df)

# plot avg year temp per year and sub.location
ggplot(length_age12_stack, aes(x = year , y = avg_year_temp)) +
  geom_point()+
  facet_wrap(~sub.location)+
  #geom_smooth()+ 
  theme_classic(base_size=13)

# length at age vs ..:
ggplot(subset(length_age12, age %in% "2"), aes(x = BIASmean , y = total_length)) +
  geom_point()+
  #facet_wrap(~year)+
  geom_smooth(method = "lm")+ 
  labs(title="Age 2")+
  theme_classic(base_size=13)

# split by year. Do it for age 2 and 3 and 4
ggplot(subset(length_age7_age3, year %in% c(2002:2020)), aes(x = avg_year_temp , y = total_length)) +
  geom_point()+
  facet_wrap(~year)+
  #geom_smooth()+ 
  labs(title="Age 3")+
  theme_classic(base_size=13)

# length at age vs densities of conspp
ggplot(length_age7_age4, aes(x = totCPUE_Abborre , y = total_length)) +
  geom_point()+
  geom_smooth(method = "lm")+ 
  labs(title="Age 4")+
  theme_classic(base_size=13)

# length at age vs densities of spp
ggplot(length_age12_age2, aes(x = all_prey , y = total_length)) +
  geom_point()+
  geom_smooth(method = "lm")+ 
  labs(title="Age 2")+
  theme_classic(base_size=13)

# length at age vs  lat: but probably collinear with temp
ggplot(length_age12_age2, aes(x = avg_year_temp , y = lat)) +
  geom_point()

# length at age vs year
ggplot(length_age7_age2to4, aes(x = year , y = total_length)) +
  geom_point()+
  geom_smooth(method = "lm")+ 
  facet_wrap(~age)+
  labs(title="")+
  theme_classic(base_size=13)

# length at age vs locations and year
ggplot(length_age12_age5, aes(x = year , y = total_length)) +
  geom_point()+
  geom_smooth(method = "lm")+ 
  facet_wrap(~location)+
  labs(title="age 5")+
  theme_classic(base_size=13)

# length at age vs locations and temp
ggplot(length_age7_age2, aes(x = avg_year_temp , y = total_length)) +
  geom_point()+
  geom_smooth(method = "lm")+ 
  facet_wrap(~location)+
  labs(title="age 2")+
  theme_classic(base_size=13)

# temp vs locations and year
ggplot(length_age7_age2, aes(x = year , y = avg_year_temp)) +
  geom_point()+
  geom_smooth(method = "lm")+ 
  facet_wrap(~location)+
  labs(title="avg year temp")+
  theme_classic(base_size=13)

table(length_age7_age2$year, length_age7_age2$location)

# length at age vs locations and year, selected time series
length_age7_age2_TS<-subset(length_age7_age2, location %in% c("Asköfjärden","Askrikefjärden","Finbo, Åland",
                                                              "Forsmark","Gaviksfjärden","Holmön","Kinnbäcksfjärden","Kumlinge, Åland","Kvädöfjärden",
                                                              "Lagnö","Långvindsfjärden","Norrbyn","Råneå","Simpevarp",
                                                              "Torhamn, Karlskrona Ö skärgård"))
ggplot(subset(length_age7_age2, location %in% c("Asköfjärden","Askrikefjärden","Finbo, Åland",
                                                "Forsmark","Gaviksfjärden","Holmön","Kinnbäcksfjärden","Kumlinge, Åland","Kvädöfjärden",
                                                "Lagnö","Långvindsfjärden","Norrbyn","Råneå","Simpevarp",
                                                "Torhamn, Karlskrona Ö skärgård") &
                year %in% c(2002:2022)), aes(x = year , y = total_length)) +
  geom_point()+
  geom_smooth(method = "gam")+ 
  facet_wrap(~location)+
  labs(title="age 2")+
  theme_classic(base_size=13)

# length at age vs locations and temp, selected time series
ggplot(subset(length_age7_age2, location %in% c("Asköfjärden","Askrikefjärden","Finbo, Åland",
                                                "Forsmark","Gaviksfjärden","Holmön","Kinnbäcksfjärden","Kumlinge, Åland","Kvädöfjärden",
                                                "Lagnö","Långvindsfjärden","Norrbyn","Råneå","Simpevarp",
                                                "Torhamn, Karlskrona Ö skärgård") &
                year %in% c(2002:2022)), aes(x = avg_year_temp , y = total_length)) +
  geom_point()+
  geom_smooth(method = "gam")+ 
  facet_wrap(~location)+
  labs(title="age 2")+
  theme_classic(base_size=13)

# how to use age-lenth info to assign age to the gillnets data? We won't!

# check L-A in Askrikefjärden, split by year:
ggplot(subset(length_age7, location %in% "Askrikefjärden"), aes(x = age , y = total_length)) +
  geom_point()+
  #facet_wrap(~year)+
  geom_smooth(method = "gam")+ 
  labs(title="Askrikefjärden ")+
  theme_classic(base_size=13)

length_age7_Askrikefjärden<-length_age7 %>% 
  filter(location == "Askrikefjärden")
avg<-tapply(length_age7_Askrikefjärden$total_length,list(length_age7_Askrikefjärden$year,length_age7_Askrikefjärden$age),mean)
sdpl<-tapply(length_age7_Askrikefjärden$total_length,list(length_age7_Askrikefjärden$year,length_age7_Askrikefjärden$age),sd)
l<-tapply(length_age7_Askrikefjärden$total_length,list(length_age7_Askrikefjärden$year,length_age7_Askrikefjärden$age),length)
ci<-sdpl/sqrt(l)
barplot2(avg, beside=T,legend=T,plot.ci=T,ci.l=avg-ci,ci.u=avg+ci, ci.lwd=1,cex.axis=1.5,main = "total_length Askrikefjärden") 

# check another site, with lower replication:
unique(length_age7_age2to4$location)
table(length_age7_age2to4$location)

length_age7_age2to4_Vinö<-length_age7_age2to4 %>% 
  filter(location == "Vinö")
avg<-tapply(length_age7_age2to4_Vinö$total_length,list(length_age7_age2to4_Vinö$age,length_age7_age2to4_Vinö$year),mean)
sdpl<-tapply(length_age7_age2to4_Vinö$total_length,list(length_age7_age2to4_Vinö$age,length_age7_age2to4_Vinö$year),sd)
l<-tapply(length_age7_age2to4_Vinö$total_length,list(length_age7_age2to4_Vinö$age,length_age7_age2to4_Vinö$year),length)
ci<-sdpl/sqrt(l)
barplot2(avg, beside=T,legend=T,plot.ci=T,ci.l=avg-ci,ci.u=avg+ci, ci.lwd=1,cex.axis=1.5,main = "total_length in Vinö") 

length_age7_age2to4_Aspöja<-length_age7_age2to4 %>% 
  filter(location == "Aspöja")
avg<-tapply(length_age7_age2to4_Aspöja$total_length,list(length_age7_age2to4_Aspöja$age,length_age7_age2to4_Aspöja$year),mean)
sdpl<-tapply(length_age7_age2to4_Aspöja$total_length,list(length_age7_age2to4_Aspöja$age,length_age7_age2to4_Aspöja$year),sd)
l<-tapply(length_age7_age2to4_Aspöja$total_length,list(length_age7_age2to4_Aspöja$age,length_age7_age2to4_Aspöja$year),length)
ci<-sdpl/sqrt(l)
barplot2(avg, beside=T,legend=T,plot.ci=T,ci.l=avg-ci,ci.u=avg+ci, ci.lwd=1,cex.axis=1.5,main = "total_length in Aspöja") 

# check differences between sites, pooling all years

avg<-tapply(length_age10_age2to4$total_length,list(length_age10_age2to4$lat,length_age10_age2to4$age),mean)
sdpl<-tapply(length_age10_age2to4$total_length,list(length_age10_age2to4$lat,length_age10_age2to4$age),sd)
l<-tapply(length_age10_age2to4$total_length,list(length_age10_age2to4$lat,length_age10_age2to4$age),length)
ci<-sdpl/sqrt(l)
barplot2(avg, beside=T,legend=T,plot.ci=T,ci.l=avg-ci,ci.u=avg+ci, ci.lwd=1,cex.axis=1.5,main = "total_length") 


#####
# statistical analysis - age 2
#####
summary(length_age12_age2)

# covariates: 
# date of catch (day_of_month) to account for the extra growth since age determination. maybe transform to ordinal number. 
# Temp variables: now I have only avg_year_temp, calculate and import others.
# stsp densities* dist from offshore: BIASmean * distance
# Conspecific densities: as total (totCPUE_Abborre) or split by size classes (pooled somehow): CPUE_Abborre_25andabove,CPUE_Abborre_less25  
# clupeids, gobies, cyprinids, competitors, all_preys, totCPUE_Mört
# year, if not collinear
# n_fish if I considered avg by sublocation. or set a threshold for a minimum number of fish measured per replicate
# random: year within sub.location. also sublocation in location. Gear, even though don't think is useful. 

# consider lags and cumulative estimates for abbo,totCPUE_Mört, clupeids, cyprinids, all_preys, competitors
# lag: totCPUE_Abborre_1YearBefore, totCPUE_Abborre_2YearBefore...MAYBE SKIP
# avg: totCPUE_Abborre_avg_since_1YearBefore, totCPUE_Abborre_avg_since_2YearBefore...
# sum: totCPUE_Abborre_sum_since_1YearBefore, totCPUE_Abborre_sum_since_2YearBefore...
# same for temp: TO DO
# same for stsp: BIASmean_avg_since_1YearBefore, BIASmean_avg_since_2YearBefore..BIASmean_sum_since_1YearBefore, BIASmean_sum_since_2YearBefore
# same for size classes, but pooled: CPUE_Abborre_25andabove_avg_since_1YearBefore...CPUE_Abborre_25andabove_sum_since_1YearBefore...

### example of beyond optimal model (temp variables missing for now):
# linear models:
M1<-lm(total_length~avg_year_temp+day_of_month +
         BIASmean + distance + # BIASmean_avg_since_1YearBefore * distance + BIASmean_avg_since_2YearBefore +
         # BIASmean_sum_since_1YearBefore * distance + BIASmean_sum_since_2YearBefore
         totCPUE_Abborre + # totCPUE_Abborre_avg_since_1YearBefore + totCPUE_Abborre_avg_since_2YearBefore +
         # totCPUE_Abborre_sum_since_1YearBefore + totCPUE_Abborre_sum_since_2YearBefore +
         CPUE_Abborre_25andabove + # CPUE_Abborre_25andabove_avg_since_1YearBefore + CPUE_Abborre_25andabove_avg_since_2YearBefore +
         # CPUE_Abborre_25andabove_sum_since_1YearBefore + CPUE_Abborre_25andabove_sum_since_2YearBefore +
         CPUE_Abborre_less25 + # CPUE_Abborre_less25_avg_since_1YearBefore + CPUE_Abborre_less25_avg_since_2YearBefore +
         # CPUE_Abborre_less25_sum_since_1YearBefore + CPUE_Abborre_less25_sum_since_2YearBefore +
         competitors + # competitors_avg_since_1YearBefore + competitors_avg_since_2YearBefore +
         # competitors_sum_since_1YearBefore + competitors_sum_since_2YearBefore +
         totCPUE_Mört  +# totCPUE_Mört_avg_since_1YearBefore + totCPUE_Mört_avg_since_2YearBefore +
         # totCPUE_Mört_sum_since_1YearBefore + totCPUE_Mört_sum_since_2YearBefore +
         cyprinids + # cyprinids_avg_since_1YearBefore + cyprinids_avg_since_2YearBefore +
         # cyprinids_sum_since_1YearBefore + cyprinids_sum_since_2YearBefore +
         clupeids + # clupeids_avg_since_1YearBefore + clupeids_avg_since_2YearBefore +
         # clupeids_sum_since_1YearBefore + clupeids_sum_since_2YearBefore +
         gobies + # gobies_avg_since_1YearBefore + gobies_avg_since_2YearBefore +
         # gobies_sum_since_1YearBefore + gobies_sum_since_2YearBefore +
         all_prey + # all_prey_avg_since_1YearBefore + all_prey_avg_since_2YearBefore +
         # all_prey_sum_since_1YearBefore + all_prey_sum_since_2YearBefore +
         year,
       # random=~1|sub.location, #weights=varFixed(~ avg_year_temp), method = "ML", 
       na.action = "na.fail", # na.action = na.pass, na.action = na.omit, na.action = "na.exclude",
       data=clean_data)


# OBS: as a second step, consider effects of temp (possibly different variables) on predictors, maybe SEM

# OBS: since I have multiple values per location and year, I can't model a temporal correlation structure
# more complex than a symmetrical one unless I pool the values, i.e. take the mean length per sublocation and 
# year. I can try and compare both approach, i.e. (1) all values retained with a simple corr str, and (2) the 
# means with more complex corr str. try also in gls and in gamm: correlation = corGaus(form =~ sub.location|Year,nugget=TRUE)
# together with a spatial random factor location/sublocation

# OBS: consider gamm, see clupeids R scripts

# try with or without Råneå 2008

# using the MuMIn package:
library(MuMIn)

# the function na.action = "na.fail"  prevents fitting models to different datasets due to NA

# I think I should use here ML since I am doing model selection for the fixed part. But then I get also the coefficients, for
# which I would rather use REML. After researching on the topic I found: "using likelihood-based methods (including AIC) to 
# compare two models with different fixed effects that are fitted by REML will generally lead to nonsense. In Faraway (2006, 
# Extending the linear model with R (p. 156): The reason is that REML estimates the random effects by considering linear 
# combinations of the data that remove the fixed effects. If these fixed effects are changed, the likelihoods of the two models
# will not be directly comparable"

# AICc should be used instead AIC when sample size is small in comparison to the number of estimated parameters (Burnham & 
# Anderson 2002 recommend its use when n/K < 40. (Burnham, K. P. and Anderson, D. R. 2002 Model selection and multimodel 
# inference: a practical information-theoretic approach. 2nd ed. New York, Springer-Verlag)
# By default, AICc is used to rank models and obtain model weights
# for more info: https://cran.r-project.org/web/packages/MuMIn/MuMIn.pdf


##### approach 1 all values retained with a simple corr str ####

# collinearity: correlation matrix:
df <- data.frame(length_age12_age2$avg_year_temp, length_age12_age2$avg_year_temp_1YearBefore, length_age12_age2$avg_year_temp_2YearBefore,
                 length_age12_age2$totCPUE_Abborre, length_age12_age2$competitors,
                 length_age12_age2$totCPUE_Mört,length_age12_age2$totCPUE_Löja +length_age12_age2$totCPUE_Storspigg,
                 length_age12_age2$clupeids,length_age12_age2$cyprinids,length_age12_age2$gobies,
                 length_age12_age2$all_prey)
cor(df) 
# plot pariwise scatterplots of covariates:
pairs(df)

# with lagged variables
df_lag <- data.frame(length_age12_age2$avg_year_temp_1YearBefore, length_age12_age2$avg_year_temp_2YearBefore,
                 length_age12_age2$totCPUE_Abborre_1YearBefore, length_age12_age2$competitors_1YearBefore,
                 length_age12_age2$totCPUE_Mört_1YearBefore,length_age12_age2$totCPUE_Löja_1YearBefore +length_age12_age2$totCPUE_Storspigg_1YearBefore,
                 length_age12_age2$clupeids_1YearBefore,length_age12_age2$cyprinids_1YearBefore,length_age12_age2$gobies_1YearBefore,
                 length_age12_age2$all_prey_1YearBefore)
# plot pariwise scatterplots of covariates:
pairs(df_lag)

# distributional properties
hist(length_age12_age2$total_length)
hist(length_age12_age2$gobies) # consider log transf
hist(length_age12_age2$totCPUE_Löja) # consider log transf
hist(length_age12_age2$competitors) # consider log transf
hist(length_age12_age2$all_prey)


# check collinearity with vif
M0<- lm(total_length ~ avg_year_temp + # avg_year_temp_1YearBefore + avg_year_temp_2YearBefore +  # temp
          totCPUE_Abborre + competitors + #  conspecifics, competitors
          #totCPUE_Mört + totCPUE_Löja +    # food single spp
          #clupeids + cyprinids + gobies +  # food pooled spp
          all_prey +                       # food total
          #totCPUE_Abborre_1YearBefore + competitors_1YearBefore + 
          #totCPUE_Mört_1YearBefore + totCPUE_Löja_1YearBefore + totCPUE_Storspigg +
          #clupeids_1YearBefore + cyprinids_1YearBefore + gobies_1YearBefore + 
          #all_prey_1YearBefore +
        field_temp + # account for different catchability of gillnets with temp (if not collinear, otherwise test on residuals)
          day_of_month, # account for extra growth in august until catch
        data = length_age12_age2)
vif(M0)

# beyond optimal model: M0

# test for temporal corr str: 
M0<-gls(total_length ~ avg_year_temp + # avg_year_temp_1YearBefore + avg_year_temp_2YearBefore +  # temp
          totCPUE_Abborre + competitors + #  conspecifics, competitors
          #totCPUE_Mört + totCPUE_Löja +    # food single spp
          #clupeids + cyprinids + gobies +  # food pooled spp
          all_prey +                       # food total
          #totCPUE_Abborre_1YearBefore + competitors_1YearBefore + 
          #totCPUE_Mört_1YearBefore + totCPUE_Löja_1YearBefore + totCPUE_Storspigg +
          #clupeids_1YearBefore + cyprinids_1YearBefore + gobies_1YearBefore + 
          #all_prey_1YearBefore +
          field_temp + # account for different catchability of gillnets with temp (if not collinear, otherwise test on residuals)
          day_of_month, # account for extra growth in august until catch
        method="REML",na.action=na.omit, data=length_age12_age2)

M1<-lme(total_length~avg_year_temp+totCPUE_Abborre + competitors + all_prey + field_temp + day_of_month,
        random=~1|location,method="REML",na.action=na.omit, data=length_age12_age2)
M2<-lme(total_length~avg_year_temp+totCPUE_Abborre + competitors + all_prey + field_temp + day_of_month,
        random=~1|location,correlation=corCompSymm(form=~year),method="REML",na.action=na.omit, data=length_age12_age2)
M3<-gls(total_length~avg_year_temp+totCPUE_Abborre + competitors + all_prey + field_temp + day_of_month,
        correlation = corGaus(form =~ location|year,nugget=TRUE),method="REML",na.action=na.omit, data=length_age12_age2)
AIC(M0,M1,M2)
# best is M1

# check variance str:
M1<-lme(total_length~avg_year_temp+totCPUE_Abborre + competitors + all_prey + field_temp + day_of_month,
        random=~1|location,method="REML",na.action=na.omit, data=length_age12_age2)
M3<-lme(total_length~avg_year_temp+totCPUE_Abborre + competitors + all_prey + field_temp + day_of_month,
        weights=varFixed(~ avg_year_temp),
        random=~1|location,method="REML",na.action=na.omit, data=length_age12_age2)
M4<-lme(total_length~avg_year_temp+totCPUE_Abborre + competitors + all_prey + field_temp + day_of_month,
        weights=varFixed(~ totCPUE_Abborre),
        random=~1|location,method="REML",na.action=na.omit, data=length_age12_age2)
#M5<-lme(total_length~avg_year_temp+totCPUE_Abborre + competitors + all_prey + field_temp + day_of_month,
#        weights=varFixed(~ competitors),
#        random=~1|location,method="REML",na.action=na.omit, data=length_age12_age2)
M6<-lme(total_length~avg_year_temp+totCPUE_Abborre + competitors + all_prey + field_temp + day_of_month,
        weights=varFixed(~ all_prey),
        random=~1|location,method="REML",na.action=na.omit, data=length_age12_age2)
M7<-lme(total_length~avg_year_temp+totCPUE_Abborre + competitors + all_prey + field_temp + day_of_month,
        weights=varFixed(~ field_temp),
        random=~1|location,method="REML",na.action=na.omit, data=length_age12_age2)
M8<-lme(total_length~avg_year_temp+totCPUE_Abborre + competitors + all_prey + field_temp + day_of_month,
         weights=varFixed(~ year),
         random=~1|location,method="REML",na.action=na.omit, data=length_age12_age2)
AIC(M1,M3,M4,M6,M7,M8)

# variance str that are not working currently:
#####
M8b<-lme(total_length~avg_year_temp+totCPUE_Abborre + competitors + all_prey + field_temp + catch_date,
        weights=varPower(~ avg_year_temp),
        random=~1|location,method="REML",na.action=na.omit, data=length_age12_age2)
M9<-lme(total_length~avg_year_temp+totCPUE_Abborre + competitors + all_prey + field_temp + catch_date,
        weights=varPower(~ totCPUE_Abborre),
        random=~1|location,method="REML",na.action=na.omit, data=length_age12_age2)
M10<-lme(total_length~avg_year_temp+totCPUE_Abborre + competitors + all_prey + field_temp + catch_date,
        weights=varPower(~ competitors),
        random=~1|location,method="REML",na.action=na.omit, data=length_age12_age2)
M11<-lme(total_length~avg_year_temp+totCPUE_Abborre + competitors + all_prey + field_temp + catch_date,
        weights=varPower(~ all_prey),
        random=~1|location,method="REML",na.action=na.omit, data=length_age12_age2)
M12<-lme(total_length~avg_year_temp+totCPUE_Abborre + competitors + all_prey + field_temp + catch_date,
        weights=varPower(~ field_temp),
        random=~1|location,method="REML",na.action=na.omit, data=length_age12_age2)

M13<-lme(total_length~avg_year_temp+totCPUE_Abborre + competitors + all_prey + field_temp + catch_date,
        weights=varConstPower(~ avg_year_temp),
        random=~1|location,method="REML",na.action=na.omit, data=length_age12_age2)
M14<-lme(total_length~avg_year_temp+totCPUE_Abborre + competitors + all_prey + field_temp + catch_date,
        weights=varConstPower(~ totCPUE_Abborre),
        random=~1|location,method="REML",na.action=na.omit, data=length_age12_age2)
M15<-lme(total_length~avg_year_temp+totCPUE_Abborre + competitors + all_prey + field_temp + catch_date,
         weights=varConstPower(~ competitors),
         random=~1|location,method="REML",na.action=na.omit, data=length_age12_age2)
M16<-lme(total_length~avg_year_temp+totCPUE_Abborre + competitors + all_prey + field_temp + catch_date,
         weights=varConstPower(~ all_prey),
         random=~1|location,method="REML",na.action=na.omit, data=length_age12_age2)
M17<-lme(total_length~avg_year_temp+totCPUE_Abborre + competitors + all_prey + field_temp + catch_date,
         weights=varConstPower(~ field_temp),
         random=~1|location,method="REML",na.action=na.omit, data=length_age12_age2)

M18<-lme(total_length~avg_year_temp+totCPUE_Abborre + competitors + all_prey + field_temp + catch_date,
         weights=varIdent(form =~ 1|location),
         random=~1|location,method="REML",na.action=na.omit, data=length_age12_age2)

M20<-lme(total_length~avg_year_temp+totCPUE_Abborre + competitors + all_prey + field_temp + catch_date,
        weights=varPower(~ year),
        random=~1|location,method="REML",na.action=na.omit, data=length_age12_age2)
M21<-lme(total_length~avg_year_temp+totCPUE_Abborre + competitors + all_prey + field_temp + catch_date,
        weights=varConstPower(~ year),
        random=~1|location,method="REML",na.action=na.omit, data=length_age12_age2)
#####
# final preliminary
M3<-lme(total_length~avg_year_temp+totCPUE_Abborre + competitors + all_prey  + day_of_month,
        random=~1|location,weights=varFixed(~ avg_year_temp), 
        method="REML",na.action=na.omit, data=length_age12_age2)

anova.lme(M3, type = "marginal", adjustSigma = F) 
rsquared(M3)
summary(M3)
plot(M3)

# I can't run the usual script for figure, fix it. It is because of the format of catch date. transform into ordinal. Now ok

library(ggeffects)
predict_response(M3, terms = "avg_year_temp")

pred<-ggpredict(M3)
pred <- ggpredict(M3, "totCPUE_Abborre")
pred <- ggemmeans(M3, "totCPUE_Abborre")
pred <- ggeffect(M3, "totCPUE_Abborre")
plot(pred)

#####
# comparing variables with lags, one at a time, without var str:
M1<-lme(total_length~avg_year_temp+totCPUE_Abborre + competitors + all_prey + field_temp + day_of_month,
        random=~1|location, method="REML",na.action=na.omit, data=length_age12_age2)
M2<-lme(total_length~avg_year_temp_1YearBefore +totCPUE_Abborre + competitors + all_prey + field_temp + day_of_month,
        random=~1|location, method="REML",na.action=na.omit, data=length_age12_age2)
M3<-lme(total_length~avg_year_temp_2YearBefore +totCPUE_Abborre + competitors + all_prey + field_temp + day_of_month,
        random=~1|location, method="REML",na.action=na.omit, data=length_age12_age2)
anova.lme(M1, type = "marginal", adjustSigma = F) 
anova.lme(M2, type = "marginal", adjustSigma = F) 
anova.lme(M3, type = "marginal", adjustSigma = F) 
rsquared(M1)
rsquared(M2)
rsquared(M3)
# higher marginal R2 with avg year temp 2 year before

M3<-lme(total_length~avg_year_temp_2YearBefore +totCPUE_Abborre + competitors + all_prey + field_temp + day_of_month,
        random=~1|location, method="REML",na.action=na.omit, data=length_age12_age2)
M4<-lme(total_length~avg_year_temp_2YearBefore +totCPUE_Abborre_1YearBefore + competitors + all_prey + field_temp + day_of_month,
        random=~1|location, method="REML",na.action=na.omit, data=length_age12_age2)
anova.lme(M3, type = "marginal", adjustSigma = F) 
anova.lme(M4, type = "marginal", adjustSigma = F) 
rsquared(M3)
rsquared(M4)
summary(M3)
summary(M4)

# ns (positive) coeff for Abbo same year
# signif negative coeff for Abbo 1 year before
# R2 similar

M3<-lme(total_length~avg_year_temp_2YearBefore +totCPUE_Abborre + competitors + all_prey + field_temp + day_of_month,
        random=~1|location, method="REML",na.action=na.omit, data=length_age12_age2)
M5<-lme(total_length~avg_year_temp_2YearBefore +totCPUE_Abborre + competitors_1YearBefore + all_prey + field_temp + day_of_month,
        random=~1|location, method="REML",na.action=na.omit, data=length_age12_age2)
anova.lme(M3, type = "marginal", adjustSigma = F) 
anova.lme(M5, type = "marginal", adjustSigma = F) 
rsquared(M3)
rsquared(M5)
summary(M3)
summary(M5)
# competitors same year and 1 year before have similar (positive and signif) effects

M4<-lme(total_length~avg_year_temp_2YearBefore +totCPUE_Abborre_1YearBefore + competitors + all_prey + field_temp + day_of_month,
        random=~1|location, method="REML",na.action=na.omit, data=length_age12_age2)
M6<-lme(total_length~avg_year_temp_2YearBefore +totCPUE_Abborre_1YearBefore + competitors_1YearBefore + all_prey + field_temp + day_of_month,
        random=~1|location, method="REML",na.action=na.omit, data=length_age12_age2)
rsquared(M4)
rsquared(M6)

M3<-lme(total_length~avg_year_temp_2YearBefore +totCPUE_Abborre + competitors + all_prey + field_temp + day_of_month,
        random=~1|location, method="REML",na.action=na.omit, data=length_age12_age2)
M7<-lme(total_length~avg_year_temp_2YearBefore +totCPUE_Abborre + competitors + all_prey_1YearBefore + field_temp + day_of_month,
        random=~1|location, method="REML",na.action=na.omit, data=length_age12_age2)
rsquared(M3)
rsquared(M7)
anova.lme(M3, type = "marginal", adjustSigma = F) 
anova.lme(M7, type = "marginal", adjustSigma = F) 
summary(M3)
summary(M7)

# all prey same year and 1 year before have similar (positive and signif) effects

#####
# testing conspecific densities from size classes:
summary(length_age12_age2)
#length_age12_age2$CPUEabbo_13_14cm<-length_age12_age2$'13'+length_age12_age2$'14'
#length_age12_age2$CPUEabbo_13_15cm<-length_age12_age2$'15'+length_age12_age2$CPUEabbo_13_14cm
#length_age12_age2$CPUEabbo_13_16cm<-length_age12_age2$'16'+length_age12_age2$CPUEabbo_13_15cm

# I remove totCPUE abbo:
M0<-lm(total_length~avg_year_temp_2YearBefore + competitors + all_prey + field_temp + day_of_month
       + CPUEabbo_13_14cm,
        data=length_age12_age2)
vif(M0)
M3a<-lme(total_length~avg_year_temp_2YearBefore +CPUEabbo_13_16cm + competitors + all_prey  + day_of_month,
        random=~1|location, method="REML",na.action=na.omit, data=length_age12_age2)
rsquared(M3a)
anova.lme(M3a, type = "marginal", adjustSigma = F) 
summary(M3a)

# negative effects of conspecifics of similar size (and same year), for all pooled size classes tested

# NB: I can remove field temp, as it affect the catch ability of gillnets, but not the length of fish

##### using MuMi - FAILED #### 
library(MuMIn)

# The dredge function from the MuMIn package requires consistent handling of missing values to ensure that 
# all sub-models are fitted to the same dataset. So I make a pilot model on a clean dataset with no zeros
# Alternatively, I could run random forest

clean_data <- na.omit(length_age12_age2)

# linear models:
M1<-lm(total_length~avg_year_temp+day_of_month +
          BIASmean + distance + # BIASmean_avg_since_1YearBefore * distance + BIASmean_avg_since_2YearBefore +
          # BIASmean_sum_since_1YearBefore * distance + BIASmean_sum_since_2YearBefore
          totCPUE_Abborre + # totCPUE_Abborre_avg_since_1YearBefore + totCPUE_Abborre_avg_since_2YearBefore +
          # totCPUE_Abborre_sum_since_1YearBefore + totCPUE_Abborre_sum_since_2YearBefore +
          CPUE_Abborre_25andabove + # CPUE_Abborre_25andabove_avg_since_1YearBefore + CPUE_Abborre_25andabove_avg_since_2YearBefore +
          # CPUE_Abborre_25andabove_sum_since_1YearBefore + CPUE_Abborre_25andabove_sum_since_2YearBefore +
          CPUE_Abborre_less25 + # CPUE_Abborre_less25_avg_since_1YearBefore + CPUE_Abborre_less25_avg_since_2YearBefore +
          # CPUE_Abborre_less25_sum_since_1YearBefore + CPUE_Abborre_less25_sum_since_2YearBefore +
          competitors + # competitors_avg_since_1YearBefore + competitors_avg_since_2YearBefore +
          # competitors_sum_since_1YearBefore + competitors_sum_since_2YearBefore +
          totCPUE_Mört  +# totCPUE_Mört_avg_since_1YearBefore + totCPUE_Mört_avg_since_2YearBefore +
          # totCPUE_Mört_sum_since_1YearBefore + totCPUE_Mört_sum_since_2YearBefore +
          cyprinids + # cyprinids_avg_since_1YearBefore + cyprinids_avg_since_2YearBefore +
          # cyprinids_sum_since_1YearBefore + cyprinids_sum_since_2YearBefore +
          clupeids + # clupeids_avg_since_1YearBefore + clupeids_avg_since_2YearBefore +
          # clupeids_sum_since_1YearBefore + clupeids_sum_since_2YearBefore +
          gobies + # gobies_avg_since_1YearBefore + gobies_avg_since_2YearBefore +
          # gobies_sum_since_1YearBefore + gobies_sum_since_2YearBefore +
          all_prey + # all_prey_avg_since_1YearBefore + all_prey_avg_since_2YearBefore +
          # all_prey_sum_since_1YearBefore + all_prey_sum_since_2YearBefore +
          year,
        # random=~1|sub.location, #weights=varFixed(~ avg_year_temp), method = "ML", 
        na.action = "na.fail", # na.action = na.pass, na.action = na.omit, na.action = "na.exclude",
        data=clean_data)

# to get all possible models:
dM1<-dredge(M1,rank = "AICc", extra = c("R^2"))
# to keep only models containing HERR_above18_B_km2_4root+herrbelow18_sprat_4root
#ddM1<-dredge(M1,rank = "AICc", extra = c("R^2","vif"), fixed = c("HERR_above18_B_km2_4root","herrbelow18_sprat_4root"))
print(dM1)
coefTable(dM1)
# export to excel

#failed

##### gamm ####
library(mgcv)

# list of all possible predictors (temp variables missing now)
M1<-lm(total_length~avg_year_temp+day_of_month +
         BIASmean + distance + # BIASmean_avg_since_1YearBefore * distance + BIASmean_avg_since_2YearBefore +
         # BIASmean_sum_since_1YearBefore * distance + BIASmean_sum_since_2YearBefore
         totCPUE_Abborre + # totCPUE_Abborre_avg_since_1YearBefore + totCPUE_Abborre_avg_since_2YearBefore +
         # totCPUE_Abborre_sum_since_1YearBefore + totCPUE_Abborre_sum_since_2YearBefore +
         CPUE_Abborre_25andabove + # CPUE_Abborre_25andabove_avg_since_1YearBefore + CPUE_Abborre_25andabove_avg_since_2YearBefore +
         # CPUE_Abborre_25andabove_sum_since_1YearBefore + CPUE_Abborre_25andabove_sum_since_2YearBefore +
         CPUE_Abborre_less25 + # CPUE_Abborre_less25_avg_since_1YearBefore + CPUE_Abborre_less25_avg_since_2YearBefore +
         # CPUE_Abborre_less25_sum_since_1YearBefore + CPUE_Abborre_less25_sum_since_2YearBefore +
         competitors + # competitors_avg_since_1YearBefore + competitors_avg_since_2YearBefore +
         # competitors_sum_since_1YearBefore + competitors_sum_since_2YearBefore +
         totCPUE_Mört  +# totCPUE_Mört_avg_since_1YearBefore + totCPUE_Mört_avg_since_2YearBefore +
         # totCPUE_Mört_sum_since_1YearBefore + totCPUE_Mört_sum_since_2YearBefore +
         cyprinids + # cyprinids_avg_since_1YearBefore + cyprinids_avg_since_2YearBefore +
         # cyprinids_sum_since_1YearBefore + cyprinids_sum_since_2YearBefore +
         clupeids + # clupeids_avg_since_1YearBefore + clupeids_avg_since_2YearBefore +
         # clupeids_sum_since_1YearBefore + clupeids_sum_since_2YearBefore +
         gobies + # gobies_avg_since_1YearBefore + gobies_avg_since_2YearBefore +
         # gobies_sum_since_1YearBefore + gobies_sum_since_2YearBefore +
         all_prey + # all_prey_avg_since_1YearBefore + all_prey_avg_since_2YearBefore +
         # all_prey_sum_since_1YearBefore + all_prey_sum_since_2YearBefore +
         year,
       # random=~1|sub.location, #weights=varFixed(~ avg_year_temp), method = "ML", 
       na.action = na.omit, #na.action = "na.fail", # na.action = na.pass, na.action = "na.exclude",
       data=length_age12_age2)
plot(length_age12_age2$cyprinids, length_age12_age2$gobies) # all prey  and gobies together gives alias coeff
vif(M1)

# with avg of predictors over the life span of fish:
# check collinearity: stsp and year don't get along well
M1<-lm(total_length~avg_year_temp+day_of_month +
         BIASmean_avg_since_2YearBefore + distance +
         #totCPUE_Abborre_avg_since_2YearBefore +
         CPUE_Abborre_25andabove_avg_since_2YearBefore +
         CPUE_Abborre_less25_avg_since_2YearBefore +
         competitors_avg_since_2YearBefore + 
         #totCPUE_Mört_avg_since_2YearBefore +
         cyprinids_avg_since_2YearBefore +
         clupeids_avg_since_2YearBefore +
         gobies_avg_since_2YearBefore,
         #all_prey_avg_since_2YearBefore,
         #year,
       # random=~1|sub.location, #weights=varFixed(~ avg_year_temp), method = "ML", 
       na.action = na.omit, #na.action = "na.fail", # na.action = na.pass, na.action = "na.exclude",
       data=length_age12_age2)
vif(M1)
# all prey  and gobies together gives alias coeff. I keep the prey separated for now
plot(length_age12_age2$cyprinids_avg_since_2YearBefore, length_age12_age2$gobies_avg_since_2YearBefore)
plot(length_age12_age2$year, length_age12_age2$BIASmean_avg_since_2YearBefore)

# beyond optimal model
M1<-lm(total_length~avg_year_temp+day_of_month +
         BIASmean_avg_since_2YearBefore * distance +
         #totCPUE_Abborre_avg_since_2YearBefore +
         CPUE_Abborre_25andabove_avg_since_2YearBefore +
         CPUE_Abborre_less25_avg_since_2YearBefore +
         competitors_avg_since_2YearBefore + 
         #totCPUE_Mört_avg_since_2YearBefore +
         cyprinids_avg_since_2YearBefore +
         clupeids_avg_since_2YearBefore +
         gobies_avg_since_2YearBefore,
       #all_prey_avg_since_2YearBefore,
       #year,
       # random=~1|sub.location, #weights=varFixed(~ avg_year_temp), method = "ML", 
       na.action = na.omit, #na.action = "na.fail", # na.action = na.pass, na.action = "na.exclude",
       data=length_age12_age2)
summary(M1)

# GAM
# using non linear models (with no temporal or spatial correl). leave temp out for now - IT TAKES FOREVER, REDUCE!
M1<-gam(total_length ~ te(BIASmean_avg_since_2YearBefore,distance) +
          s(CPUE_Abborre_25andabove_avg_since_2YearBefore,fx = FALSE, k = -1, bs = "cr") +
          s(CPUE_Abborre_less25_avg_since_2YearBefore,fx = FALSE, k = -1, bs = "cr") +
          s(competitors_avg_since_2YearBefore,fx = FALSE, k = -1, bs = "cr") +
          s(cyprinids_avg_since_2YearBefore,fx = FALSE, k = -1, bs = "cr") +
          s(clupeids_avg_since_2YearBefore,fx = FALSE, k = -1, bs = "cr") +
          s(gobies_avg_since_2YearBefore,fx = FALSE, k = -1, bs = "cr"),
          method = "REML",data=length_age12_age2)
# REDUCED/modify smooth:
M1<-gam(total_length ~ s(BIASmean_avg_since_2YearBefore,distance) +
          s(CPUE_Abborre_less25_avg_since_2YearBefore,fx = FALSE, k = -1, bs = "cr") +
          s(all_prey_avg_since_2YearBefore,fx = FALSE, k = -1, bs = "cr"),
        method = "REML",data=length_age12_age2)
# with linear interaction term: and gear
M1<-gam(total_length ~ BIASmean_avg_since_2YearBefore*distance + factor(gear_code)+day_of_month +
          s(CPUE_Abborre_less25_avg_since_2YearBefore,fx = FALSE, k = -1, bs = "cr") +
          s(all_prey_avg_since_2YearBefore,fx = FALSE, k = -1, bs = "cr"),
        method = "REML",data=length_age12_age2)

summary(M1)
anova(M1) # useful when I have a factor, gives a overall F test
# The fx and k means that the amount of smoothing is not fixed to a predeternmined value;hence, cross-validation is used to estimate the optimal amount of smoothing. 
# bs is for cubic regression spline to be used. try either "cr" or "cs".
# if convergence problems: The option "control = lmc," can be used to ensure convergence
# One option is to increase the number of iterations in the routine or reduce the convergence criteria, see the help file of gamm
# Other options are to fix the degrees of freedom (and not use cross-validation) 

# plots
plot(M1)
plot.gam(M1,  shade=TRUE, residuals=TRUE, rug=T,pers=F, all.terms=T,shade.col = 2,by.resids=T,  scheme=3) 
plot.gam(M1,  shade=TRUE, residuals=F, rug=T,pers=F, all.terms=T,shade.col = 2, scheme=2)
plot.gam(M1, select=2, shade=TRUE, residuals=F, rug=T,pers=F, all.terms=F,shade.col=2, scheme=0, 
         seWithMean=T, pages=0) # change scheme and shade.col for different colors
vis.gam(M1, theta = 120, color = "heat")
vis.gam(M1, view=c("BIASmean_avg_since_2YearBefore","distance"), plot.type="contour", color="cm", n.grid=60) # color="bw", for no color


# try more graphic options here:
#https://cran.r-project.org/web/packages/tidymv/vignettes/predict-gam.html
# https://cran.r-project.org/web/packages/mgcViz/vignettes/mgcviz.html
#http://zevross.com/blog/2014/09/15/recreate-the-gam-partial-regression-smooth-plots-from-r-package-mgcv-with-a-little-style/
# for more options see: https://www.rdocumentation.org/packages/mgcv/versions/1.8-40/topics/plot.gam

# diagnostic:
gam.check (M1)
E <- resid(M1, type = "deviance")
Fit <- fitted(M1)
hist(E)
plot(x = Fit,y = E,xlab = "Fitted values", ylab = "Residuals",main = "Residuals versus fitted values") 
# or:
plot(M1, resid(., type = "n") ~ fitted(.),abline = 0, col = 1)

# with temp correlat: if not working -> try to change smoothers type
# temporal correlation nested within locatiion or sublocation doen't make sense, as I am not measuring the same fish in consecutive year
# rather, I will use location/sublocation as random, as well as year (which may not be significant once I get temperature variable)
# and try also corr based on lat and long
lmc <- lmeControl(niterEM = 5000,msMaxIter = 1000)
f <- formula(total_length ~ BIASmean_avg_since_2YearBefore*distance + factor(gear_code)+day_of_month +
               s(CPUE_Abborre_less25_avg_since_2YearBefore,fx = FALSE, k = -1, bs = "cr") +
               s(all_prey_avg_since_2YearBefore,fx = FALSE, k = -1, bs = "cr"))
M1<-gamm(f,control = lmc, method = "REML",data=length_age12_age2)
M2<-gamm(f,random = list(year =~ 1),control = lmc, method = "REML",data=length_age12_age2)
M3<-gamm(f,random = list(sub.location =~ 1),control = lmc, method = "REML",data=length_age12_age2)
M4<-gamm(f,random = list(location =~ 1),control = lmc, method = "REML",data=length_age12_age2)
M5<-gamm(f,correlation = corGaus(form =~ lat,nugget=TRUE),control = lmc, method = "REML",data=length_age12_age2)
#M6<-gamm(f,correlation = corGaus(form =~ lat + long,nugget=TRUE),control = lmc, method = "REML",data=length_age12_age2)
#M7<-gamm(f, correlation = corGaus(form =~ lat + long,nugget=TRUE),random = list(year =~ 1),
#         control = lmc, method = "REML",data=length_age12_age2)
AIC(M1,M2,M3,M4) 
# M3 best!

# add variance str (weights = varFixed(~ Year), weights = varIdent(form =~ 1|region)), possibly with control=lmc. Possibly change type of smoother
M3<-gamm(f,random = list(sub.location =~ 1),control = lmc, method = "REML",data=length_age12_age2)
M4<-gamm(f,random = list(sub.location =~ 1),weights = varFixed(~ year),
         control = lmc, method = "REML",data=length_age12_age2)
M5<-gamm(f,random = list(sub.location =~ 1),weights = varFixed(~ BIASmean_avg_since_2YearBefore),
         control = lmc, method = "REML",data=length_age12_age2)
M6<-gamm(f,random = list(sub.location =~ 1),weights = varFixed(~ distance),
         control = lmc, method = "REML",data=length_age12_age2)
M7<-gamm(f,random = list(sub.location =~ 1),weights = varFixed(~ day_of_month),
         control = lmc, method = "REML",data=length_age12_age2)
M8<-gamm(f,random = list(sub.location =~ 1),weights = varFixed(~ CPUE_Abborre_less25_avg_since_2YearBefore),
         control = lmc, method = "REML",data=length_age12_age2)
M9<-gamm(f,random = list(sub.location =~ 1),weights = varFixed(~ all_prey_avg_since_2YearBefore),
         control = lmc, method = "REML",data=length_age12_age2)
M10<-gamm(f,random = list(sub.location =~ 1),weights = varIdent(form =~ 1|sub.location),
         control = lmc, method = "REML",data=length_age12_age2)
M11<-gamm(f,random = list(sub.location =~ 1),weights = varIdent(form =~ 1|location),
          control = lmc, method = "REML",data=length_age12_age2)
M12<-gamm(f,random = list(sub.location =~ 1),weights = varIdent(form =~ 1|gear_code),
          control = lmc, method = "REML",data=length_age12_age2)
AIC(M3,M4,M5,M7,M8,M9,M10,M11,M12)
# best: M10 and 11
f <- formula(total_length ~ BIASmean_avg_since_2YearBefore*distance +gear_code + day_of_month +
               s(CPUE_Abborre_less25_avg_since_2YearBefore,fx = FALSE, k = -1, bs = "cr") +
               s(all_prey_avg_since_2YearBefore,fx = FALSE, k = -1, bs = "cr"))
M10<-gamm(f,random = list(sub.location =~ 1),weights = varIdent(form =~ 1|sub.location),
          control = lmc, method = "REML",data=length_age12_age2)
summary(M10$gam) # very low R2
anova(M10$gam)
plot(M10$gam)
plot(M10$lme)
summary(M10$lme)
plot(M10$lme, resid(., type = "n") ~ fitted(.),abline = 0, col = 1)
plot(M10$lme, resid(., type = "n") ~ CPUE_Abborre_less25_avg_since_2YearBefore,abline = 0, col = 1)

# plot linear term:
library(ggeffects)
pred <- ggpredict(M10, c("BIASmean_avg_since_2YearBefore", "distance"))
plot(pred)

# check with the method of cross validation if smoother gives only one degree of freedom. effect is linear if edf ~1
# amount of smoothing: look at edf (effective degrees of freedom). A high value (8-10 or higher) means that the curve is highly non-linear, 
# whereas a smoother with 1 degree of freedom is a straight line
# if I remove all smoothers, compare with ML: meglio gamm
M11<-gamm(total_length ~ BIASmean_avg_since_2YearBefore*distance +gear_code + day_of_month +
            s(CPUE_Abborre_less25_avg_since_2YearBefore,fx = FALSE, k = -1, bs = "cr") +
            s(all_prey_avg_since_2YearBefore,fx = FALSE, k = -1, bs = "cr"),
          random = list(sub.location =~ 1),weights = varIdent(form =~ 1|sub.location),
          control = lmc, na.action = na.omit,method = "ML",data=length_age12_age2)
M12<-lme(total_length ~ BIASmean_avg_since_2YearBefore*distance +gear_code + day_of_month +
           CPUE_Abborre_less25_avg_since_2YearBefore + all_prey_avg_since_2YearBefore, 
         random = list(sub.location =~ 1),weights = varIdent(form =~ 1|sub.location),
         control = lmc,na.action = na.omit, method = "ML",data=length_age12_age2)
AIC(M11$lme, M12)

# to fix heteroschedasticity, try with different error distribution: family= "Gamma","quasipoisson","tw", "nb", scat,gaulss()
# remove variance str, as they don't run, indeed it doesn't make sense, as I account for hereroschedasticity via error distribution
f <- formula(total_length ~ BIASmean_avg_since_2YearBefore*distance +gear_code + day_of_month +
               s(CPUE_Abborre_less25_avg_since_2YearBefore,fx = FALSE, k = -1, bs = "cr") +
               s(all_prey_avg_since_2YearBefore,fx = FALSE, k = -1, bs = "cr"))
M11<-gamm(f,random = list(sub.location =~ 1),weights = varIdent(form =~ 1|sub.location),
          control = lmc, na.action = na.omit,data=length_age12_age2)
summary(M11$gam) # R 0.05
gam.check(M11$gam)
M11a<-gamm(f,random = list(sub.location =~ 1),#weights = varIdent(form =~ 1|sub.location),
           family= "Gamma", control = lmc, na.action = na.omit,data=length_age12_age2)
summary(M11a$gam) #R = 0.09
gam.check(M11a$gam)
M11b<-gamm(f,random = list(sub.location =~ 1),#weights = varIdent(form =~ 1|sub.location),
           family= "quasipoisson", control = lmc, na.action = na.omit,data=length_age12_age2)
summary(M11b$gam) # 0.06
gam.check(M11b$gam)
M11c<-gamm(f,random = list(sub.location =~ 1),#weights = varIdent(form =~ 1|sub.location),
           family= "tw", control = lmc, na.action = na.omit,data=length_age12_age2)
summary(M11c$gam) # 0.07
gam.check(M11c$gam)
M11d<-gamm(f,random = list(sub.location =~ 1),#weights = varIdent(form =~ 1|sub.location),
           family= "nb", control = lmc, na.action = na.omit,data=length_age12_age2)
summary(M11d$gam) # 0.08
gam.check(M11d$gam)
M11e<-gamm(f,random = list(sub.location =~ 1),#weights = varIdent(form =~ 1|sub.location),
           family= "scat", control = lmc, na.action = na.omit,data=length_age12_age2)
summary(M11e$gam) # 0.03
gam.check(M11e$gam)

# best
M11a<-gamm(total_length ~ BIASmean_avg_since_2YearBefore*distance +gear_code + day_of_month +
             s(CPUE_Abborre_less25_avg_since_2YearBefore,fx = FALSE, k = -1, bs = "cr") +
             s(all_prey_avg_since_2YearBefore,fx = FALSE, k = -1, bs = "cr"), method = "REML",
           random = list(sub.location =~ 1), family= "Gamma", control = lmc, na.action = na.omit,data=length_age12_age2)
summary(M11a$gam)
summary(M11a$lme)
plot(M11a$gam)
gam.check(M11a$gam)

# plot linear term:
library(ggeffects)
pred <- ggpredict(M11a, c("BIASmean_avg_since_2YearBefore", "distance"))
plot(pred)

# try different smooothers: cr, cs, tp - not much differnce
M2<-gamm(total_length ~ BIASmean_avg_since_2YearBefore*distance +gear_code + day_of_month +
             s(CPUE_Abborre_less25_avg_since_2YearBefore,fx = FALSE, k = -1, bs = "cs") +
             s(all_prey_avg_since_2YearBefore,fx = FALSE, k = -1, bs = "cs"), method = "REML",
           random = list(sub.location =~ 1), family= "Gamma", control = lmc, na.action = na.omit,data=length_age12_age2)
summary(M2$gam) # R2 is 0.09. interaction ns

M2<-gamm(total_length ~ BIASmean_avg_since_2YearBefore*distance +gear_code + day_of_month +
           s(CPUE_Abborre_less25_avg_since_2YearBefore,fx = FALSE, k = -1, bs = "tp") +
           s(all_prey_avg_since_2YearBefore,fx = FALSE, k = -1, bs = "tp"), method = "REML",
         random = list(sub.location =~ 1), family= "Gamma", control = lmc, na.action = na.omit,data=length_age12_age2)
summary(M2$gam) # R2 is 0.09. interaction ns

# try different fixed structure and compare to M11a
M3<-gamm(total_length ~ BIASmean_avg_since_2YearBefore*distance +gear_code + day_of_month +
           s(CPUE_Abborre_less25_avg_since_2YearBefore,fx = FALSE, k = -1, bs = "cr") +
           s(CPUE_Abborre_25andabove_avg_since_2YearBefore,fx = FALSE, k = -1, bs = "cr") +
           s(all_prey_avg_since_2YearBefore,fx = FALSE, k = -1, bs = "cr"), method = "REML",
           random = list(sub.location =~ 1), family= "Gamma", control = lmc, na.action = na.omit,data=length_age12_age2)
summary(M3$gam) # less R2

M4<-gamm(total_length ~ BIASmean_avg_since_2YearBefore*distance +gear_code + day_of_month +
           s(totCPUE_Abborre_avg_since_2YearBefore,fx = FALSE, k = -1, bs = "cr") +
           s(all_prey_avg_since_2YearBefore,fx = FALSE, k = -1, bs = "cr"), method = "REML",
         random = list(sub.location =~ 1), family= "Gamma", control = lmc, na.action = na.omit,data=length_age12_age2)
summary(M4$gam) # meglio, R2 0.11. interaction signif: but it looks weak
pred <- ggpredict(M4, c("BIASmean_avg_since_2YearBefore", "distance"))
plot(pred)

M3<-gamm(total_length ~ BIASmean_avg_since_2YearBefore*distance +gear_code + day_of_month +
           s(CPUE_Abborre_less25_avg_since_2YearBefore,fx = FALSE, k = -1, bs = "cr") +
           s(cyprinids_avg_since_2YearBefore,fx = FALSE, k = -1, bs = "cr"), method = "REML",
         random = list(sub.location =~ 1), family= "Gamma", control = lmc, na.action = na.omit,data=length_age12_age2)
summary(M3$gam) # # super R is 0.16

M4<-gamm(total_length ~ BIASmean_avg_since_2YearBefore*distance +gear_code + day_of_month +
           s(CPUE_Abborre_less25_avg_since_2YearBefore,fx = FALSE, k = -1, bs = "cr") +
           s(gobies,fx = FALSE, k = -1, bs = "cr") +
           s(cyprinids_avg_since_2YearBefore,fx = FALSE, k = -1, bs = "cr"), method = "REML",
         random = list(sub.location =~ 1), family= "Gamma", control = lmc, na.action = na.omit,data=length_age12_age2)
summary(M4$gam) # super R is 27
plot(M4$gam)
vis.gam(M4, theta = 120, n.grid = 50, lwd = 0.4)

# to know about smoother types, and how to tune a smooth:
# https://stat.ethz.ch/R-manual/R-devel/library/mgcv/html/smooth.terms.html#:~:text=Smooth%20terms%20are%20specified%20in%20a%20gam%20formula,and%20users%20can%20add%20smooth%20classes%20(see%20user.defined.smooth).
# https://stats.stackexchange.com/questions/243367/smoothing-methods-for-gam-in-mgcv-package
# https://stats.stackexchange.com/questions/12223/how-to-tune-smoothing-in-mgcv-gam-model

# if I use location in the fixed str (but not as diffenet smoother so far): doesn't run

# instead of the isotropic smooth ("s()"), try tensor product smooth ("te()"). I used it for the spatial component before
M5<-gamm(total_length ~ te(BIASmean_avg_since_2YearBefore,distance) +gear_code + day_of_month +
           s(CPUE_Abborre_less25_avg_since_2YearBefore,fx = FALSE, k = -1, bs = "cr") +
           s(gobies,fx = FALSE, k = -1, bs = "cr") +
           s(cyprinids_avg_since_2YearBefore,fx = FALSE, k = -1, bs = "cr"), method = "REML",
         random = list(sub.location =~ 1), family= "Gamma", control = lmc, na.action = na.omit,data=length_age12_age2)
summary(M5$gam) # 0.20
plot(M5$gam)
vis.gam(M5$gam, view = c("BIASmean_avg_since_2YearBefore", "distance"),theta = 120, n.grid = 50, lwd = 0.4)
plot(M5$gam, page = 1, scheme = 2)

# try isotropic smoother instead of linear term for the interaction:
M6<-gamm(total_length ~ s(BIASmean_avg_since_2YearBefore,distance) +gear_code + day_of_month +
           s(CPUE_Abborre_less25_avg_since_2YearBefore,fx = FALSE, k = -1, bs = "cr") +
           s(gobies,fx = FALSE, k = -1, bs = "cr") +
           s(cyprinids_avg_since_2YearBefore,fx = FALSE, k = -1, bs = "cr"), method = "REML",
         random = list(sub.location =~ 1), family= "Gamma", control = lmc, na.action = na.omit,data=length_age12_age2)
summary(M6$gam) # 0.28
vis.gam(M6$gam, view = c("BIASmean_avg_since_2YearBefore", "distance"),theta = 120, n.grid = 50, lwd = 0.4)
plot(M6$gam, page = 1, scheme = 2)

# remove the interaction and compare to M4:
M4<-gamm(total_length ~ BIASmean_avg_since_2YearBefore*distance +gear_code + day_of_month +
           s(CPUE_Abborre_less25_avg_since_2YearBefore,fx = FALSE, k = -1, bs = "cr") +
           s(gobies,fx = FALSE, k = -1, bs = "cr") +
           s(cyprinids_avg_since_2YearBefore,fx = FALSE, k = -1, bs = "cr"), method = "ML",
         random = list(sub.location =~ 1), family= "Gamma", control = lmc, na.action = na.omit,data=length_age12_age2)
summary(M4$gam) # super R is 27
plot(M4$gam)
vis.gam(M4, theta = 120, n.grid = 50, lwd = 0.4)

M1<-gamm(total_length ~ BIASmean_avg_since_2YearBefore+distance +gear_code + day_of_month +
           s(CPUE_Abborre_less25_avg_since_2YearBefore,fx = FALSE, k = -1, bs = "cr") +
           s(gobies,fx = FALSE, k = -1, bs = "cr") +
           s(cyprinids_avg_since_2YearBefore,fx = FALSE, k = -1, bs = "cr"), method = "ML",
         random = list(sub.location =~ 1), family= "Gamma", control = lmc, na.action = na.omit,data=length_age12_age2)
summary(M1$gam) # 0.28
plot(M1$gam)
pred <- ggpredict(M1, c("BIASmean_avg_since_2YearBefore"))
plot(pred)
# the effects of stsp seem to be negative now: is bc of gobies? No, it is positive. but why the coeff is negative??

# without distance?
M2<-gamm(total_length ~ BIASmean_avg_since_2YearBefore +gear_code + day_of_month +
           s(CPUE_Abborre_less25_avg_since_2YearBefore,fx = FALSE, k = -1, bs = "cr") +
           s(gobies,fx = FALSE, k = -1, bs = "cr") +
           s(cyprinids_avg_since_2YearBefore,fx = FALSE, k = -1, bs = "cr"), method = "ML",
         random = list(sub.location =~ 1), family= "Gamma", control = lmc, na.action = na.omit,data=length_age12_age2)
summary(M2$gam) # 0.18

# with smoother for stsp
M3<-gamm(total_length ~ s(BIASmean_avg_since_2YearBefore,fx = FALSE, k = -1, bs = "cr") +distance +gear_code + day_of_month +
           s(CPUE_Abborre_less25_avg_since_2YearBefore,fx = FALSE, k = -1, bs = "cr") +
           s(gobies,fx = FALSE, k = -1, bs = "cr") +
           s(cyprinids_avg_since_2YearBefore,fx = FALSE, k = -1, bs = "cr"), method = "ML",
         random = list(sub.location =~ 1), family= "Gamma", control = lmc, na.action = na.omit,data=length_age12_age2)
summary(M3$gam) # 0.32

# preliminary final gamm: M3, amybe with REML and maybe without gobies
M3<-gamm(total_length ~ s(BIASmean_avg_since_2YearBefore,fx = FALSE, k = -1, bs = "cr") +distance +gear_code + day_of_month +
           s(CPUE_Abborre_less25_avg_since_2YearBefore,fx = FALSE, k = -1, bs = "cr") +
           s(gobies,fx = FALSE, k = -1, bs = "cr") +
           s(cyprinids_avg_since_2YearBefore,fx = FALSE, k = -1, bs = "cr"), method = "ML",
         random = list(sub.location =~ 1), family= "Gamma", control = lmc, na.action = na.omit,data=length_age12_age2)
summary(M3$gam) # 0.32
plot(M3$gam)
plot.gam(M3$gam,  shade=TRUE, residuals=TRUE, rug=T,pers=F, all.terms=T,shade.col = 2,by.resids=T,  scheme=3) 
pred <- ggpredict(M3, c("BIASmean_avg_since_2YearBefore"))
plot(pred)
gam.check(M3$gam)

##### LINEAR MODELS ####
# going linear, using info gathered above on bets fixed and random str.
# tuning random factor
M1b<-lme(total_length ~ BIASmean_avg_since_2YearBefore*distance +gear_code + day_of_month +
          CPUE_Abborre_less25_avg_since_2YearBefore + cyprinids_avg_since_2YearBefore + gobies, 
         random=~1|sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
        na.action = na.omit, method = "REML",data=length_age12_age2)
M1c<-lme(total_length ~ BIASmean_avg_since_2YearBefore*distance +gear_code + day_of_month +
           CPUE_Abborre_less25_avg_since_2YearBefore + cyprinids_avg_since_2YearBefore + gobies, 
         random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
         na.action = na.omit, method = "REML",data=length_age12_age2)
AIC(M1b,M1c) # not much difference. but I should go for the nested str, according to Smith
M1d<-lme(total_length ~ BIASmean_avg_since_2YearBefore*distance +gear_code + day_of_month +
           CPUE_Abborre_less25_avg_since_2YearBefore + cyprinids_avg_since_2YearBefore + gobies, 
         random=~1|location/sub.location, control = lmc,
         na.action = na.omit, method = "REML",data=length_age12_age2)
AIC(M1c,M1d)


M1c<-lme(total_length ~ BIASmean_avg_since_2YearBefore*distance +gear_code + day_of_month +
           CPUE_Abborre_less25_avg_since_2YearBefore + cyprinids_avg_since_2YearBefore + gobies, 
         random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
         na.action = na.omit, method = "REML",data=length_age12_age2)
anova.lme(M1c, type = "marginal", adjustSigma = F) 
rsquared(M1c)
summary(M1c)
plot(M1c)
pred <- ggpredict(M1c, c("BIASmean_avg_since_2YearBefore", "distance")) # not running now
plot(pred)
# remove ranodm factor to plot with visreg:
#M1a<-gls(total_length ~ BIASmean_avg_since_2YearBefore*distance +gear_code + day_of_month +
#          CPUE_Abborre_less25_avg_since_2YearBefore + cyprinids_avg_since_2YearBefore + gobies, 
#        weights = varIdent(form =~ 1|sub.location), control = lmc,
#        na.action = na.omit, method = "REML",data=length_age12_age2)
#visreg(M1a, "BIASmean_avg_since_2YearBefore", by = "distance")
#visreg2d(M1a,x="distance",y="BIASmean_avg_since_2YearBefore",plot.type="image")

# # compare lme with variance str and glmm with gamma or other distrib: failed to converge
M2<-glmer(total_length ~ BIASmean_avg_since_2YearBefore*distance +gear_code + day_of_month +
           CPUE_Abborre_less25_avg_since_2YearBefore + cyprinids_avg_since_2YearBefore + gobies  
           +(1|sub.location),family=poisson,  control = lmc,
         na.action = na.omit, data=length_age12_age2)
summary(M2)

# remove interaction or other term and compare with LRT:
M1<-lme(total_length ~ BIASmean_avg_since_2YearBefore*distance +gear_code + day_of_month +
           CPUE_Abborre_less25_avg_since_2YearBefore + cyprinids_avg_since_2YearBefore + gobies, 
         random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
         na.action = na.omit, method = "ML",data=length_age12_age2)
M2<-lme(total_length ~ BIASmean_avg_since_2YearBefore*distance +gear_code + day_of_month +
           CPUE_Abborre_less25_avg_since_2YearBefore + cyprinids_avg_since_2YearBefore, 
         random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
         na.action = na.omit, method = "ML",data=length_age12_age2)
anova(M1,M2) #interaction is border line signif, gobies keep

# adding temp: collinearity? ok
M0<-lm(total_length ~ BIASmean_avg_since_2YearBefore+distance +gear_code + day_of_month + avg_year_temp +
          CPUE_Abborre_less25_avg_since_2YearBefore + cyprinids_avg_since_2YearBefore + gobies, 
        na.action = na.omit,data=length_age12_age2)
vif(M0)

M1<-lme(total_length ~ BIASmean_avg_since_2YearBefore*distance +gear_code + day_of_month + avg_year_temp +
          CPUE_Abborre_less25_avg_since_2YearBefore + cyprinids_avg_since_2YearBefore + gobies, 
        random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
        na.action = na.omit, method = "REML",data=length_age12_age2)
anova.lme(M1, type = "marginal", adjustSigma = F) 
rsquared(M1)
summary(M1)
plot(M1)
# interaction became very signif. Plot it: not working now, seems to be ue to a bug
pred <- ggpredict(M1, terms = c("BIASmean_avg_since_2YearBefore", "distance"))
unique(length_age12_age2$BIASmean_avg_since_2YearBefore)
# use lmer instead: interaction is still very signif
M1a<-lmer(total_length ~ BIASmean_avg_since_2YearBefore*distance +gear_code + day_of_month + avg_year_temp +
          CPUE_Abborre_less25_avg_since_2YearBefore + cyprinids_avg_since_2YearBefore + gobies +
            (1|location/sub.location), 
        na.action = na.omit, data=length_age12_age2)
M1b<-lmer(total_length ~ BIASmean_avg_since_2YearBefore+distance +gear_code + day_of_month + avg_year_temp +
            CPUE_Abborre_less25_avg_since_2YearBefore + cyprinids_avg_since_2YearBefore + gobies +
            (1|location/sub.location), 
          na.action = na.omit, data=length_age12_age2)
anova(M1a,M1b)
# I am not able to compare it to the previous model
anova.lme(M1a, type = "marginal", adjustSigma = F) 
summary(M1a)
# but at leat I can plot the interaction
pred <- ggpredict(M1a, terms = c("BIASmean_avg_since_2YearBefore", "distance"))
plot(pred)

# preliminary final linear model:
M0<-lme(total_length ~ BIASmean_avg_since_2YearBefore+distance +gear_code + day_of_month + avg_year_temp +
          CPUE_Abborre_less25_avg_since_2YearBefore + cyprinids_avg_since_2YearBefore + gobies, 
        random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
        na.action = na.omit, method = "REML",data=length_age12_age2)
anova.lme(M0, type = "marginal", adjustSigma = F) 
rsquared(M0)
summary(M0)
plot(M0)

pred <- ggpredict(M0, "CPUE_Abborre_less25_avg_since_2YearBefore")
predict(M0)

# check missing replicates:
length_age12_age2 %>%
  filter(is.na(BIASmean_avg_since_2YearBefore) | is.na(distance) | is.na(avg_year_temp) |is.na(gobies) |
           is.na(gear_code) | is.na(day_of_month) | is.na(CPUE_Abborre_less25_avg_since_2YearBefore) 
         |is.na(cyprinids_avg_since_2YearBefore)) %>%
  select(location, sub.location, year) %>%
  unique()

length_age12_age2 %>%
  filter(is.na(BIASmean_avg_since_2YearBefore)) %>%
  select(location, sub.location, year) %>%
  unique()

# check location and sublocation: 11 group for both? yes
subset(length_age12_age2, ! (is.na(BIASmean_avg_since_2YearBefore)| is.na(distance) | is.na(avg_year_temp) |is.na(gobies) |
                               is.na(gear_code) | is.na(day_of_month) | is.na(CPUE_Abborre_less25_avg_since_2YearBefore) 
                             |is.na(cyprinids_avg_since_2YearBefore)))%>%
         select(location, sub.location) %>%
         unique()
  

###### approach 2: means and more complex corr str - SKIP ####

# pool values per location and year and calculate the mean
# bring along also the number of samples per location and year to use as weight
# n_=n_distinct()

colnames(length_age12_age2)

length_age12_age2_pooled<-length_age12_age2 %>%
  group_by(location, year) %>%
  summarise(avg_total_length = mean(total_length, na.rm = TRUE),
            avg_year_temp = mean(avg_year_temp, na.rm = TRUE),
            avg_year_temp_1YearBefore = mean(avg_year_temp_1YearBefore, na.rm = TRUE),
            avg_year_temp_2YearBefore = mean(avg_year_temp_2YearBefore, na.rm = TRUE),
            totCPUE_Abborre = mean(totCPUE_Abborre, na.rm = TRUE),
            competitors = mean(competitors, na.rm = TRUE),
            all_prey = mean(all_prey, na.rm = TRUE),
            totCPUE_Abborre_1YearBefore = mean(totCPUE_Abborre_1YearBefore, na.rm = TRUE),
            competitors_1YearBefore = mean(competitors_1YearBefore, na.rm = TRUE),
            all_prey_1YearBefore = mean(all_prey_1YearBefore, na.rm = TRUE),
            avg_CPUEabbo_13_14cm = mean(CPUEabbo_13_14cm, na.rm = TRUE),
            avg_CPUEabbo_13_15cm = mean(CPUEabbo_13_15cm, na.rm = TRUE),
            avg_CPUEabbo_13_16cm = mean(CPUEabbo_13_16cm, na.rm = TRUE),
            #avg_field_temp = mean(field_temp, na.rm = TRUE), # this affect the catchbility, that is the CPUE, not the length. potentially test it in an interactuon with CPUE
            avg_day_of_month = mean(day_of_month, na.rm = TRUE),
            n_samples = n()) 

summary(length_age12_age2_pooled)

table(length_age12_age2_pooled$n_samples)
#####
# show me where I have NAs
length_age12_age2_pooled %>%
  filter(is.na(totCPUE_Abborre) | is.na(competitors) | 
           is.na(all_prey) | is.na(avg_day_of_month)) 

# check what type of gear:
length_age12_age2%>%
  filter(is.na(totCPUE_Abborre) | is.na(competitors) | 
           is.na(all_prey)) %>%
  select(gear_code, location, year) %>%
  unique()


# show me where I have sample = 1:Kvädöfjärden
length_age12_age2_pooled %>%
  filter(n_samples == 1) 
# show me where I have sample = 291: Blekinge län
length_age12_age2_pooled %>%
  filter(n_samples == 291)

# it looks like I have some NAs. 19 (out of 250) site*year combinations not found in the gillnets dataset. Why?
# However, not  big deal. Kvädöfjärden had only 1 fish. 
length_age12_age2 %>%
  filter(location == "Aspöja")
length_age10 %>%
  filter(location == "Aspöja")
gillnets_pool %>%
  filter(location == "Aspöja")
gillnets_pool %>%
  filter(location == "Forsmark")


#####

# collinearity: correlation matrix:
df <- data.frame(length_age12_age2_pooled$avg_year_temp, length_age12_age2_pooled$avg_year_temp_1YearBefore, length_age12_age2_pooled$avg_year_temp_2YearBefore,
                 length_age12_age2_pooled$totCPUE_Abborre, length_age12_age2_pooled$competitors,
                 length_age12_age2_pooled$all_prey)
# plot pariwise scatterplots of covariates:
pairs(df)

# with lagged variables
df_lag <- data.frame(length_age12_age2_pooled$avg_year_temp_1YearBefore, length_age12_age2_pooled$avg_year_temp_2YearBefore,
                     length_age12_age2_pooled$totCPUE_Abborre_1YearBefore, length_age12_age2_pooled$competitors_1YearBefore,
                     length_age12_age2_pooled$all_prey_1YearBefore)
# plot pariwise scatterplots of covariates:
pairs(df_lag)

# distributional properties
hist(length_age12_age2_pooled$avg_total_length)
hist(length_age12_age2_pooled$totCPUE_Abborre) 
hist(length_age12_age2_pooled$competitors) # consider log transf
hist(length_age12_age2_pooled$all_prey)


# check collinearity with vif
M0<- lm(avg_total_length ~ avg_year_temp + # avg_year_temp_1YearBefore + avg_year_temp_2YearBefore +  # temp
          totCPUE_Abborre + competitors + #  conspecifics, competitors
          #totCPUE_Mört + totCPUE_Löja +    # food single spp
          #clupeids + cyprinids + gobies +  # food pooled spp
          all_prey +                       # food total
          #totCPUE_Abborre_1YearBefore + competitors_1YearBefore + 
          #totCPUE_Mört_1YearBefore + totCPUE_Löja_1YearBefore + totCPUE_Storspigg +
          #clupeids_1YearBefore + cyprinids_1YearBefore + gobies_1YearBefore + 
          #all_prey_1YearBefore +
          avg_day_of_month, # account for extra growth in august until catch
        data = length_age12_age2_pooled)
vif(M0)

# try weighted regression on n samples - beyond optimal model
M1<-lm(avg_total_length~avg_year_temp+totCPUE_Abborre + competitors + all_prey  + avg_day_of_month,
       weights= n_samples,data=length_age12_age2_pooled)
# compare:
summary(M0)
summary(M1)
# similar results. However, if I use weight, not sure how to incorporate corr str

# without weight:

# useful random str for later. remove samples if it doesn't run (see above)
M2<-gls(avg_total_length~avg_year_temp+totCPUE_Abborre + competitors + all_prey  + avg_day_of_month,
        method="REML",na.action=na.omit,,data=length_age12_age2_pooled)
M3<-lme(avg_total_length~avg_year_temp+totCPUE_Abborre + competitors + all_prey  + avg_day_of_month,
        random=~1|location,correlation=corExp(form=~year),method="REML",na.action=na.omit, data=length_age12_age2_pooled)
M4<-lme(avg_total_length~avg_year_temp+totCPUE_Abborre + competitors + all_prey  + avg_day_of_month,
        random=~1|location,correlation=corAR1(form=~year),method="REML",na.action=na.omit, data=length_age12_age2_pooled)
M5<-lme(avg_total_length~avg_year_temp+totCPUE_Abborre + competitors + all_prey  + avg_day_of_month,
        random=~1|location,correlation=corLin(form=~year),method="REML",na.action=na.omit, data=length_age12_age2_pooled)
M6<-lme(avg_total_length~avg_year_temp+totCPUE_Abborre + competitors + all_prey  + avg_day_of_month,
        random=~1|location,correlation=corGaus(form=~year),method="REML",na.action=na.omit, data=length_age12_age2_pooled)
M7<-lme(avg_total_length~avg_year_temp+totCPUE_Abborre + competitors + all_prey  + avg_day_of_month,
        random=~1|location,correlation=corSpher(form=~year),method="REML",na.action=na.omit, data=length_age12_age2_pooled)
AIC(M2,M3,M4,M5,M6,M7)
# best M3 and M4 

# variance str:
M4<-lme(avg_total_length~avg_year_temp+totCPUE_Abborre + competitors + all_prey  + avg_day_of_month,
        random=~1|location,correlation=corAR1(form=~year),method="REML",na.action=na.omit, data=length_age12_age2_pooled)
M8<-lme(avg_total_length~avg_year_temp+totCPUE_Abborre + competitors + all_prey  + avg_day_of_month,
        weights=varFixed(~ avg_year_temp),
        random=~1|location,correlation=corAR1(form=~year),method="REML",na.action=na.omit, data=length_age12_age2_pooled)
M9<-lme(avg_total_length~avg_year_temp+totCPUE_Abborre + competitors + all_prey  + avg_day_of_month,
        weights=varFixed(~ totCPUE_Abborre),
        random=~1|location,correlation=corAR1(form=~year),method="REML",na.action=na.omit, data=length_age12_age2_pooled)
M10<-lme(avg_total_length~avg_year_temp+totCPUE_Abborre + competitors + all_prey  + avg_day_of_month,
         weights=varFixed(~ competitors),
         random=~1|location,correlation=corAR1(form=~year),method="REML",na.action=na.omit, data=length_age12_age2_pooled)
M11<-lme(avg_total_length~avg_year_temp+totCPUE_Abborre + competitors + all_prey  + avg_day_of_month,
         weights=varFixed(~ all_prey),
         random=~1|location,correlation=corAR1(form=~year),method="REML",na.action=na.omit, data=length_age12_age2_pooled)
AIC(M4,M8,M9,M11)

# final preliminary
M5<-lme(avg_total_length~avg_year_temp+totCPUE_Abborre + competitors + all_prey + avg_day_of_month,
        random=~1|location,correlation=corAR1(form=~year),method="REML",na.action=na.omit, data=length_age12_age2_pooled)
anova.lme(M5, type = "marginal", adjustSigma = F) 
rsquared(M5)
summary(M5)
plot(M5)

# testing lags
M5<-lme(avg_total_length~avg_year_temp+totCPUE_Abborre + competitors + all_prey + avg_day_of_month,
        random=~1|location,correlation=corAR1(form=~year),method="REML",na.action=na.omit, data=length_age12_age2_pooled)
anova.lme(M5, type = "marginal", adjustSigma = F) 
rsquared(M5)
summary(M5)

M6<-lme(avg_total_length~avg_year_temp+totCPUE_Abborre + competitors + all_prey_1YearBefore + avg_day_of_month,
        random=~1|location,correlation=corAR1(form=~year),method="REML",na.action=na.omit, data=length_age12_age2_pooled)
anova.lme(M6, type = "marginal", adjustSigma = F) 
rsquared(M6)
summary(M6)

# totCPUE_Abborre_1YearBefore, _1YearBefore, all_prey_1YearBefore: not much difference.

# testing conspecifics size classes
M5<-lme(avg_total_length~avg_year_temp+totCPUE_Abborre + competitors + all_prey + avg_day_of_month,
        random=~1|location,correlation=corAR1(form=~year),method="REML",na.action=na.omit, data=length_age12_age2_pooled)
anova.lme(M5, type = "marginal", adjustSigma = F) 
rsquared(M5)
summary(M5)

M7<-lme(avg_total_length~avg_year_temp+avg_CPUEabbo_13_16cm  + competitors + all_prey + avg_day_of_month,
        random=~1|location,correlation=corAR1(form=~year),method="REML",na.action=na.omit, data=length_age12_age2_pooled)
anova.lme(M7, type = "marginal", adjustSigma = F) 
rsquared(M7)
summary(M7)
 

#OBS: If I don't use weight, maybe I should delete samples with n samples < of a certain value. Which one?

table(length_age12_age2_pooled$n_samples)
# if I use only site*location with at least 30 fish measured, I lose 48 replicates

length_age12_age2_pooled_nsample30<-length_age12_age2_pooled %>%
  filter(n_samples >= 30)

# final preliminary
M5a<-lme(avg_total_length~avg_year_temp+totCPUE_Abborre + competitors + all_prey + avg_day_of_month,
        random=~1|location,correlation=corAR1(form=~year),method="REML",na.action=na.omit, data=length_age12_age2_pooled_nsample30)
anova.lme(M5a, type = "marginal", adjustSigma = F) 
rsquared(M5a)
summary(M5a)
plot(M5a)






#####
# statistical analysis - age 3
#####

# using the random str from the best preliminary model from age 2:
hist(length_age12_age3$total_length)
# I keep conspecifics below 25. Possibly replace density of conspecifics based on pooled size classes up to 
# the max of total length in the subset

# collinearity: remove year (collinear with stsp)
M0<-lm(total_length ~ BIASmean_avg_since_3YearBefore+distance +gear_code + day_of_month + avg_year_temp +
          CPUE_Abborre_less25_avg_since_3YearBefore + cyprinids_avg_since_3YearBefore + gobies, 
        na.action = na.omit, data=length_age12_age3)
vif(M0)

M1<-lme(total_length ~ BIASmean_avg_since_3YearBefore*distance +gear_code + day_of_month + avg_year_temp +
          CPUE_Abborre_less25_avg_since_3YearBefore + cyprinids_avg_since_3YearBefore + gobies, 
        random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
        na.action = na.omit, method = "REML",data=length_age12_age3)
anova.lme(M1, type = "marginal", adjustSigma = F) 
rsquared(M1)
summary(M1)
plot(M1)

# plotting intearction with ggpredict fromlmer:
M2<-lmer(total_length ~ BIASmean_avg_since_3YearBefore*distance +gear_code + day_of_month + avg_year_temp +
          CPUE_Abborre_less25_avg_since_3YearBefore + cyprinids_avg_since_3YearBefore + gobies +
           (1|location/sub.location),
        na.action = na.omit,data=length_age12_age3)
pred <- ggpredict(M2, terms = c("BIASmean_avg_since_3YearBefore", "distance"))
plot(pred)
# without interaction: dosn't converge
M2a<-lmer(total_length ~ BIASmean_avg_since_3YearBefore+distance +gear_code + day_of_month + avg_year_temp +
           CPUE_Abborre_less25_avg_since_3YearBefore + cyprinids_avg_since_3YearBefore + gobies +
           (1|location/sub.location),
         na.action = na.omit,data=length_age12_age3)
pred <- ggpredict(M2, terms = c("BIASmean_avg_since_3YearBefore"))
plot(pred)

#####
# statistical analysis - age 4
#####
# using the random str from the best preliminary model from age 2:
hist(length_age12_age4$total_length)
# replace conspecifics below 25 with above. 

# collinearity: remove year (collinear with stsp)
M0<-lm(total_length ~ BIASmean_avg_since_4YearBefore+distance +gear_code + day_of_month + avg_year_temp +
         CPUE_Abborre_25andabove_avg_since_4YearBefore + cyprinids_avg_since_4YearBefore + gobies_avg_since_4YearBefore, 
       na.action = na.omit, data=length_age12_age4)
vif(M0)
# remove gear code

M1<-lme(total_length ~ BIASmean_avg_since_4YearBefore*distance  + day_of_month + avg_year_temp +
          CPUE_Abborre_25andabove_avg_since_4YearBefore + cyprinids_avg_since_4YearBefore + gobies_avg_since_4YearBefore, 
        random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
        na.action = na.omit, method = "REML",data=length_age12_age4)
anova.lme(M1, type = "marginal", adjustSigma = F) 
rsquared(M1)
summary(M1)
plot(M1)

# and with conspecifics below 25:
M1<-lme(total_length ~ BIASmean_avg_since_4YearBefore*distance  + day_of_month + avg_year_temp +
          CPUE_Abborre_less25_avg_since_4YearBefore + cyprinids_avg_since_4YearBefore + gobies_avg_since_4YearBefore, 
        random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
        na.action = na.omit, method = "REML",data=length_age12_age4)
anova.lme(M1, type = "marginal", adjustSigma = F) 
rsquared(M1)
summary(M1)
plot(M1)

#####
# statistical analysis - age 5
#####
# using the random str from the best preliminary model from age 2:
hist(length_age12_age5$total_length)
# replace conspecifics below 25 with above. 

# collinearity: 
M0<-lm(total_length ~ BIASmean_avg_since_5YearBefore+distance + day_of_month + avg_year_temp +
         CPUE_Abborre_25andabove_avg_since_5YearBefore  + gobies_avg_since_5YearBefore, 
       na.action = na.omit, data=length_age12_age5)
vif(M0)
# remove year (collinear with stsp), gear code, cyprinids collinear with abbo

M1<-lme(total_length ~ BIASmean_avg_since_5YearBefore*distance  + day_of_month + avg_year_temp +
          CPUE_Abborre_25andabove_avg_since_5YearBefore  + gobies_avg_since_4YearBefore, 
        random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
        na.action = na.omit, method = "REML",data=length_age12_age5)
anova.lme(M1, type = "marginal", adjustSigma = F) 
rsquared(M1)
summary(M1)
plot(M1)

# plotting intearction with ggpredict from lmer: no convergence
M2<-lmer(total_length ~ BIASmean_avg_since_5YearBefore*distance  + day_of_month + avg_year_temp +
           CPUE_Abborre_25andabove_avg_since_5YearBefore  + gobies_avg_since_4YearBefore +
           (1|location/sub.location),
         na.action = na.omit,data=length_age12_age5)
pred <- ggpredict(M2, terms = c("BIASmean_avg_since_3YearBefore", "distance"))
plot(pred)


#####
# statistical analysis - all ages - LINEAR MODEL
#####
table(length_age12$age, length_age12$location)

# distributional properties
hist(length_age12_stack$total_length)
hist(length_age12_stack$BIASmean_avg_lifespan)
hist(length_age12_stack$cyprinids_avg_lifespan) # c
hist(length_age12_stack$totCPUE_Mört_avg_lifespan) # 
hist(length_age12_stack$all_prey_avg_lifespan) # 
hist(length_age12_stack$totCPUE_Abborre_avg_lifespan)
hist(length_age12_stack$CPUE_Abbo_samesize_avg_lifespan)

# collinearity: correlation matrix:
df <- data.frame(length_age12_stack$total_length, length_age12_stack$avg_year_temp, length_age12_stack$BIASmean_avg_lifespan,
                 length_age12_stack$cyprinids_avg_lifespan,length_age12_stack$totCPUE_Mört_avg_lifespan,
                 length_age12_stack$all_prey_avg_lifespan,length_age12_stack$age,
                 length_age12_stack$totCPUE_Abborre_avg_lifespan,length_age12_stack$CPUE_Abbo_samesize_avg_lifespan)
# plot pariwise scatterplots of covariates: takes forever
# pairs(df)


# collinearity: 
M0<-lm(total_length ~ age + BIASmean_avg_lifespan +distance +gear_code + day_of_month + avg_year_temp + #year +
         CPUE_Abbo_samesize_avg_lifespan + cyprinids_avg_lifespan, 
       na.action = na.omit, data=length_age12_stack)
vif(M0)
# plot stsp vs year:
plot(length_age12_stack$year, length_age12_stack$BIASmean_avg_lifespan)
# even though vif is not too bad (2.7 max), scatterplot of stsp and year is worrisome, I'd remove year

# use random str from the best preliminary model from age 2:
M1<-lme(total_length ~ age*BIASmean_avg_lifespan * distance + gear_code + day_of_month + age*avg_year_temp + #year +
          age*CPUE_Abbo_samesize_avg_lifespan + age*cyprinids_avg_lifespan, 
        random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
        na.action = na.omit, method = "REML",data=length_age12_stack)
anova.lme(M1, type = "marginal", adjustSigma = F) 
rsquared(M1)
summary(M1)
plot(M1)

# explore three way interaction:
ggeffect(M1, terms = c("BIASmean_avg_lifespan", "distance", "age")) %>%
  plot() 
  #labs(x = "Age", y = "Total length (cm)", title = "Effect of age and BIASmean_avg_lifespan on total length") +
  #theme_minimal(base_size = 14) +
  #theme(legend.position = "bottom") 
ggemmeans(M1, terms = c("BIASmean_avg_lifespan", "distance", "age")) %>%
  plot() # same output
ggpredict(M1, terms = c("BIASmean_avg_lifespan", "distance", "age")) %>%
  plot() # not working
ggaverage(M1, terms = c("BIASmean_avg_lifespan", "distance", "age")) %>%
  plot() # stuck

# exploring different options:
ggeffect(M1, terms = ~ BIASmean_avg_lifespan:distance:age) %>%
  plot() # same
ggeffect(M1, terms = c("BIASmean_avg_lifespan[1:2]", "distance", "age")) %>%
  plot() # plot for specifcc ranges of focal terms

myp<-ggeffect(M1, terms = c("BIASmean_avg_lifespan", "age","distance"))
ggplot(myp, aes(x, predicted, colour = group)) +
  geom_line() +
  facet_wrap(~facet)
print(myp, collapse_tables = TRUE)

# plotting interaction with ggpredict from lmer: same
M2<-lmer(total_length ~ age*BIASmean_avg_lifespan * distance + gear_code + day_of_month + age*avg_year_temp + #year +
           age*CPUE_Abbo_samesize_avg_lifespan + age*cyprinids_avg_lifespan +
           (1|location/sub.location),
         na.action = na.omit,data=length_age12_stack)
pred <- ggpredict(M2, terms = c("BIASmean_avg_lifespan", "distance","age"))
plot(pred)

# explore 2 way interactions:
ggeffect(M1, terms = c("BIASmean_avg_lifespan", "distance")) %>%
  plot() +
  theme_minimal(base_size = 14) +
  theme(legend.position = "bottom") 
ggeffect(M1, terms = c("BIASmean_avg_lifespan", "age")) %>%
  plot() +
  theme_minimal(base_size = 14) +
  theme(legend.position = "bottom") 

ggeffect(M1, terms = c("CPUE_Abbo_samesize_avg_lifespan", "age")) %>%
  plot() 
ggeffect(M1, terms = c("cyprinids_avg_lifespan", "age")) %>%
  plot() 
ggeffect(M1, terms = c("avg_year_temp", "age")) %>%
  plot()
ggeffect(M1, terms = c("distance", "age")) %>%
  plot()

ggeffect(M1, terms = c("BIASmean_avg_lifespan")) %>%
  plot()


# use LRT tests to text significance of three way interaction:
M1a<-lme(total_length ~ age*BIASmean_avg_lifespan * distance + gear_code + day_of_month + age*avg_year_temp + #year +
           age*CPUE_Abbo_samesize_avg_lifespan + age*cyprinids_avg_lifespan, 
         random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
         na.action = na.omit, method = "ML",data=length_age12_stack)
M1b<-lme(total_length ~ age*BIASmean_avg_lifespan + BIASmean_avg_lifespan* distance + age* distance +
           gear_code + day_of_month + age*avg_year_temp + #year +
           age*CPUE_Abbo_samesize_avg_lifespan + age*cyprinids_avg_lifespan, 
         random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
         na.action = na.omit, method = "ML",data=length_age12_stack)
anova(M1a,M1b) # 3 way interaction is very signif

##### adding temperature variables to the model: ####
# predictors:
# species: BIASmean_avg_lifespan, cyprinids_avg_lifespan, totCPUE_Mört_avg_lifespan,all_prey_avg_lifespan,clupeids_avg_lifespan
# totCPUE_Abborre_avg_lifespan, CPUE_Abbo_samesize_avg_lifespan
# temperature:temp_year_avg_lifespan,temp_summer_avg_lifespan,temp_winter_avg_lifespan,temp_exceeding_10_year_avg_lifespan,
# dd_year_sum_lifespan,dd_year_avg_lifespan, n_days_exceeding_10_year_avg_lifespan, n_days_exceeding_10_year_sum_lifespan,
# first_day_exceeding_10_julian_avg_lifespan
# others: distance, day_of_month, gear_code, year, age, sub.location, location

###### non standardized variables:#####

# collinearity: 
M0<-lm(total_length ~ age + BIASmean_avg_lifespan +distance +gear_code + day_of_month + temp_year_avg_lifespan + #year +
         CPUE_Abbo_samesize_avg_lifespan + cyprinids_avg_lifespan, 
       na.action = na.omit, data=length_age12_stack)
vif(M0)
# plot stsp vs year:
plot(length_age12_stack$year, length_age12_stack$BIASmean_avg_lifespan)
plot(length_age12_stack$temp_year_avg_lifespan, length_age12_stack$BIASmean_avg_lifespan)
# even though vif is not too bad (2.7 max), scatterplot of stsp and year is worrisome, I'd remove year

# use random str from the best preliminary model from age 2:
M1<-lme(total_length ~ age*BIASmean_avg_lifespan * distance + gear_code + day_of_month + age*temp_year_avg_lifespan + #year +
          age*CPUE_Abbo_samesize_avg_lifespan + age*cyprinids_avg_lifespan, 
        random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
        na.action = na.omit, method = "REML",data=length_age12_stack)
anova.lme(M1, type = "marginal", adjustSigma = F) 
rsquared(M1)
summary(M1)
plot(M1)

# explore three way interaction:
ggeffect(M1, terms = c("BIASmean_avg_lifespan", "distance", "age")) %>%
  plot() 
#labs(x = "Age", y = "Total length (cm)", title = "Effect of age and BIASmean_avg_lifespan on total length") +
#theme_minimal(base_size = 14) +
#theme(legend.position = "bottom") 
ggemmeans(M1, terms = c("BIASmean_avg_lifespan", "distance", "age")) %>%
  plot() # same output
ggpredict(M1, terms = c("BIASmean_avg_lifespan", "distance", "age")) %>%
  plot() # not working

myp<-ggeffect(M1, terms = c("BIASmean_avg_lifespan", "age","distance"))
ggplot(myp, aes(x, predicted, colour = group)) +
  geom_line() +
  facet_wrap(~facet)
print(myp, collapse_tables = TRUE)

# Test two way interactions: age*stsp + distance*stsp
M1<-lme(total_length ~ age*BIASmean_avg_lifespan +BIASmean_avg_lifespan*distance + gear_code + day_of_month + 
          age*temp_year_avg_lifespan + #year +
          age*CPUE_Abbo_samesize_avg_lifespan + age*cyprinids_avg_lifespan, 
        random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
        na.action = na.omit, method = "REML",data=length_age12_stack)
anova.lme(M1, type = "marginal", adjustSigma = F) 
rsquared(M1)
summary(M1)
plot(M1)

ggemmeans(M1, terms = c("BIASmean_avg_lifespan", "distance")) %>%
  plot() 
ggemmeans(M1, terms = c("BIASmean_avg_lifespan", "age")) %>%
  plot() 
ggemmeans(M1, terms = c("temp_year_avg_lifespan", "age")) %>%
  plot()
ggemmeans(M1, terms = c("CPUE_Abbo_samesize_avg_lifespan", "age")) %>%
  plot()
ggemmeans(M1, terms = c("cyprinids_avg_lifespan", "age")) %>%
  plot()

# test an interaction cyprinids_avg_lifespan*distance
M1<-lme(total_length ~ age*BIASmean_avg_lifespan +BIASmean_avg_lifespan*distance + gear_code + day_of_month + 
          age*temp_year_avg_lifespan + #year +
          distance* cyprinids_avg_lifespan +
          age*CPUE_Abbo_samesize_avg_lifespan + age*cyprinids_avg_lifespan, 
        random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
        na.action = na.omit, method = "REML",data=length_age12_stack)
anova.lme(M1, type = "marginal", adjustSigma = F) 
rsquared(M1)
summary(M1)
plot(M1)

ggemmeans(M1, terms = c("cyprinids_avg_lifespan", "distance")) %>%
  plot()

# removing distance:
M1<-lme(total_length ~ age*BIASmean_avg_lifespan + gear_code + day_of_month + 
          age*temp_year_avg_lifespan + #year +
          age*CPUE_Abbo_samesize_avg_lifespan + age*cyprinids_avg_lifespan, 
        random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
        na.action = na.omit, method = "REML",data=length_age12_stack)
anova.lme(M1, type = "marginal", adjustSigma = F) 
rsquared(M1)
summary(M1)
plot(M1)

ggemmeans(M1, terms = c("BIASmean_avg_lifespan", "age")) %>%
  plot() 
ggemmeans(M1, terms = c("temp_year_avg_lifespan", "age")) %>%
  plot()
ggemmeans(M1, terms = c("CPUE_Abbo_samesize_avg_lifespan", "age")) %>%
  plot()
ggemmeans(M1, terms = c("cyprinids_avg_lifespan", "age")) %>%
  plot()


# comparing fit for differnet temp variables:
# temp_year_avg_lifespan,temp_summer_avg_lifespan,temp_winter_avg_lifespan,temp_exceeding_10_year_avg_lifespan,
# dd_year_sum_lifespan,dd_year_avg_lifespan, n_days_exceeding_10_year_avg_lifespan, n_days_exceeding_10_year_sum_lifespan,
# first_day_exceeding_10_julian_avg_lifespan

M1<-lme(total_length ~ age*BIASmean_avg_lifespan +BIASmean_avg_lifespan*distance + gear_code + day_of_month + 
          age*temp_year_avg_lifespan + #year +
          distance* cyprinids_avg_lifespan +
          age*CPUE_Abbo_samesize_avg_lifespan + age*cyprinids_avg_lifespan, 
        random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
        na.action = na.omit, method = "REML",data=length_age12_stack)

M2<-lme(total_length ~ age*BIASmean_avg_lifespan +BIASmean_avg_lifespan*distance + gear_code + day_of_month + 
          age*temp_summer_avg_lifespan + #year +
          distance* cyprinids_avg_lifespan +
          age*CPUE_Abbo_samesize_avg_lifespan + age*cyprinids_avg_lifespan, 
        random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
        na.action = na.omit, method = "REML",data=length_age12_stack)

M3<-lme(total_length ~ age*BIASmean_avg_lifespan +BIASmean_avg_lifespan*distance + gear_code + day_of_month + 
          age*temp_winter_avg_lifespan + #year +
          distance* cyprinids_avg_lifespan +
          age*CPUE_Abbo_samesize_avg_lifespan + age*cyprinids_avg_lifespan, 
        random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
        na.action = na.omit, method = "REML",data=length_age12_stack)

M4<-lme(total_length ~ age*BIASmean_avg_lifespan +BIASmean_avg_lifespan*distance + gear_code + day_of_month + 
          age*temp_exceeding_10_year_avg_lifespan + #year +
          distance* cyprinids_avg_lifespan +
          age*CPUE_Abbo_samesize_avg_lifespan + age*cyprinids_avg_lifespan, 
        random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
        na.action = na.omit, method = "REML",data=length_age12_stack)

M5<-lme(total_length ~ age*BIASmean_avg_lifespan +BIASmean_avg_lifespan*distance + gear_code + day_of_month + 
          age*dd_year_sum_lifespan + #year +
          distance* cyprinids_avg_lifespan +
          age*CPUE_Abbo_samesize_avg_lifespan + age*cyprinids_avg_lifespan, 
        random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
        na.action = na.omit, method = "REML",data=length_age12_stack)

M6<-lme(total_length ~ age*BIASmean_avg_lifespan +BIASmean_avg_lifespan*distance + gear_code + day_of_month + 
          age*dd_year_avg_lifespan + #year +
          distance* cyprinids_avg_lifespan +
          age*CPUE_Abbo_samesize_avg_lifespan + age*cyprinids_avg_lifespan, 
        random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
        na.action = na.omit, method = "REML",data=length_age12_stack)

M7<-lme(total_length ~ age*BIASmean_avg_lifespan +BIASmean_avg_lifespan*distance + gear_code + day_of_month + 
          age*n_days_exceeding_10_year_avg_lifespan + #year +
          distance* cyprinids_avg_lifespan +
          age*CPUE_Abbo_samesize_avg_lifespan + age*cyprinids_avg_lifespan, 
        random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
        na.action = na.omit, method = "REML",data=length_age12_stack)

M8<-lme(total_length ~ age*BIASmean_avg_lifespan +BIASmean_avg_lifespan*distance + gear_code + day_of_month + 
          age*n_days_exceeding_10_year_sum_lifespan + #year +
          distance* cyprinids_avg_lifespan +
          age*CPUE_Abbo_samesize_avg_lifespan + age*cyprinids_avg_lifespan, 
        random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
        na.action = na.omit, method = "REML",data=length_age12_stack)

M9<-lme(total_length ~ age*BIASmean_avg_lifespan +BIASmean_avg_lifespan*distance + gear_code + day_of_month + 
          age*first_day_exceeding_10_julian_avg_lifespan + #year +
          distance* cyprinids_avg_lifespan +
          age*CPUE_Abbo_samesize_avg_lifespan + age*cyprinids_avg_lifespan, 
        random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
        na.action = na.omit, method = "REML",data=length_age12_stack)

rsquared(M1)
rsquared(M2)
rsquared(M3) # good
rsquared(M4)
rsquared(M5)
rsquared(M6) # excellent
rsquared(M7) # excellent
rsquared(M8)
rsquared(M9)

# check if any temp var can coestist: nope
cor.test(length_age12_stack$dd_year_avg_lifespan, length_age12_stack$first_day_exceeding_10_julian_avg_lifespan)

### one of the final three best models (now including three way interaction)
M6a<-lme(total_length ~ BIASmean_avg_lifespan*distance*age + gear_code + day_of_month +
          dd_year_avg_lifespan*age+
          CPUE_Abbo_samesize_avg_lifespan*age*distance +
          cyprinids_avg_lifespan*age*distance, 
        random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
        na.action = na.omit, method = "REML",data=length_age12_stack)
anova.lme(M6a, type = "marginal", adjustSigma = F) 
rsquared(M6a)
summary(M6a)
plot(M6a)

ggemmeans(M6a, terms = c("BIASmean_avg_lifespan", "distance", "age")) %>%
  plot() 
ggemmeans(M6a, terms = c("cyprinids_avg_lifespan", "distance", "age")) %>%
  plot() 
ggemmeans(M6a, terms = c("dd_year_avg_lifespan", "age")) %>%
  plot()
ggemmeans(M6a, terms = c("CPUE_Abbo_samesize_avg_lifespan", "distance", "age")) %>%
  plot() 

myp<-ggeffect(M6a, terms = c("BIASmean_avg_lifespan", "age","distance"))
ggplot(myp, aes(x, predicted, colour = group)) +
  geom_line() +
  facet_wrap(~facet)
print(myp, collapse_tables = TRUE)

summary(length_age12_stack$dd_year_avg_lifespan)

# test if extreme warm temp have more (positive) effect on older perch
M6a<-lme(total_length ~ BIASmean_avg_lifespan*distance*age + gear_code + day_of_month +
           dd_year_sum_lifespan*age+
           CPUE_Abbo_samesize_avg_lifespan*age*distance +
           cyprinids_avg_lifespan*age*distance, 
         random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
         na.action = na.omit, method = "REML",data=length_age12_stack)
anova.lme(M6a, type = "marginal", adjustSigma = F) 
rsquared(M6a)
summary(M6a)
plot(M6a)

ggemmeans(M6a, terms = c("dd_year_sum_lifespan", "age")) %>%
  plot()


###### exploring relationship between distance and spp:
# are abbo and cyprinids varying with distance?
plot(length_age12_stack$distance, length_age12_stack$CPUE_Abbo_samesize_avg_lifespan)
plot(length_age12_stack$distance, length_age12_stack$cyprinids_avg_lifespan)

cor.test(length_age12_stack$distance, length_age12_stack$CPUE_Abbo_samesize_avg_lifespan, method ="spearman")
cor.test(length_age12_stack$distance, length_age12_stack$cyprinids_avg_lifespan, method ="spearman")

ggplot(length_age12_stack, aes(x = distance, y = CPUE_Abbo_samesize_avg_lifespan)) +
  geom_point(size=3)+
  geom_smooth(method = "loess")

plot(length_age12_stack$distance, length_age12_stack$CPUE_Abborre_25andabove)


summary(length_age12_stack_f$cyprinids_avg_lifespan)

length_age12_stack$distance_f<-as.factor(length_age12_stack$distance)
# remove NA from CPUE_Abbo_samesize_avg_lifespan:
length_age12_stack_f <- length_age12_stack %>%
  filter(!is.na(CPUE_Abbo_samesize_avg_lifespan))

avg<-tapply(length_age12_stack_f$CPUE_Abborre_25andabove,list(length_age12_stack_f$distance_f),mean)
sdpl<-tapply(length_age12_stack_f$CPUE_Abborre_25andabove,list(length_age12_stack_f$distance_f),sd)
l<-tapply(length_age12_stack_f$CPUE_Abborre_25andabove,list(length_age12_stack_f$distance_f),length)
ci<-sdpl/sqrt(l)
barplot2(avg, beside=T,legend=F,plot.ci=T,ci.l=avg-ci,ci.u=avg+ci, ci.lwd=1,cex.axis=1.5) 

# model with 1 three way interaction:
M1<-lme(total_length ~ BIASmean_avg_lifespan*distance*age + gear_code + day_of_month +
           dd_year_avg_lifespan*age+
           CPUE_Abbo_samesize_avg_lifespan*age + cyprinids_avg_lifespan*age, 
         random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
         na.action = na.omit, method = "REML",data=length_age12_stack)
anova.lme(M1, type = "marginal", adjustSigma = F) 
rsquared(M1)
summary(M1)
plot(M1)

ggemmeans(M1, terms = c("BIASmean_avg_lifespan", "distance", "age")) %>%
  plot() 
ggemmeans(M1, terms = c("cyprinids_avg_lifespan", "age")) %>%
  plot() 
ggemmeans(M1, terms = c("dd_year_avg_lifespan", "age")) %>%
  plot()
ggemmeans(M1, terms = c("CPUE_Abbo_samesize_avg_lifespan", "age")) %>%
  plot() 

myp<-ggeffect(M1, terms = c("BIASmean_avg_lifespan", "age","distance"))
ggplot(myp, aes(x, predicted, colour = group)) +
  geom_line() +
  facet_wrap(~facet)
print(myp, collapse_tables = TRUE)

# the interaction abbo*age doesn't seem very strong. I f i remove it: higher R2!
M1a<-lme(total_length ~ BIASmean_avg_lifespan*distance*age + gear_code + day_of_month +
          dd_year_avg_lifespan*age+
          CPUE_Abbo_samesize_avg_lifespan + cyprinids_avg_lifespan*age, 
        random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
        na.action = na.omit, method = "REML",data=length_age12_stack)
anova.lme(M1a, type = "marginal", adjustSigma = F) 
rsquared(M1a)
summary(M1a)
plot(M1a)

vif(M1a)

ggemmeans(M1a, terms = c("BIASmean_avg_lifespan", "distance", "age")) %>%
  plot() 

# use LRT tests to text significance of terms: all signif
M2<-lme(total_length ~ BIASmean_avg_lifespan*distance*age + gear_code + day_of_month +
          dd_year_avg_lifespan*age+
          CPUE_Abbo_samesize_avg_lifespan*age + cyprinids_avg_lifespan*age, 
        random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
        na.action = na.omit, method = "ML",data=length_age12_stack)
M3<-lme(total_length ~ BIASmean_avg_lifespan*distance+ BIASmean_avg_lifespan*age+distance*age
        +gear_code + day_of_month +
          dd_year_avg_lifespan*age+
          CPUE_Abbo_samesize_avg_lifespan*age + cyprinids_avg_lifespan*age, 
        random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
        na.action = na.omit, method = "ML",data=length_age12_stack)
anova(M2,M3)

M4<-lme(total_length ~ BIASmean_avg_lifespan*distance*age + gear_code + day_of_month +
          dd_year_avg_lifespan*age+
          CPUE_Abbo_samesize_avg_lifespan + cyprinids_avg_lifespan*age, 
        random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
        na.action = na.omit, method = "ML",data=length_age12_stack)
anova(M2,M4)

###### standardized variables: #####

# standardize variables:
length_age12_stack_std <- length_age12_stack %>%
  mutate(across(c(BIASmean_avg_lifespan, distance, age, CPUE_Abbo_samesize_avg_lifespan, 
                  cyprinids_avg_lifespan, day_of_month, dd_year_avg_lifespan), 
                ~ scale(.) %>% as.vector()))

# how many replicates:
summary(length_age12_stack_std$total_length)
summary(length_age12_stack$BIASmean)
summary(length_age12_stack_std$cyprinids_avg_lifespan)
summary(length_age12_stack_std$CPUE_Abbo_samesize_avg_lifespan)

unique(length_age12_stack_std$location)

table(length_age12_stack_std$sub.location, length_age12_stack_std$BIASmean)
# show me where I have NAs
Na_dataset<-length_age12_stack %>%
  filter(is.na(BIASmean)) 
unique(Na_dataset$sub.location)


# best two-way interactions model from above:
M6<-lme(total_length ~ age*BIASmean_avg_lifespan +BIASmean_avg_lifespan*distance + gear_code + day_of_month + 
          age*dd_year_avg_lifespan + #year +
          distance* cyprinids_avg_lifespan +
          age*CPUE_Abbo_samesize_avg_lifespan + age*cyprinids_avg_lifespan, 
        random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
        na.action = na.omit, method = "REML",data=length_age12_stack_std)

anova.lme(M6, type = "marginal", adjustSigma = F) 
rsquared(M6)
summary(M6)
plot(M6)

ggemmeans(M6, terms = c("BIASmean_avg_lifespan", "age")) %>%
  plot() 
ggemmeans(M6, terms = c("dd_year_avg_lifespan", "age")) %>%
  plot()
ggemmeans(M6, terms = c("CPUE_Abbo_samesize_avg_lifespan", "age")) %>%
  plot()
ggemmeans(M6, terms = c("cyprinids_avg_lifespan", "age")) %>%
  plot()
ggemmeans(M6, terms = c("BIASmean_avg_lifespan", "distance")) %>%
  plot() 

# testing 2 three way interactions
M6a<-lme(total_length ~ BIASmean_avg_lifespan*distance*age + gear_code + day_of_month + 
          dd_year_avg_lifespan*age+
          CPUE_Abbo_samesize_avg_lifespan*age + 
          cyprinids_avg_lifespan*age*distance, 
        random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
        na.action = na.omit, method = "REML",data=length_age12_stack_std)
anova.lme(M6a, type = "marginal", adjustSigma = F) 
rsquared(M6a)
summary(M6a)
plot(M6a)

ggemmeans(M6a, terms = c("BIASmean_avg_lifespan", "distance", "age")) %>%
  plot() 
ggemmeans(M6a, terms = c("cyprinids_avg_lifespan", "distance", "age")) %>%
  plot() 
ggemmeans(M6a, terms = c("dd_year_avg_lifespan", "age")) %>%
  plot()


# and 3 three way interactions 
M6b<-lme(total_length ~ BIASmean_avg_lifespan*distance*age + gear_code + day_of_month + 
           dd_year_avg_lifespan*age+
           CPUE_Abbo_samesize_avg_lifespan*age*distance + 
           cyprinids_avg_lifespan*age*distance, 
         random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
         na.action = na.omit, method = "REML",data=length_age12_stack_std)
anova.lme(M6b, type = "marginal", adjustSigma = F) 
rsquared(M6b)
summary(M6b)
plot(M6b)

ggemmeans(M6b, terms = c("BIASmean_avg_lifespan", "distance", "age")) %>%
  plot() 
ggemmeans(M6b, terms = c("cyprinids_avg_lifespan", "distance", "age")) %>%
  plot() 
ggemmeans(M6b, terms = c("CPUE_Abbo_samesize_avg_lifespan", "distance", "age")) %>%
  plot() 
ggemmeans(M6b, terms = c("dd_year_avg_lifespan", "age")) %>%
  plot()

myp<-ggeffect(M6b, terms = c("BIASmean_avg_lifespan", "age","distance"))
ggplot(myp, aes(x, predicted, colour = group)) +
  geom_line() +
  facet_wrap(~facet)
print(myp, collapse_tables = TRUE)


plot(length_age12_stack_std$distance, length_age12_stack_std$CPUE_Abbo_samesize_avg_lifespan)
plot(length_age12_stack_std$distance, length_age12_stack_std$cyprinids_avg_lifespan)

#####comparing models using cross-validated RMSE or MAE:
# I am doing this bc, at least for the model with non standardized variables, the R2 seem to increase slightly despite both F and LRT
# test were significant. May it be a problem of overfitting? Run cross-validation

# Load required libraries
library(nlme)
library(rsample)
library(purrr)
library(yardstick)
library(dplyr)

# Set seed for reproducibility
set.seed(123)

# Remove missing values
data_std <- data.frame(length_age12_stack_std[,c("sub.location", "location", "year", "total_length", "BIASmean_avg_lifespan",
                                                 "distance", "age","gear_code","CPUE_Abbo_samesize_avg_lifespan",
                                                 "cyprinids_avg_lifespan", "day_of_month","dd_year_avg_lifespan")])
data_std_clean <- na.omit(data_std)

# Create 10-fold cross-validation splits
folds <- vfold_cv(data_std_clean, v = 10)

# Define model fitting and prediction function
fit_lme_model <- function(split, formula) {
  train_data <- analysis(split)
  test_data <- assessment(split)
  
  model <- lme(
    fixed = formula,
    random = ~1 | location/sub.location,
    weights = varIdent(form = ~1 | sub.location),
    control = lmc,
    na.action = na.omit,
    method = "REML",
    data = train_data
  )
  
  preds <- predict(model, newdata = test_data, allow.new.levels = TRUE)
  
  tibble(
    truth = test_data$total_length,
    estimate = preds
  )
}

# Define formulas
formula_full <- total_length ~ BIASmean_avg_lifespan * distance * age + gear_code + day_of_month +
  dd_year_avg_lifespan * age + CPUE_Abbo_samesize_avg_lifespan * age + cyprinids_avg_lifespan * age
formula_reduced <- total_length ~ BIASmean_avg_lifespan * distance + BIASmean_avg_lifespan * age + 
  distance * age + gear_code + day_of_month +
  dd_year_avg_lifespan * age + CPUE_Abbo_samesize_avg_lifespan + cyprinids_avg_lifespan * age

# Run cross-validation for full model
library(tidyr)
results_full <- folds %>%
  mutate(metrics = map(splits, ~fit_lme_model(.x, formula_full))) %>%
  unnest(metrics)

# Run cross-validation for reduced model
results_reduced <- folds %>%
  mutate(metrics = map(splits, ~fit_lme_model(.x, formula_reduced))) %>%
  unnest(metrics)

# Compare RMSE and MAE
cat("Full Model:\n")
print(rmse(results_full, truth = truth, estimate = estimate))
print(mae(results_full, truth = truth, estimate = estimate))

cat("\nReduced Model:\n")
print(rmse(results_reduced, truth = truth, estimate = estimate))
print(mae(results_reduced, truth = truth, estimate = estimate))

### similar values. look deeper:

# model with 1 three way interaction
M1<-lme(total_length ~ BIASmean_avg_lifespan*distance*age + gear_code + day_of_month +
          dd_year_avg_lifespan*age+
          CPUE_Abbo_samesize_avg_lifespan*age + cyprinids_avg_lifespan*age, 
        random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
        na.action = na.omit, method = "REML",data=length_age12_stack_std)
anova.lme(M1, type = "marginal", adjustSigma = F) 
rsquared(M1)
summary(M1)
plot(M1)

# model with no three way interaction (but no dist*age)
M1a<-lme(total_length ~ BIASmean_avg_lifespan*distance+BIASmean_avg_lifespan*age + gear_code + day_of_month +
          dd_year_avg_lifespan*age+
          CPUE_Abbo_samesize_avg_lifespan*age + cyprinids_avg_lifespan*age, 
        random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
        na.action = na.omit, method = "REML",data=length_age12_stack_std)
anova.lme(M1a, type = "marginal", adjustSigma = F) 
rsquared(M1a)
summary(M1a)
plot(M1a)

AIC(M1,M1a)

ggemmeans(M1, terms = c("BIASmean_avg_lifespan", "distance", "age")) %>%
  plot() 
ggemmeans(M1, terms = c("BIASmean_avg_lifespan", "distance")) %>%
  plot() 
ggemmeans(M1a, terms = c("BIASmean_avg_lifespan", "distance")) %>%
  plot() 
ggemmeans(M1, terms = c("BIASmean_avg_lifespan", "age")) %>%
  plot() 
ggemmeans(M1a, terms = c("BIASmean_avg_lifespan", "age")) %>%
  plot() 

# Compare predictions directly: Look at the predicted values from both models on the same validation sets.
# Check model coefficients: Are they different between the full and reduced models?
# Consider R² or adjusted R² for more insight.
# Visualize residuals: Plot residuals for both models to see if there's any pattern or difference.


###### check signif using LRT:
M2<-lme(total_length ~ BIASmean_avg_lifespan*distance*age + gear_code + day_of_month +
          dd_year_avg_lifespan*age+
          CPUE_Abbo_samesize_avg_lifespan*age + cyprinids_avg_lifespan*age, 
        random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
        na.action = na.omit, method = "ML",data=length_age12_stack_std)
M3<-lme(total_length ~ BIASmean_avg_lifespan*distance+ BIASmean_avg_lifespan*age+distance*age
        +gear_code + day_of_month +
          dd_year_avg_lifespan*age+
          CPUE_Abbo_samesize_avg_lifespan*age + cyprinids_avg_lifespan*age, 
        random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
        na.action = na.omit, method = "ML",data=length_age12_stack_std)
anova(M2,M3)

M4<-lme(total_length ~ BIASmean_avg_lifespan*distance*age + gear_code + day_of_month +
          dd_year_avg_lifespan +
          CPUE_Abbo_samesize_avg_lifespan*age + cyprinids_avg_lifespan*age, 
        random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
        na.action = na.omit, method = "ML",data=length_age12_stack_std)
anova(M2,M4)

M5<-lme(total_length ~ BIASmean_avg_lifespan*distance*age + gear_code + day_of_month +
          dd_year_avg_lifespan*age+
          CPUE_Abbo_samesize_avg_lifespan + 
          cyprinids_avg_lifespan*age, 
        random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
        na.action = na.omit, method = "ML",data=length_age12_stack_std)
anova(M2,M5)

M6<-lme(total_length ~ BIASmean_avg_lifespan*distance*age + gear_code + day_of_month +
          dd_year_avg_lifespan*age+
          CPUE_Abbo_samesize_avg_lifespan*age + 
          cyprinids_avg_lifespan, 
        random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
        na.action = na.omit, method = "ML",data=length_age12_stack_std)
anova(M2,M6)

M7<-lme(total_length ~ BIASmean_avg_lifespan*distance*age + day_of_month +
          dd_year_avg_lifespan*age+
          CPUE_Abbo_samesize_avg_lifespan*age + cyprinids_avg_lifespan*age, 
        random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
        na.action = na.omit, method = "ML",data=length_age12_stack_std)
anova(M2,M7)

M8<-lme(total_length ~ BIASmean_avg_lifespan*distance*age + gear_code + 
          dd_year_avg_lifespan*age+
          CPUE_Abbo_samesize_avg_lifespan*age + cyprinids_avg_lifespan*age, 
        random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
        na.action = na.omit, method = "ML",data=length_age12_stack_std)
anova(M2,M8)
#####
# FINAL MODEL (with standardized variabbles): two way interactions
#####
M1a<-lme(total_length ~ BIASmean_avg_lifespan*distance+BIASmean_avg_lifespan*age + gear_code + day_of_month +
           dd_year_avg_lifespan*age+
           CPUE_Abbo_samesize_avg_lifespan*age + cyprinids_avg_lifespan*age, 
         random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
         na.action = na.omit, method = "REML",data=length_age12_stack_std)
anova.lme(M1a, type = "marginal", adjustSigma = F) 
rsquared(M1a)
summary(M1a)
summary(M1a)$tTable
plot(M1a)

is.numeric(length_age12_stack_std$age)

##### exploring contribution of single term:####
# Partial (Type II/III) ANOVA: Use ANOVA on your fitted model to get partial R², which quantifies each predictor’s unique contribution.
car::Anova(M1a, type = "II") # doesn't work, maybe bc I have a random factor
#  Partial R² / Semi-partial R²: These give the variance explained by each variable independent of others.
rsq::rsq.partial(M1a) # not supported model
# Hierarchical partitioning: good when predictors are correlated. It decomposes total R² into independent effects and	joint effects
hier.part::hier.part(y, dataframe_of_predictors) # package ‘hier.part’ is not available for this version of R
# Use model selection and sum Akaike weights across models
# to do
# For mixed models (LMMs and GLMMs), the best and most widely accepted methods for assessing the 
# contribution of individual predictors are not based on simple R² changes. Instead.
# partial R2 for mixed models:
library(partR2)
partR2(M1a, partvars = c("BIASmean_avg_lifespan", "age", "dd_year_avg_lifespan")) # only supports merMod objects at the moment
# AIC-based variable importance (model weights)
library(MuMIn)
model_set <- dredge(M1a) # not working with na.omit
importance(model_set)

# Likelihood ratio tests (LRTs) :
M1<-lme(total_length ~ BIASmean_avg_lifespan*distance+BIASmean_avg_lifespan*age + gear_code + day_of_month +
           dd_year_avg_lifespan*age+
           CPUE_Abbo_samesize_avg_lifespan*age + cyprinids_avg_lifespan*age, 
         random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
         na.action = na.omit, method = "ML",data=length_age12_stack_std)
M2<-lme(total_length ~ distance+BIASmean_avg_lifespan*age + gear_code + day_of_month +
           dd_year_avg_lifespan*age+
           CPUE_Abbo_samesize_avg_lifespan*age + cyprinids_avg_lifespan*age, 
         random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
         na.action = na.omit, method = "ML",data=length_age12_stack_std)
# INTERACTION STSP*distance:
anova(M1,M2)
AIC(M1,M2)

devM1 <- -2 * logLik(M1)
devM2 <- -2 * logLik(M2)
(devM2-devM1)/devM2*100
(devM1-devM2)/devM1*100

M3<-lme(total_length ~ BIASmean_avg_lifespan*distance+ gear_code + day_of_month +
          dd_year_avg_lifespan*age+
          CPUE_Abbo_samesize_avg_lifespan*age + cyprinids_avg_lifespan*age, 
        random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
        na.action = na.omit, method = "ML",data=length_age12_stack_std)
# INTERACTION STSP*AgE:
anova(M1,M3)
AIC(M1,M3)

M4<-lme(total_length ~ BIASmean_avg_lifespan*distance+BIASmean_avg_lifespan*age + gear_code + day_of_month +
          dd_year_avg_lifespan+
          CPUE_Abbo_samesize_avg_lifespan*age + cyprinids_avg_lifespan*age, 
        random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
        na.action = na.omit, method = "ML",data=length_age12_stack_std)
# INTERACTION temp*AgE:
anova(M1,M4)
AIC(M1,M4)

M5<-lme(total_length ~ BIASmean_avg_lifespan*distance+BIASmean_avg_lifespan*age + gear_code + day_of_month +
          dd_year_avg_lifespan*age+
          CPUE_Abbo_samesize_avg_lifespan + cyprinids_avg_lifespan*age, 
        random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
        na.action = na.omit, method = "ML",data=length_age12_stack_std)
# INTERACTION conspec*AgE:
anova(M1,M5)
AIC(M1,M5)

M6<-lme(total_length ~ BIASmean_avg_lifespan*distance+BIASmean_avg_lifespan*age + gear_code + day_of_month +
          dd_year_avg_lifespan*age+
          CPUE_Abbo_samesize_avg_lifespan*age + cyprinids_avg_lifespan, 
        random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
        na.action = na.omit, method = "ML",data=length_age12_stack_std)
# INTERACTION cyprinid*AgE:
anova(M1,M6)
AIC(M1,M6)

# removing age from a model where age is only main, not interacting factor:
M7a<-lme(total_length ~ BIASmean_avg_lifespan*distance+BIASmean_avg_lifespan+age + gear_code + day_of_month +
          dd_year_avg_lifespan+
          CPUE_Abbo_samesize_avg_lifespan + cyprinids_avg_lifespan, 
        random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
        na.action = na.omit, method = "ML",data=length_age12_stack_std)
M7<-lme(total_length ~ BIASmean_avg_lifespan*distance+BIASmean_avg_lifespan + gear_code + day_of_month +
          dd_year_avg_lifespan+
          CPUE_Abbo_samesize_avg_lifespan + cyprinids_avg_lifespan, 
        random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
        na.action = na.omit, method = "ML",data=length_age12_stack_std)
#AIC(M1,M7)
anova(M7a,M7)
AIC(M7a,M7)

# removing stsp from a model where stsp is only main, not interacting factor:
# create a dataset without NA in stsp:
length_age12_stack_std_stspNA<-length_age12_stack_std[!is.na(length_age12_stack_std$BIASmean_avg_lifespan),]

M8a<-lme(total_length ~ BIASmean_avg_lifespan+distance+age + gear_code + day_of_month +
          dd_year_avg_lifespan*age+
          CPUE_Abbo_samesize_avg_lifespan*age + cyprinids_avg_lifespan*age, 
        random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
        na.action = na.omit, method = "ML",data=length_age12_stack_std_stspNA)
M8<-lme(total_length ~ distance+age + gear_code + day_of_month +
          dd_year_avg_lifespan*age+
          CPUE_Abbo_samesize_avg_lifespan*age + cyprinids_avg_lifespan*age, 
        random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
        na.action = na.omit, method = "ML",data=length_age12_stack_std_stspNA)
#AIC(M1,M8)
anova(M8a,M8)
AIC(M8a,M8)

# removing temp from a model where temp is only main, not interacting factor:
M9a<-lme(total_length ~ BIASmean_avg_lifespan*distance+BIASmean_avg_lifespan*age + gear_code + day_of_month +
          dd_year_avg_lifespan+
          CPUE_Abbo_samesize_avg_lifespan*age + cyprinids_avg_lifespan*age, 
        random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
        na.action = na.omit, method = "ML",data=length_age12_stack_std)
M9<-lme(total_length ~ BIASmean_avg_lifespan*distance+BIASmean_avg_lifespan*age + gear_code + day_of_month +
          CPUE_Abbo_samesize_avg_lifespan*age + cyprinids_avg_lifespan*age, 
        random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
        na.action = na.omit, method = "ML",data=length_age12_stack_std)
#AIC(M1,M9)
anova(M9a,M9)
AIC(M9a,M9)

# removing conspec from a model where consp is only main, not interacting factor:
M10a<-lme(total_length ~ BIASmean_avg_lifespan*distance+BIASmean_avg_lifespan*age + gear_code + day_of_month +
          dd_year_avg_lifespan*age+
          CPUE_Abbo_samesize_avg_lifespan + cyprinids_avg_lifespan*age, 
        random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
        na.action = na.omit, method = "ML",data=length_age12_stack_std)
M10<-lme(total_length ~ BIASmean_avg_lifespan*distance+BIASmean_avg_lifespan*age + gear_code + day_of_month +
          dd_year_avg_lifespan*age+
          cyprinids_avg_lifespan*age, 
        random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
        na.action = na.omit, method = "ML",data=length_age12_stack_std)
anova(M10a,M10)
AIC(M10a,M10)

# removing cyprin from a model where cyprin is only main, not interacting factor:
M11a<-lme(total_length ~ BIASmean_avg_lifespan*distance+BIASmean_avg_lifespan*age + gear_code + day_of_month +
          dd_year_avg_lifespan*age+
          CPUE_Abbo_samesize_avg_lifespan*age + cyprinids_avg_lifespan, 
        random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
        na.action = na.omit, method = "ML",data=length_age12_stack_std)
M11<-lme(total_length ~ BIASmean_avg_lifespan*distance+BIASmean_avg_lifespan*age + gear_code + day_of_month +
          dd_year_avg_lifespan*age+
          CPUE_Abbo_samesize_avg_lifespan*age, 
        random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
        na.action = na.omit, method = "ML",data=length_age12_stack_std)
AIC(M11a,M11)
anova(M11a,M11)

# removing distance from a model where distance is only main, not interacting factor:
M12a<-lme(total_length ~ distance+BIASmean_avg_lifespan*age + gear_code + day_of_month +
          dd_year_avg_lifespan*age+
          CPUE_Abbo_samesize_avg_lifespan*age + cyprinids_avg_lifespan*age, 
        random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
        na.action = na.omit, method = "ML",data=length_age12_stack_std)
M12<-lme(total_length ~ BIASmean_avg_lifespan*age + gear_code + day_of_month +
          dd_year_avg_lifespan*age+
          CPUE_Abbo_samesize_avg_lifespan*age + cyprinids_avg_lifespan*age, 
        random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
        na.action = na.omit, method = "ML",data=length_age12_stack_std)
AIC(M12a,M12)
anova(M12a,M12)

#####
# validation:
E <- resid(M1a, type = "normalized")
Fit <- fitted(M1a)

op <- par(mfrow = c(1, 2)) 
plot(x = Fit,y = E,xlab = "Fitted values", ylab = "Residuals",main = "Residuals versus fitted values") 
#identify(Fit, E)  # The identify command allows us to identify the observation with the large residual.
hist(E, nclass = 15,main = "Histogram of residuals", xlab = "Residuals") 


# intraclass correlation is σα2/ (σα2 + σε2):
9.651484 /(9.651484 +19.89818)

# export results in excel
anovaM1a<-anova.lme(M1a, type = "marginal", adjustSigma = F) 
write.xlsx(anovaM1a, file="G:/My Drive/anovaM1a.xlsx",
           sheetName = "", colNames = TRUE, rowNames = TRUE, append = F)
summaryM1a<-summary(M1a)$tTable
write.xlsx(summaryM1a, file="G:/My Drive/summaryM1a.xlsx",
           sheetName = "", colNames = TRUE, rowNames = TRUE, append = F)

# plots:
ggemmeans(M1a, terms = c("BIASmean_avg_lifespan", "age")) %>%
  plot() 
ggemmeans(M1a, terms = c("dd_year_avg_lifespan", "age")) %>%
  plot()
ggemmeans(M1a, terms = c("CPUE_Abbo_samesize_avg_lifespan", "age")) %>%
  plot()
ggemmeans(M1a, terms = c("cyprinids_avg_lifespan", "age")) %>%
  plot()
ggemmeans(M1a, terms = c("BIASmean_avg_lifespan", "distance")) %>%
  plot() 
ggemmeans(M1a, terms = c("gear_code")) %>%
  plot() 
ggemmeans(M1a, terms = c("day_of_month")) %>%
  plot()

quantile(length_age12_stack$distance, probs = c(0.10, 0.25, 0.5, 0.75,0.90))
quantile(length_age12_stack_std$distance, probs = c(0.10, 0.25, 0.5, 0.75,0.90))
mean(length_age12_stack_std$distance)
sd(length_age12_stack_std$distance)
mean(length_age12_stack$distance)
sd(length_age12_stack$distance)
13331-895
25768-13331
summary(length_age12_stack$distance)

# default colors:
ggemmeans(M1a, terms = c("BIASmean_avg_lifespan", "age")) %>%
  plot() 


##### NICE FIG FOR PRINTING####
dev.off()
tiff(filename = "G:/My Drive/FORCE_Analyses//Fig.tiff",
     units="in", width=8, height=4, res=600)
# change the colors:
gg_data <- ggemmeans(M1a, terms = c("BIASmean_avg_lifespan", "age"))
ggplot(gg_data, aes(x = x, y = predicted, color = group)) +
  geom_line(size = 1) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high, fill = group), alpha = 0.2, color = NA) +
  labs(
    x = "Stickleback density",
    y = "Total length",
    color = "Age",
    fill = "Age"
  ) +
  scale_color_manual(values = c("orange","green", "red", "blue" )) + # change colors here
  scale_fill_manual(values = c("orange","green", "red", "blue")) + # change colors here
  theme_minimal() +
  theme(
    legend.position = "right",
    text = element_text(size = 15)
  )

gg_data <- ggemmeans(M1a, terms = c("dd_year_avg_lifespan", "age"))
ggplot(gg_data, aes(x = x, y = predicted, color = group)) +
  geom_line(size = 1) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high, fill = group), alpha = 0.2, color = NA) +
  labs(
    x = "Year DD",
    y = "Total length",
    color = "Age",
    fill = "Age"
  ) +
  scale_color_manual(values = c("orange","green", "red", "blue" )) + # change colors here
  scale_fill_manual(values = c("orange","green", "red", "blue")) + # change colors here
  theme_minimal() +
  theme(
    legend.position = "right",
    text = element_text(size = 15)
  )

gg_data <- ggemmeans(M1a, terms = c("cyprinids_avg_lifespan", "age"))
ggplot(gg_data, aes(x = x, y = predicted, color = group)) +
  geom_line(size = 1) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high, fill = group), alpha = 0.2, color = NA) +
  labs(
    x = "Cyprinids CPUE",
    y = "Total length",
    color = "Age",
    fill = "Age"
  ) +
  scale_color_manual(values = c("orange","green", "red", "blue" )) + # change colors here
  scale_fill_manual(values = c("orange","green", "red", "blue")) + # change colors here
  theme_minimal() +
  theme(
    legend.position = "right",
    text = element_text(size = 15)
  )

gg_data <- ggemmeans(M1a, terms = c("CPUE_Abbo_samesize_avg_lifespan", "age"))
ggplot(gg_data, aes(x = x, y = predicted, color = group)) +
  geom_line(size = 1) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high, fill = group), alpha = 0.2, color = NA) +
  labs(
    x = "Conspecific of similar size CPUE",
    y = "Total length",
    color = "Age",
    fill = "Age"
  ) +
  scale_color_manual(values = c("orange","green", "red", "blue" )) + # change colors here
  scale_fill_manual(values = c("orange","green", "red", "blue")) + # change colors here
  theme_minimal() +
  theme(
    legend.position = "right",
    text = element_text(size = 15)
  )

tiff(filename = "G:/My Drive/FORCE_Analyses//Fig.tiff",
     units="in", width=7, height=4, res=600)
gg_data <- ggemmeans(M1a, terms = c("BIASmean_avg_lifespan", "distance"))
ggplot(gg_data, aes(x = x, y = predicted, color = group)) +
  geom_line(size = 1) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high, fill = group), alpha = 0.2, color = NA) +
  labs(
    x = "Distance from open sea",
    y = "Total length",
    color = "Distance",
    fill = "Distance"
  ) +
  scale_color_manual(values = c("purple","violet", "pink" )) + # change colors here
  scale_fill_manual(values = c("purple","violet", "pink")) + # change colors here
  theme_minimal() +
  theme(
    legend.position = "right",
    text = element_text(size = 15)
  )

# check predictions:
ggemmeans(M1a, terms = c("BIASmean_avg_lifespan", "age")) %>%
  print(n = Inf)
249.07-292.27
(249.07-292.27)/249.07*100
# in terms of volume: where W =a*L^b, with a= 0.01 and b=3 for cm, but this is mm, so a = 0.00001
(0.00001*249.07^3-0.00001*292.27^3)/(0.00001*249.07^3)*100
# ho need however to retain 0.00001 in the above equation

196.48-174.20
(196.48-174.20)/174.20
(0.00001*196.48^3-0.00001*174.20^3)/(0.00001*174.20^3)*100

summary(length_age12_stack_std$BIASmean_avg_lifespan)
sd(length_age12_stack$BIASmean_avg_lifespan, na.rm = T)
0.6525926*6

ggemmeans(M1a, terms = c("dd_year_avg_lifespan", "age")) %>%
  print(n = Inf)
# validating with real data:
ggplot(length_age12_stack, aes(x = dd_year_avg_lifespan, y = total_length, color = age)) +
  geom_point(size = 1)+
  facet_wrap(~age)
summary(length_age12_stack$dd_year_avg_lifespan)

length_age12_stack %>% 
  filter(age==2) %>% 
  summarise(max=max(dd_year_avg_lifespan ,na.rm=TRUE)) # 750

# make prediction for high value of DD
dd_year_avg_lifespan_NA<-na.omit(length_age12_stack$dd_year_avg_lifespan)
mean(dd_year_avg_lifespan_NA)
sd(dd_year_avg_lifespan_NA)
2*101.6954+520.7313
3*101.6954+520.7313 
2.5*101.6954+520.7313 
# for values of DD of 724, the model predict length of 259 for age 5 and 215 for age 2
# for values pf DD of 826, the model predict length of 256 for age 5 and 233 for age 2 
# for values of DD of 775, the model predict length of 257 for age 5 and 224 for age 2
# for values of DD of 750, the model predict length of 258 for age 5 and 220 for age 2
(232.97-122.63)/122.63*100 # 90% increase in length for age two over the temp range
(271.24-256.22)/271.24*100 # 6% reduction in length for age five over the temp range
# in terms of biomass:
(232.97^3-122.63^3)/122.63^3*100 # 586% increase in volume for age two over the temp range
(271.24^3-256.22^3)/271.24^3*100 # 16% reduction in volume for age five over the temp range
(0.00001*232.97^3-0.00001*122.63^3)/(0.00001*122.63^3)*100


ggemmeans(M1a, terms = c("CPUE_Abbo_samesize_avg_lifespan", "age")) %>%
  print(n = Inf)
205.05 -302.23 
136.26-211.84
summary(length_age12_stack$CPUE_Abbo_samesize_avg_lifespan)
(302.23-205.05)/302.23
(211.84-136.26)/211.84
# in terms of volume:
(302.23^3-205.05^3)/302.23^3
(211.84^3-136.26^3)/211.84^3
# difference in grams, where W = 0.00001 * L_mm**3
0.00001*97.18**3
0.00001*75.58**3

ggemmeans(M1a, terms = c("cyprinids_avg_lifespan", "age")) %>%
  print(n = Inf)
(187.33 -170.35)/187.33*100
(276.54-256.25)/256.25*100
# in terms of volume:
(187.33^3 -170.35^3)/187.33^3*100
(276.54^3-256.25^3)/256.25^3*100

ggemmeans(M1a, terms = c("BIASmean_avg_lifespan", "distance")) %>%
  print(n = Inf)
(229.95-212.01)/ 212.01*100
(184.86 -225.10)/184.86*100
# # in terms of volume:
(229.95^3-212.01^3)/ 212.01^3*100
(184.86^3 -225.10^3)/184.86^3*100

# is it that we always have lots of stsp in exposed area?
plot(length_age12_stack$distance, length_age12_stack$BIASmean_avg_lifespan)


ggemmeans(M1a, terms = c("gear_code"))
ggemmeans(M1a, terms = c("day_of_month"))%>%
  print(n = Inf)

# mean and SD used for starndardization of variables:

length_age12_stack %>%
  summarise(
    mean_distance = mean(distance, na.rm = TRUE),
    sd_distance   = sd(distance, na.rm = TRUE)
  )


BIASmean_avg_lifespan_NA<-na.omit(length_age12_stack$BIASmean_avg_lifespan)
mean(BIASmean_avg_lifespan_NA)
sd(BIASmean_avg_lifespan_NA)

distancen_NA<-na.omit(length_age12_stack$distance)
mean(distancen_NA)
sd(distancen_NA)

age_NA<-na.omit(length_age12_stack$age)
mean(age_NA)
sd(age_NA)

day_of_month_NA<-na.omit(length_age12_stack$day_of_month)
mean(day_of_month_NA)
sd(day_of_month_NA)

dd_year_avg_lifespan_NA<-na.omit(length_age12_stack$dd_year_avg_lifespan)
mean(dd_year_avg_lifespan_NA)
sd(dd_year_avg_lifespan_NA)

CPUE_Abbo_samesize_avg_lifespan_NA<-na.omit(length_age12_stack$CPUE_Abbo_samesize_avg_lifespan)
mean(CPUE_Abbo_samesize_avg_lifespan_NA)
sd(CPUE_Abbo_samesize_avg_lifespan_NA)

cyprinids_avg_lifespan_NA<-na.omit(length_age12_stack$cyprinids_avg_lifespan)
mean(cyprinids_avg_lifespan_NA)
sd(cyprinids_avg_lifespan_NA)

# check model fit when using different temp variables:temp_year_avg_lifespan,temp_summer_avg_lifespan,temp_winter_avg_lifespan,
# dd_year_avg_lifespan, n_days_exceeding_10_year_avg_lifespan, first_day_exceeding_10_julian_avg_lifespan.
# that is: (i) the year degree days (DD, the integral of time above a certain temperature threshold) above 10°C,
# (ii) the average annual temperature, (iii) the average summer temperature, (iv) the average winter temperature, 
# (v) the number of days with temperature exceeding 10°C, and (vi) the Julian day of the first observation of 10°C.
M1a<-lme(total_length ~ BIASmean_avg_lifespan*distance+BIASmean_avg_lifespan*age + gear_code + day_of_month +
           dd_year_avg_lifespan*age+
           CPUE_Abbo_samesize_avg_lifespan*age + cyprinids_avg_lifespan*age, 
         random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
         na.action = na.omit, method = "REML",data=length_age12_stack_std)
rsquared(M1a)
anova.lme(M1a, type = "marginal", adjustSigma = F) 

M1b<-lme(total_length ~ BIASmean_avg_lifespan*distance+BIASmean_avg_lifespan*age + gear_code + day_of_month + 
           temp_year_avg_lifespan*age+            CPUE_Abbo_samesize_avg_lifespan*age + cyprinids_avg_lifespan*age, 
         random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,      
         na.action = na.omit, method = "REML",data=length_age12_stack_std)
rsquared(M1b)
anova.lme(M1b, type = "marginal", adjustSigma = F) 

M1c<-lme(total_length ~ BIASmean_avg_lifespan*distance+BIASmean_avg_lifespan*age + gear_code + day_of_month +  
           temp_summer_avg_lifespan*age+           CPUE_Abbo_samesize_avg_lifespan*age + cyprinids_avg_lifespan*age,
         random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,      
         na.action = na.omit, method = "REML",data=length_age12_stack_std)
rsquared(M1c)
anova.lme(M1c, type = "marginal", adjustSigma = F) 

M1d<-lme(total_length ~ BIASmean_avg_lifespan*distance+BIASmean_avg_lifespan*age + gear_code + day_of_month + 
           temp_winter_avg_lifespan*age+           CPUE_Abbo_samesize_avg_lifespan*age + cyprinids_avg_lifespan*age,    
         random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,       
         na.action = na.omit, method = "REML",data=length_age12_stack_std)
rsquared(M1d)
anova.lme(M1d, type = "marginal", adjustSigma = F) 

M1e<-lme(total_length ~ BIASmean_avg_lifespan*distance+BIASmean_avg_lifespan*age + gear_code + day_of_month +    
           first_day_exceeding_10_julian_avg_lifespan*age+           CPUE_Abbo_samesize_avg_lifespan*age + 
           cyprinids_avg_lifespan*age,          random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), 
         control = lmc,         na.action = na.omit, method = "REML",data=length_age12_stack_std)
rsquared(M1e)
anova.lme(M1e, type = "marginal", adjustSigma = F) 

M1f<-lme(total_length ~ BIASmean_avg_lifespan*distance+BIASmean_avg_lifespan*age + gear_code + day_of_month +    
           n_days_exceeding_10_year_avg_lifespan*age+           CPUE_Abbo_samesize_avg_lifespan*age + 
           cyprinids_avg_lifespan*age,          random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), 
         control = lmc,         na.action = na.omit, method = "REML",data=length_age12_stack_std)
rsquared(M1f)
anova.lme(M1f, type = "marginal", adjustSigma = F) 

AIC(M1a,M1b,M1c,M1d,M1e,M1f)
AICc(M1a,M1b,M1c,M1d,M1e,M1f)



# check signif using LRT
M1b<-lme(total_length ~ distance+BIASmean_avg_lifespan*age + gear_code + day_of_month +
           dd_year_avg_lifespan*age+
           CPUE_Abbo_samesize_avg_lifespan*age + cyprinids_avg_lifespan*age, 
         random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
         na.action = na.omit, method = "REML",data=length_age12_stack_std)
M1c<-lme(total_length ~ BIASmean_avg_lifespan*distance + gear_code + day_of_month +
           dd_year_avg_lifespan*age+
           CPUE_Abbo_samesize_avg_lifespan*age + cyprinids_avg_lifespan*age, 
         random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
         na.action = na.omit, method = "REML",data=length_age12_stack_std)

M1d<-lme(total_length ~ BIASmean_avg_lifespan*distance+BIASmean_avg_lifespan*age + gear_code + day_of_month +
           dd_year_avg_lifespan+
           CPUE_Abbo_samesize_avg_lifespan*age + cyprinids_avg_lifespan*age, 
         random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
         na.action = na.omit, method = "REML",data=length_age12_stack_std)
M1e<-lme(total_length ~ BIASmean_avg_lifespan*distance+BIASmean_avg_lifespan*age + gear_code + day_of_month +
           dd_year_avg_lifespan*age+
           CPUE_Abbo_samesize_avg_lifespan+cyprinids_avg_lifespan*age, 
         random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
         na.action = na.omit, method = "REML",data=length_age12_stack_std)
M1f<-lme(total_length ~ BIASmean_avg_lifespan*distance+BIASmean_avg_lifespan*age + gear_code + day_of_month +
           dd_year_avg_lifespan*age+
           CPUE_Abbo_samesize_avg_lifespan*age+cyprinids_avg_lifespan,
         random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
         na.action = na.omit, method = "REML",data=length_age12_stack_std)

rsquared(M1a)
rsquared(M1b)
rsquared(M1c)
rsquared(M1d)
rsquared(M1e)
rsquared(M1f)

AIC(M1,M1a,M1b,M1c,M1d,M1e,M1f)

plot(M1a)
plot(M1b)
plot(M1c)
plot(M1d)
plot(M1e)
plot(M1f)

# if I remove distance
M1g<-lme(total_length ~ BIASmean_avg_lifespan*age + gear_code + day_of_month +
           dd_year_avg_lifespan*age+
           CPUE_Abbo_samesize_avg_lifespan*age + cyprinids_avg_lifespan*age, 
         random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
         na.action = na.omit, method = "REML",data=length_age12_stack_std)
rsquared(M1g)

# If I delete distance, are cyprinids gaining more explanatory power 
# (meaning that distance affect the amount of cyprinids)?
anova.lme(M1g, type = "marginal", adjustSigma = F)
M1gg<-lme(total_length ~ BIASmean_avg_lifespan*age + gear_code + day_of_month +
           dd_year_avg_lifespan*age+
           CPUE_Abbo_samesize_avg_lifespan*age, 
         random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
         na.action = na.omit, method = "REML",data=length_age12_stack_std)
rsquared(M1gg)


# if I remove stsp
M1h<-lme(total_length ~ distance+ gear_code + day_of_month +
           dd_year_avg_lifespan*age+
           CPUE_Abbo_samesize_avg_lifespan*age + cyprinids_avg_lifespan*age, 
         random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
         na.action = na.omit, method = "REML",data=length_age12_stack_std)

# if I remove temp
M1i<-lme(total_length ~ distance+BIASmean_avg_lifespan*age + gear_code + day_of_month +
           CPUE_Abbo_samesize_avg_lifespan*age + cyprinids_avg_lifespan*age, 
         random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
         na.action = na.omit, method = "REML",data=length_age12_stack_std)

# if I remove abbo
M1l<-lme(total_length ~ distance+BIASmean_avg_lifespan*age + gear_code + day_of_month +
           dd_year_avg_lifespan*age+
           cyprinids_avg_lifespan*age, 
         random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
         na.action = na.omit, method = "REML",data=length_age12_stack_std)
# if I remove cypr
M1m<-lme(total_length ~ distance+BIASmean_avg_lifespan*age + gear_code + day_of_month +
           dd_year_avg_lifespan*age+
           CPUE_Abbo_samesize_avg_lifespan*age, 
         random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
         na.action = na.omit, method = "REML",data=length_age12_stack_std)
# if I remove gear code
M1n<-lme(total_length ~ distance+BIASmean_avg_lifespan*age + day_of_month +
           dd_year_avg_lifespan*age+
           CPUE_Abbo_samesize_avg_lifespan*age + cyprinids_avg_lifespan*age, 
         random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
         na.action = na.omit, method = "REML",data=length_age12_stack_std)
# if I remove  day
M1o<-lme(total_length ~ distance+BIASmean_avg_lifespan*age + gear_code + 
           dd_year_avg_lifespan*age+
           CPUE_Abbo_samesize_avg_lifespan*age + cyprinids_avg_lifespan*age, 
         random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
         na.action = na.omit, method = "REML",data=length_age12_stack_std)

rsquared(M1b)
rsquared(M1g)
rsquared(M1h)
rsquared(M1i)
rsquared(M1l)
rsquared(M1m)
rsquared(M1n)
rsquared(M1o)

# check outliers:
dotchart(length_age12_stack_std$BIASmean_avg_lifespan) # ok
dotchart(length_age12_stack_std$distance)
dotchart(length_age12_stack_std$dd_year_avg_lifespan)
dotchart(length_age12_stack_std$CPUE_Abbo_samesize_avg_lifespan)
dotchart(length_age12_stack_std$cyprinids_avg_lifespan)
dotchart(length_age12_stack_std$distance)


# remove outliers, i.e. all values above 3 for the predictors: 400 obs less
length_age12_stack_std_outliers <- length_age12_stack_std %>%
  filter(BIASmean_avg_lifespan < 3, distance < 3, dd_year_avg_lifespan < 3,
         CPUE_Abbo_samesize_avg_lifespan < 3, cyprinids_avg_lifespan < 3)

M1_out<-lme(total_length ~ BIASmean_avg_lifespan*distance*age + gear_code + day_of_month +
          dd_year_avg_lifespan*age+
          CPUE_Abbo_samesize_avg_lifespan*age + cyprinids_avg_lifespan*age, 
        random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
        na.action = na.omit, method = "REML",data=length_age12_stack_std_outliers)
anova.lme(M1_out, type = "marginal", adjustSigma = F) 
rsquared(M1_out)
summary(M1_out)
plot(M1_out)

# after looking at all R2, model that could be the most conservative:
M<-lme(total_length ~ distance+BIASmean_avg_lifespan+age + gear_code + 
           dd_year_avg_lifespan+
           CPUE_Abbo_samesize_avg_lifespan, 
         random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
         na.action = na.omit, method = "REML",data=length_age12_stack_std)
anova(M)
rsquared(M)
summary(M)
plot(M)



##### validation of best model ####

# checking R2 if I drop age and its interactions from the model:
M1<-lme(total_length ~ BIASmean_avg_lifespan*distance+BIASmean_avg_lifespan + gear_code + day_of_month +
          dd_year_avg_lifespan+
          CPUE_Abbo_samesize_avg_lifespan + cyprinids_avg_lifespan, 
        random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
        na.action = na.omit, method = "REML",data=length_age12_stack_std)
anova.lme(M1, type = "marginal", adjustSigma = F) 
rsquared(M1)

##### Testing non linear effect (after reviewer asked) ####

### using polynomial terms: polynomials of degree 2
M1a_poly<-lme(total_length ~ BIASmean_avg_lifespan*distance+BIASmean_avg_lifespan*age + gear_code + day_of_month +
           poly(dd_year_avg_lifespan, 2, raw = TRUE)*age +
           poly(CPUE_Abbo_samesize_avg_lifespan, 2, raw = TRUE)*age +
           cyprinids_avg_lifespan*age, 
         random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
         na.action = na.omit, method = "REML",data=length_age12_stack_std)
anova.lme(M1a_poly, type = "marginal", adjustSigma = F) 
rsquared(M1a_poly)
summary(M1a_poly)
summary(M1a_poly)$tTable
plot(M1a_poly)
AIC(M1a, M1a_poly)
#####
# why Warning message:In AIC.default(M1a_poly, M1b_poly) :models are not all fitted to the same number of observations
# maybe the poly model exclude more values than the other?
nobs(M1a)
nobs(M1a_poly)
length(M1a$data$total_length)
length(M1a_poly$data$total_length)
length(resid(M1a))
length(resid(M1a_poly))
# To identify the exact rows excluded:
rows1 <- as.numeric(rownames(model.frame(M1a)))
rows2 <- as.numeric(rownames(model.frame(M1a_poly)))
setdiff(rows1, rows2)

summary(length_age12_stack_std$dd_year_avg_lifespan)
summary(length_age12_stack_std$CPUE_Abbo_samesize_avg_lifespan)
sum(!is.finite(length_age12_stack_std$dd_year_avg_lifespan))
sum(!is.finite(length_age12_stack_std$CPUE_Abbo_samesize_avg_lifespan))

logLik(M1a)
logLik(M1a_poly)
attributes(logLik(M1a))
attributes(logLik(M1a_poly))

attr(logLik(M1a), "nall")
attr(logLik(M1a_poly), "nall")
# here is the difference: but only 4 obs
# The warning from AIC.default() is based on the the logLik attributes, not necessarily on the residual length.
attr(logLik(M1a), "nobs")
attr(logLik(M1a_poly), "nobs")
#####
# compare the fixed str with ML, not REML!
M1a_ml <- update(M1a, method = "ML")
M1a_poly_ml <- update(M1a_poly, method = "ML")

AIC(M1a_ml, M1a_poly_ml)
anova(M1a_ml, M1a_poly_ml)

ggemmeans(M1a_poly, terms = c("BIASmean_avg_lifespan", "age")) %>%
  plot() 
ggemmeans(M1a_poly, terms = c("BIASmean_avg_lifespan[all]", "age")) %>%
  plot() 
ggemmeans(M1a_poly, terms = c("dd_year_avg_lifespan[all]", "age")) %>%
  plot()
ggemmeans(M1a_poly, terms = c("CPUE_Abbo_samesize_avg_lifespan[all]", "age")) %>%
  plot()
ggemmeans(M1a_poly, terms = c("cyprinids_avg_lifespan", "age")) %>%
  plot()
ggemmeans(M1a_poly, terms = c("BIASmean_avg_lifespan", "distance")) %>%
  plot() 
ggemmeans(M1a_poly, terms = c("gear_code")) %>%
  plot() 
ggemmeans(M1a_poly, terms = c("day_of_month")) %>%
  plot()

## if I only have temp as poly:
M1b_poly<-lme(total_length ~ BIASmean_avg_lifespan*distance+BIASmean_avg_lifespan*age + gear_code + day_of_month +
                poly(dd_year_avg_lifespan, 2, raw = TRUE)*age +
                CPUE_Abbo_samesize_avg_lifespan*age +
                cyprinids_avg_lifespan*age, 
              random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
              na.action = na.omit, method = "REML",data=length_age12_stack_std)
anova.lme(M1b_poly, type = "marginal", adjustSigma = F) 
rsquared(M1b_poly)
summary(M1b_poly)
summary(M1b_poly)$tTable
plot(M1b_poly)
AIC(M1a_poly,M1b_poly)
##### FINAL model with quadratic term - after reviewer ####
# with interaction for both linear and quadratic term: is the same
# This model allows both: the slope of temperature to differ among ages, and 
# the curvature of temperature to differ among ages
M1c_poly<-lme(total_length ~ (dd_year_avg_lifespan + I(dd_year_avg_lifespan^2))*age+
                BIASmean_avg_lifespan*distance+BIASmean_avg_lifespan*age + gear_code + day_of_month +
                CPUE_Abbo_samesize_avg_lifespan*age +
                cyprinids_avg_lifespan*age, 
              random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
              na.action = na.omit, method = "REML",data=length_age12_stack_std)
anova.lme(M1c_poly, type = "marginal", adjustSigma = F) 
rsquared(M1c_poly)
summary(M1c_poly)
summary(M1c_poly)$tTable
AIC(M1b_poly,M1c_poly) # same
AIC(M1a,M1c_poly) # better than the model with linear terms
222659-222906.0
# intraclass correlation is σα2/ (σα2 + σε2):
10.88191  /(10.88191  +20.20816)

cor.test(length_age12_stack$distance,length_age12_stack$CPUE_Abbo_samesize_avg_lifespan, method = "spearman")
  
# export results in excel
anovaM1a<-anova.lme(M1c_poly, type = "marginal", adjustSigma = F) 
write.xlsx(anovaM1a, file="G:/My Drive/anovaM1a.xlsx",
           sheetName = "", colNames = TRUE, rowNames = TRUE, append = F)
summaryM1a<-summary(M1c_poly)$tTable
write.xlsx(summaryM1a, file="G:/My Drive/summaryM1a.xlsx",
           sheetName = "", colNames = TRUE, rowNames = TRUE, append = F)


ggemmeans(M1c_poly, terms = c("dd_year_avg_lifespan[all]", "age")) %>%
  plot()

# validation:
E <- resid(M1c_poly, type = "normalized")
Fit <- fitted(M1c_poly)
op <- par(mfrow = c(1, 2)) 
#op <- par(mfrow = c(3, 2)) 
plot(x = Fit,y = E,
     xlab = "Fitted values", ylab = "Residuals",main = "Residuals versus fitted values")
#abline(h = 0, lty = 2)
#lines(lowess(fitted(M1c_poly),
#             resid(M1c_poly,type = "normalized")), col = "red",lwd = 2)
hist(E, nclass = 15,main = "Histogram of residuals", xlab = "Residuals") 

op <- par(mfrow = c(2, 2)) 
# res vs temp
used <- na.omit(length_age12_stack_std[, c(
  "total_length",
  "dd_year_avg_lifespan",
  "age",
  "BIASmean_avg_lifespan",
  "distance",
  "gear_code",
  "day_of_month",
  "CPUE_Abbo_samesize_avg_lifespan",
  "cyprinids_avg_lifespan",
  "location",
  "sub.location"
)])
plot(used$dd_year_avg_lifespan,
     resid(M1c_poly), xlab = "Year DD", ylab = "Residuals")
lines(lowess(used$dd_year_avg_lifespan,
             resid(M1c_poly)),
      col = "red",
      lwd = 2)
abline(h = 0, lty = 2)
# check also for the otehr predictors:
plot(used$CPUE_Abbo_samesize_avg_lifespan,
     resid(M1c_poly),xlab = "Conspecific of similar size CPUE", ylab = "Residuals")
lines(lowess(used$dd_year_avg_lifespan,
             resid(M1c_poly)),
      col = "red",
      lwd = 2)
abline(h = 0, lty = 2)

plot(used$BIASmean_avg_lifespan,
     resid(M1c_poly),xlab = "Stickleback density", ylab = "Residuals")
lines(lowess(used$dd_year_avg_lifespan,
             resid(M1c_poly)),
      col = "red",
      lwd = 2)
abline(h = 0, lty = 2)

plot(used$cyprinids_avg_lifespan,
     resid(M1c_poly),xlab = "Cyprinids CPUE", ylab = "Residuals")
lines(lowess(used$dd_year_avg_lifespan,
             resid(M1c_poly)),
      col = "red",
      lwd = 2)
abline(h = 0, lty = 2)

# compare with residaul patterns from linear model:
plot(M1a)
plot(fitted(M1a),
     resid(M1a))
abline(h = 0, lty = 2)
used_1a <- na.omit(length_age12_stack_std[, c(
  "total_length",
  "dd_year_avg_lifespan",
  "age",
  "BIASmean_avg_lifespan",
  "distance",
  "gear_code",
  "day_of_month",
  "CPUE_Abbo_samesize_avg_lifespan",
  "cyprinids_avg_lifespan",
  "location",
  "sub.location"
)])
plot(used_1a$dd_year_avg_lifespan,
     resid(M1a))
lines(lowess(used_1a$dd_year_avg_lifespan,
             resid(M1a)),
      col = "red",
      lwd = 2)
abline(h = 0, lty = 2)


# NICE FIG FOR PRINTING
dev.off()
tiff(filename = "C:/RprojectsSerena/FORCE_Analyses//Fig.tiff",
     units="in", width=8, height=4, res=600)
# change the colors:
gg_data <- ggemmeans(M1c_poly, terms = c("BIASmean_avg_lifespan", "age"))
ggplot(gg_data, aes(x = x, y = predicted, color = group)) +
  geom_line(size = 1) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high, fill = group), alpha = 0.2, color = NA) +
  labs(
    x = "Stickleback density",
    y = "Total length",
    color = "Age",
    fill = "Age"
  ) +
  scale_color_manual(values = c("orange","green", "red", "blue" )) + # change colors here
  scale_fill_manual(values = c("orange","green", "red", "blue")) + # change colors here
  theme_minimal() +
  theme(
    legend.position = "right",
    text = element_text(size = 15)
  )

gg_data <- ggemmeans(M1c_poly, terms = c("dd_year_avg_lifespan[all]", "age"))
ggplot(gg_data, aes(x = x, y = predicted, color = group)) +
  geom_line(size = 1) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high, fill = group), alpha = 0.2, color = NA) +
  labs(
    x = "Year DD",
    y = "Total length",
    color = "Age",
    fill = "Age"
  ) +
  scale_color_manual(values = c("orange","green", "red", "blue" )) + # change colors here
  scale_fill_manual(values = c("orange","green", "red", "blue")) + # change colors here
  theme_minimal() +
  theme(
    legend.position = "right",
    text = element_text(size = 15)
  )

gg_data <- ggemmeans(M1c_poly, terms = c("cyprinids_avg_lifespan", "age"))
ggplot(gg_data, aes(x = x, y = predicted, color = group)) +
  geom_line(size = 1) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high, fill = group), alpha = 0.2, color = NA) +
  labs(
    x = "Cyprinids CPUE",
    y = "Total length",
    color = "Age",
    fill = "Age"
  ) +
  scale_color_manual(values = c("orange","green", "red", "blue" )) + # change colors here
  scale_fill_manual(values = c("orange","green", "red", "blue")) + # change colors here
  theme_minimal() +
  theme(
    legend.position = "right",
    text = element_text(size = 15)
  )

gg_data <- ggemmeans(M1c_poly, terms = c("CPUE_Abbo_samesize_avg_lifespan", "age"))
ggplot(gg_data, aes(x = x, y = predicted, color = group)) +
  geom_line(size = 1) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high, fill = group), alpha = 0.2, color = NA) +
  labs(
    x = "Conspecific of similar size CPUE",
    y = "Total length",
    color = "Age",
    fill = "Age"
  ) +
  scale_color_manual(values = c("orange","green", "red", "blue" )) + # change colors here
  scale_fill_manual(values = c("orange","green", "red", "blue")) + # change colors here
  theme_minimal() +
  theme(
    legend.position = "right",
    text = element_text(size = 15)
  )

tiff(filename = "C:/RprojectsSerena/FORCE_Analyses//Fig.tiff",
     units="in", width=7, height=4, res=600)
gg_data <- ggemmeans(M1c_poly, terms = c("BIASmean_avg_lifespan", "distance"))
ggplot(gg_data, aes(x = x, y = predicted, color = group)) +
  geom_line(size = 1) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high, fill = group), alpha = 0.2, color = NA) +
  labs(
    x = "Distance from open sea",
    y = "Total length",
    color = "Distance",
    fill = "Distance"
  ) +
  scale_color_manual(values = c("purple","violet", "pink" )) + # change colors here
  scale_fill_manual(values = c("purple","violet", "pink")) + # change colors here
  theme_minimal() +
  theme(
    legend.position = "right",
    text = element_text(size = 15)
  )

# check predictions:
ggemmeans(M1c_poly, terms = c("BIASmean_avg_lifespan", "age")) %>%
  print(n = Inf)

# TO DO! MODIFY - I only run ggmeans here
249.38-295.09
(249.38-295.09)/249.38*100
# in terms of volume: where W =a*L^b, with a= 0.01 and b=3 for cm, but this is mm, so a = 0.00001
(0.00001*249.38^3-0.00001*295.09^3)/(0.00001*249.38^3)*100
# ho need however to retain 0.00001 in the above equation

202.85-180.49
(202.85-180.49)/180.49
(0.00001*202.85^3-0.00001*180.49^3)/(0.00001*180.49^3)*100

summary(length_age12_stack$BIASmean_avg_lifespan)
sd(length_age12_stack$BIASmean_avg_lifespan, na.rm = T)
0.6525926*6

# change per 1 SD, equivalent to 0.65 tons/km2 stsp:
# age2: 3.73
202.85-199.12
199.12-195.40
195.40-191.67
# age 5: 7.6
295.09-287.48
287.48-279.86
279.86-272.24


ggemmeans(M1c_poly, terms = c("dd_year_avg_lifespan[all]", "age")) %>%
  print(n = Inf)
summary(length_age12_stack$dd_year_avg_lifespan)
# increases associated to 100 degree diffenece (~1SD)
# age 2n(at estreme left of range of temp)
113.72-154.09 # differnce
(113.72-154.09)/154.09*100 # % increase
(113.72^3-154.09^3)/154.09^3*100 #in volume
# age 5
233.24-251.84
(233.24-251.84)/233.24*100
(233.24^3-251.84^3)/233.24^3*100
270+ 101.7*(1+1+0.93)
270+ 101.7*(1+1+1.90)

# validating with real data:
ggplot(length_age12_stack, aes(x = dd_year_avg_lifespan, y = total_length, color = age)) +
  geom_point(size = 1)+
  facet_wrap(~age)
summary(length_age12_stack$dd_year_avg_lifespan)

length_age12_stack %>% 
  filter(age==5) %>% 
  summarise(max=max(dd_year_avg_lifespan ,na.rm=TRUE),
            min=min(dd_year_avg_lifespan ,na.rm=TRUE)) # 750


ggemmeans(M1c_poly, terms = c("CPUE_Abbo_samesize_avg_lifespan", "age")) %>%
  print(n = Inf)
219.93-203.93
203.93-187.93
303.08-283.78
283.78-264.49
  
206.61 -303.08 
139.93 -219.93
summary(length_age12_stack$CPUE_Abbo_samesize_avg_lifespan)
(303.08-206.61)/303.08
(303.08-206.61)/206.61

(219.93-139.93 )/219.93
(219.93-139.93 )/139.93

# in terms of volume:
(303.08^3-206.61^3)/303.08^3
(303.08^3-206.61^3)/206.61^3

(219.93^3-139.93 ^3)/219.93^3
(219.93^3-139.93^3 )/139.93^3

# difference in grams, where W = 0.00001 * L_mm**3
0.00001*97.18**3
0.00001*75.58**3

ggemmeans(M1c_poly, terms = c("cyprinids_avg_lifespan", "age")) %>%
  print(n = Inf)
(194.18 -175.65)
(194.18 -175.65)/194.18*100
(194.18^3 -175.65^3)/194.18^3*100
(276.54-259.21)
(274.19-259.21)/259.21*100
(274.19^3-259.21^3)/259.21^3*100
summary(length_age12_stack$cyprinids_avg_lifespan)
194.18-191.09
191.09-188.00
259.21-261.70
261.70-264.20
264.20-266.70

ggemmeans(M1c_poly, terms = c("BIASmean_avg_lifespan", "distance")) %>%
  print(n = Inf)
237.89-219.24
(237.89-219.24)/ 219.24*100
186.33 -227.59
(186.33 -227.59)/186.33*100
# # in terms of volume:
(237.89^3-219.24^3)/ 219.24^3*100
(186.33^3 -227.59^3)/186.33^3*100

# is it that we always have lots of stsp in exposed area?
plot(length_age12_stack$distance, length_age12_stack$BIASmean_avg_lifespan)


ggemmeans(M1c_poly, terms = c("gear_code"))
ggemmeans(M1c_poly, terms = c("day_of_month"))%>%
  print(n = Inf)






#####
## with age as factor
length_age12_stack_std$age_f<-as.factor(length_age12_stack_std$age)
M1d_poly<-lme(total_length ~ (dd_year_avg_lifespan + I(dd_year_avg_lifespan^2))*age_f+
                BIASmean_avg_lifespan*distance+BIASmean_avg_lifespan*age_f + gear_code + day_of_month +
                CPUE_Abbo_samesize_avg_lifespan*age_f +
                cyprinids_avg_lifespan*age_f, 
              random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
              na.action = na.omit, method = "REML",data=length_age12_stack_std)
anova.lme(M1d_poly, type = "marginal", adjustSigma = F) 
rsquared(M1d_poly)
summary(M1d_poly)
summary(M1d_poly)$tTable
plot(M1d_poly)
AIC(M1d_poly,M1c_poly)

library(ggeffects)
ggemmeans(M1d_poly, terms = c("dd_year_avg_lifespan[all]", "age_f")) %>%
  plot()
# weird



### using gamm: no good
# age as factor:
M1a_gamm1<-gamm(total_length ~age +
       s(dd_year_avg_lifespan, by = factor(age)) +
         s(CPUE_Abbo_samesize_avg_lifespan, by = factor(age)) +
         distance +gear_code +day_of_month +
       BIASmean_avg_lifespan *age +
       cyprinids_avg_lifespan*age,
     random=list(location=~1,sub.location=~1), data=length_age12_stack_std)

summary(M1a_gamm1$gam)
anova(M1a_gamm1$gam)
plot(M1a_gamm1$gam) 
gam.check (M1a_gamm1$gam) # k is too low
plot.gam(M1a_gamm1,  shade=TRUE, residuals=TRUE, rug=T,pers=F, all.terms=T,shade.col = 2,by.resids=T,  scheme=3) # It plots resid of both CB and B
plot.gam(M1a_gamm1,  shade=TRUE, residuals=F, rug=T,pers=F, all.terms=T,shade.col = 2, scheme=2)
plot.gam(M1a_gamm1)


# age as numeric: too few levels of age to support it. no convergence
M1a_gamm2<-gamm(total_length ~age +
                  te(dd_year_avg_lifespan, age, k=2)+
                  te(CPUE_Abbo_samesize_avg_lifespan, age, k=2)+
                  distance +gear_code +day_of_month +
                  BIASmean_avg_lifespan *age +
                  cyprinids_avg_lifespan*age,
                random=list(location=~1,sub.location=~1), data=length_age12_stack_std)

# another formulation: doesn't converge
M1a_gamm3<-gamm(total_length ~age + s(CPUE_Abbo_samesize_avg_lifespan) +
                  s(dd_year_avg_lifespan, by = factor(age)) +
                  s(dd_year_avg_lifespan) +
                  s(CPUE_Abbo_samesize_avg_lifespan, by = factor(age)) +
                  distance +gear_code +day_of_month +
                  BIASmean_avg_lifespan *age +
                  cyprinids_avg_lifespan*age,
                random=list(location=~1), data=length_age12_stack_std)

summary(M1a_gamm3$gam)
anova(M1a_gamm3$gam)



###### checking a 4 way interaction: TO DO or skip ######
M4<-lme(total_length ~ BIASmean_avg_lifespan*distance*age*dd_year_avg_lifespan + gear_code + day_of_month +
          CPUE_Abbo_samesize_avg_lifespan*age + cyprinids_avg_lifespan*age, 
        random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
        na.action = na.omit, method = "REML",data=length_age12_stack)
anova.lme(M4, type = "marginal", adjustSigma = F) 
rsquared(M4)
summary(M4)
plot(M4)
# with LRT
M4a<-lme(total_length ~ BIASmean_avg_lifespan*distance*age*dd_year_avg_lifespan + gear_code + day_of_month +
           CPUE_Abbo_samesize_avg_lifespan*age + cyprinids_avg_lifespan*age, 
         random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
         na.action = na.omit, method = "ML",data=length_age12_stack)
M4b<-lme(total_length ~ BIASmean_avg_lifespan*distance*age*dd_year_avg_lifespan + 
           BIASmean_avg_lifespan*distance*age +
           BIASmean_avg_lifespan*distance*dd_year_avg_lifespan+
           BIASmean_avg_lifespan*age*dd_year_avg_lifespan+
           distance*age*dd_year_avg_lifespan+
           gear_code + day_of_month +
           CPUE_Abbo_samesize_avg_lifespan*age + cyprinids_avg_lifespan*age, 
         random=~1|location/sub.location,weights = varIdent(form =~ 1|sub.location), control = lmc,
         na.action = na.omit, method = "ML",data=length_age12_stack)



#####
# statistical analysis - all ages - GAMM
#####

f <- formula(total_length ~ s(age,BIASmean_avg_lifespan, distance) + gear_code + day_of_month + 
               s(avg_year_temp, by = as.numeric(age == "2"))+
               s(avg_year_temp, by = as.numeric(age == "3"))+
               s(avg_year_temp, by = as.numeric(age == "4"))+
               s(avg_year_temp, by = as.numeric(age == "5"))+
               s(CPUE_Abbo_samesize_avg_lifespan,fx = FALSE, k = -1, bs = "cr")+
               s(cyprinids_avg_lifespan, by = as.numeric(age == "2"))+
               s(cyprinids_avg_lifespan, by = as.numeric(age == "3"))+
               s(cyprinids_avg_lifespan, by = as.numeric(age == "4"))+
               s(cyprinids_avg_lifespan, by = as.numeric(age == "5")))
# doesn't converge. Simplify:
f <- formula(total_length ~ s(BIASmean_avg_lifespan, distance) + gear_code + day_of_month + 
               s(avg_year_temp,fx = FALSE, k = -1, bs = "cr")+
               s(CPUE_Abbo_samesize_avg_lifespan,fx = FALSE, k = -1, bs = "cr")+
               s(cyprinids_avg_lifespan,fx = FALSE, k = -1, bs = "cr"))
M10<-gamm(f,random = list(location =~ 1),weights = varIdent(form =~ 1|location),
          control = lmc, method = "REML",data=length_age12_stack)
summary(M10$gam) # R2 is 
anova(M10$gam)
plot(M10$gam)
plot(M10$lme)
summary(M10$lme)
plot(M10$lme, resid(., type = "n") ~ fitted(.),abline = 0, col = 1)
plot(M10$lme, resid(., type = "n") ~ CPUE_Abbo_samesize_avg_lifespan,abline = 0, col = 1)
plot.gam(M10$gam,  shade=TRUE, residuals=TRUE, rug=T,pers=F, all.terms=T,shade.col = 2,by.resids=T,  scheme=3) 
plot.gam(M10$gam,  shade=TRUE, residuals=F, rug=T,pers=F, all.terms=T,shade.col = 2, scheme=2)
plot.gam(M10$gam, select=2, shade=TRUE, residuals=F, rug=T,pers=F, all.terms=F,shade.col=2, scheme=0, 
         seWithMean=T, pages=0) # change scheme and shade.col for different colors
vis.gam(M10$gam, theta = 120, color = "heat")
vis.gam(M10$gam, view=c("BIASmean_avg_lifespan","distance"), plot.type="contour", color="cm", n.grid=60) # color="bw", for no color
vis.gam(M10$gam, view=c("BIASmean_avg_lifespan","distance"),color = "heat")

# with family gamma instead of variance str:
M11<-gamm(f,random = list(location =~ 1), family = "Gamma", 
          control = lmc, method = "REML",data=length_age12_stack)
summary(M11$gam) 
anova(M11$gam)
plot(M11$lme)
vis.gam(M11$gam, view=c("BIASmean_avg_lifespan","distance"),color = "heat")


#####
# time series analysis
#####

# count n of sampled years per sublocation, split by gear_code, and first and last year of sampling
range_years<-length_age12_stack %>%
  group_by(location,sub.location,gear_code) %>%
  summarise(unique_years_sublocat = n_distinct(year),
            first_year = min(year),
            last_year = max(year)) %>%
  print(n=41)

table(range_years$unique_years_sublocat, range_years$gear_code)

# select only sublocation*gear with at least 7 years of sampling and sampled with k064
range_years_subset7<-range_years %>%
  filter(unique_years_sublocat > 6, gear_code == "K064")

# select only sublocation*gear with at least 10 years of sampling and sampled with k064
range_years_subset10<-range_years %>%
  filter(unique_years_sublocat > 9, gear_code == "K064")

# reason to select only gear K064:
# in few cases fishes in the same sublocation have been collected with different gear.
# I tried first to include gear in the temporal trend models but I couldn't use the loop function as some 
# models would not run due to only one level in the factor gear. Hence I excluded gear others than K064


# subset of length dataset with sublocation*gear with at least 10 and 7 years of data
# select a subset with gear k064, and whose sublocation match those in the range_years_subset10:
length_age12_stack_time_series7<-length_age12_stack %>%
  filter(gear_code == "K064") %>%
  filter(sub.location %in% range_years_subset7$sub.location)

length_age12_stack_time_series10<-length_age12_stack %>%
  filter(gear_code == "K064") %>%
  filter(sub.location %in% range_years_subset10$sub.location)


# add a variable indicating sublocation and age:
length_age12_stack_time_series10$sub.location_age<-paste(length_age12_stack_time_series10$sub.location, 
                                                         length_age12_stack_time_series10$age, sep = "_")
length_age12_stack_time_series7$sub.location_age<-paste(length_age12_stack_time_series7$sub.location, 
                                                         length_age12_stack_time_series7$age, sep = "_")
table(length_age12_stack_time_series10$sub.location_age)

# plot times series  for each sublocation*age
ggplot(length_age12_stack_time_series7, aes(x = year, y = total_length, colour = age)) +
  geom_point(size=2)+ 
  facet_wrap(~sub.location)+
  geom_smooth(aes(group = age), method = "loess")+
  theme_bw(base_size=15)


##### calculate slopes, SE and p values for length at age for each site ##########

# calculate slopes for length at age and include Julian date (day of month)
# fish are not the same individuals in different years, hence corAR random str makes no sense,
# rather consider year as random, to account for non independence of values taken in the same year

# test if there is autocorrelation: there is, so I include year as random
#####
# new addition: don't include a correlation str if not necessary. test for residual autocorrelation and/or
# run models without year as random and see how much difference there is: slope quite similars, SE reduced 
# for model without random factor, as expected
unique(length_age12_stack_time_series7$sub.location_age)

# check model for single site

### OBS
my_site_age1 <- length_age12_stack_time_series7[length_age12_stack_time_series7$sub.location_age == "Asköfjärden_2", ]
my_site_age1 <- length_age12_stack_time_series7[length_age12_stack_time_series7$sub.location_age == "Asköfjärden_3", ]
my_site_age1 <- length_age12_stack_time_series7[length_age12_stack_time_series7$sub.location_age == "Asköfjärden_4", ]
my_site_age1 <- length_age12_stack_time_series7[length_age12_stack_time_series7$sub.location_age == "Asköfjärden_5", ]
my_site_age1 <- length_age12_stack_time_series7[length_age12_stack_time_series7$sub.location_age == "Finbo, Åland_2", ]
my_site_age1 <- length_age12_stack_time_series7[length_age12_stack_time_series7$sub.location_age == "Finbo, Åland_3", ]
my_site_age1 <- length_age12_stack_time_series7[length_age12_stack_time_series7$sub.location_age == "Finbo, Åland_4", ]
my_site_age1 <- length_age12_stack_time_series7[length_age12_stack_time_series7$sub.location_age == "Finbo, Åland_5", ]
my_site_age1 <- length_age12_stack_time_series7[length_age12_stack_time_series7$sub.location_age == "Vaxholm_5", ]
M1 <- lm(total_length ~ year+day_of_month, 
          na.action=na.omit, data=my_site_age1) 
my_site_age1$E1<-resid(M1)
boxplot(E1~year, data=my_site_age1)

# testing if there is autocorrelation after including year as random
M2 <- lme(total_length ~ year+day_of_month, random =~1|year,
          na.action=na.omit, method = "REML", data=my_site_age1) 
my_site_age1$E2<-resid(M2)
boxplot(E2~year, data=my_site_age1)

# and using ACF
# OBS: this approach is not informative in our case because we don't have repeated measurement,
# that is, fish are not measured multiple times. Hence our observations do not form a time series 
# ordered along a meaningful temporal sequence. See also our reply to reviewer
acf(my_site_age1$E1) # Significant spikes outside the blue bands suggest autocorrelation at those lags.
acf(my_site_age1$E2) # Significant spikes outside the blue bands suggest autocorrelation at those lags.
ACF(M2)
plot(ACF(M2))
## further tests ##
# install.packages("lmtest")
library(lmtest)
dwtest(M1)  # Durbin–Watson test
# DW ≈ 2: no autocorrelation.DW < 2: positive autocorrelation.DW > 2: negative autocorrelation.Check the p-value to assess significance.
# Alternatively:
library(car)
durbinWatsonTest(M1)  # from 'car' package, can consider higher lags
# Breusch–Godfrey test (general autocorrelation, higher lags). Use this to test for autocorrelation at one or more lags
# Test up to lag 4, adjust 'order' to what makes sense for your data
bgtest(M1, order = 4) # If the p-value is small, residuals show autocorrelation up to the specified lag.
# Box.test with Ljung-Box, test up to lag 10 (adjust as needed)
Box.test(my_site_age1$E1, lag = 10, type = "Ljung-Box") # Small p-value indicates residual autocorrelation across the tested lags.
# there is autocorrelation

#####

# with year as random:
# check model for single site
my_site_age1 <- length_age12_stack_time_series7[length_age12_stack_time_series7$sub.location_age == "Asköfjärden_2", ]
my_site_age1 <- length_age12_stack_time_series7[length_age12_stack_time_series7$sub.location_age == "Vaxholm_3", ]
lmc <- lmeControl(niterEM = 5000,msMaxIter = 1000)
M1 <- lme(total_length ~ year+day_of_month, random =~1|year,
          na.action=na.omit, control = lmc, method = "REML", data=my_site_age1) 
# determine significance via marginal anova
anova.lme(M1, type = "marginal", adjustSigma = F)
summary(M1)
plot(M1)
# determine significance via LRT test (model comparison)
M1a <- lme(total_length ~ year+day_of_month, random =~1|year,
          na.action=na.omit, control = lmc, method = "ML", data=my_site_age1) 
M1b <- lme(total_length ~ day_of_month, random =~1|year,
          na.action=na.omit, control = lmc, method = "ML", data=my_site_age1) 
anova(M1a, M1b)

output_comparison<-anova(M1a, M1b)
output_comparison[2,"p-value"]
M3 <- lme(total_length ~ year+day_of_month, random =~1|year,
          na.action=na.omit, control = lmc, method = "REML", data=my_site_age1)
summary(M3)
coef_value<-summary(M3)$coefficients
coef_value[["fixed"]][["year"]]

# To extract stand error of slope:
summary(M3)$tTable[2,2] 

# calculate increase rate for specific site
# extract fitted values for the first and last year of sampling
F1<-fitted(M3)
F1
#(234.8402-163.8301)/163.8301*100 # 43% increase from 2005 to 2022  :0
(208.8240 - 169.4361)/169.4361*100 # 23% increase from 2016 to 2022 Vaxholm age 3
# in terms of biomass (volume):
(208.8240^3 - 169.4361^3)/169.4361^3*100 #87% increases in volume

# visual check:
visreg(M3)

# 1)extract LRT test pvalue for all sites*age:
result_LRT <- vector("list")
for (sub.location_age in unique(length_age12_stack_time_series7$sub.location_age)) {
  my_site_age <- length_age12_stack_time_series7[length_age12_stack_time_series7$sub.location_age == sub.location_age, ]
  M1 <- lme(total_length ~ year+day_of_month, random =~1|year,
            na.action=na.omit, control = lmc, method = "ML", data=my_site_age) 
  M2 <- lme(total_length ~ day_of_month, random =~1|year,
            na.action=na.omit, control = lmc, method = "ML", data=my_site_age)
  anova(M1, M2)
  output_comparison<-anova(M1, M2)
  result_LRT[[sub.location_age]] <-output_comparison[2,"p-value"] # I need to index whatever object I m storing the value 
}

result_LRT[[1]] #print the first object
head(result_LRT)

# convert it into a dataframe:
#head(do.call(rbind, result_LRT))
library(plyr); library(dplyr)
#head(rbind.fill(result_LRT))
#head(rbindlist(result_LRT))
LRT_matrix<-ldply(result_LRT, rbind)#best way
# rename variables in columns:
library(data.table)
setnames(LRT_matrix, old = c('.id','1'), new = c('sub.location_age','pvalue_LRT'))
head(LRT_matrix)

# check how many p values are signif
check<-filter(LRT_matrix,pvalue_LRT<0.05) # 30 out of 52 

# 2) extract slope
result_slope <- vector("list")
for (sub.location_age in unique(length_age12_stack_time_series7$sub.location_age)) {
  my_site_age <- length_age12_stack_time_series7[length_age12_stack_time_series7$sub.location_age == sub.location_age, ]
  M3 <- lme(total_length ~ year+day_of_month, random =~1|year,
  na.action=na.omit, control = lmc, method = "REML", data=my_site_age)
  coef_value<-summary(M3)$coefficients
  result_slope[[sub.location_age]]<-coef_value[["fixed"]][["year"]]
}

result_slope[[1]] #print the first object
head(result_slope)

# convert it into a dataframe:
Slope_matrix<-ldply(result_slope, rbind) 
# rename variables in columns:
setnames(Slope_matrix, old = c('.id','1'), new = c('sub.location_age','slope_year'))
head(Slope_matrix)
# if ERROR, use:
#Slope_matrix<-do.call(rbind, result_slope) # not ideal but I found the way
#slope_year<-as.numeric(Slope_matrix[1:268])
#Site_ID_COORD<-names(result_slope)
#head(Site_ID_COORD)
#table_slopes<-cbind.data.frame(Site_ID_COORD,slope_year)
#head(table_slopes) # halleluja

# 3) extract se of the slopes:
result_SE <- vector("list")
for (sub.location_age in unique(length_age12_stack_time_series7$sub.location_age)) {
  my_site_age <- length_age12_stack_time_series7[length_age12_stack_time_series7$sub.location_age == sub.location_age, ]
  M3 <- lme(total_length ~ year+day_of_month, random =~1|year,
            na.action=na.omit, control = lmc, method = "REML", data=my_site_age)
  result_SE[[sub.location_age]]<-summary(M3)$tTable[2,2] 
}

result_SE[[1]] #print the first object
head(result_SE)

# convert it into a dataframe:
SE_matrix<-ldply(result_SE, rbind) 
# rename variables in columns:
setnames(SE_matrix, old = c('.id','1'), new = c('sub.location_age','SE_slope'))
head(SE_matrix)
# if ERROR, use:
#Slope_matrix<-do.call(rbind, result_slope) # not ideal but I found the way
#slope_year<-as.numeric(Slope_matrix[1:268])
#Site_ID_COORD<-names(result_slope)
#head(Site_ID_COORD)
#table_slopes<-cbind.data.frame(Site_ID_COORD,slope_year)
#head(table_slopes) # halleluja

# extract for each location the difference between the max and min year to calculate where we have the steepest increase
year_span_df <- length_age12_stack_time_series7 %>%
  filter(!is.na(sub.location_age)) %>%                     # optional: keep only valid locations
  group_by(sub.location_age) %>%
  summarise(
    min_year = suppressWarnings(min(year, na.rm = TRUE)),
    max_year = suppressWarnings(max(year, na.rm = TRUE)),
    year_span = max_year - min_year,
    .groups = "drop"
  )

year_span_df


# sort all as descending by site name:
detach(package:plyr)
table_LRT_pvalues<-LRT_matrix %>% arrange(desc(sub.location_age))
table_coeff<-Slope_matrix %>% arrange(desc(sub.location_age))
table_SE<-SE_matrix %>% arrange(desc(sub.location_age))
head(table_LRT_pvalues)
head(table_coeff)
head(table_SE)
year_span_df1<-year_span_df %>% arrange(desc(sub.location_age))


# 4. merge slopes, pvalues, SE 
table_final<- inner_join(table_LRT_pvalues,table_coeff, by = "sub.location_age")
head(table_final)

table_final1<- inner_join(table_final,table_SE, by = "sub.location_age")
head(table_final1)

# add categorical variable for slope with pos/neg/nonsignif levels:
attach(table_final1)
table_final1$trend[pvalue_LRT > 0.05] <- "No trend"
table_final1$trend[pvalue_LRT < 0.05 & slope_year < 0] <- "Decline"
table_final1$trend[pvalue_LRT < 0.05 & slope_year > 0] <- "Increase"
table_final1$all_trends[slope_year < 0] <- "all_declines"
table_final1$all_trends[slope_year > 0] <- "all_increases"
detach(table_final1)

# export table for Agnes to make the map:
library(openxlsx)
write.xlsx(table_final1, file="G:\\My Drive\\table_final1.xlsx",
           sheetName = "", colNames = TRUE, rowNames = TRUE, append = F)

table(table_final1$trend)
table(table_final1$all_trends)

table(length_age12_stack_time_series7$sub.location,length_age12_stack_time_series7$distance)

# merge with time span of each series:
table_final2<- inner_join(table_final1,year_span_df1, by = "sub.location_age")
head(table_final2)

##### calculate avg stsp and conspecifics over time for each site and age: old, no need now #####

# Extract here the means for each sublocation and age, of "perceived" stsp and conspecifics 
# (avg over whole life span) for individual fish:
avg_time_series<-length_age12_stack_time_series7 %>%
  group_by(sub.location_age, age, sub.location) %>%
  summarise(avg_BIASmean_avg_lifespan = mean(BIASmean_avg_lifespan, na.rm = TRUE),
            # avg_BIASmean = mean(BIASmean, na.rm = TRUE), # wrong, delete eventually
            distance = mean(distance, na.rm = TRUE),
            avg_temp_year_avg_lifespan = mean(temp_year_avg_lifespan, na.rm = TRUE),
            avg_temp_summer_avg_lifespan = mean(temp_summer_avg_lifespan, na.rm = TRUE),
            avg_temp_winter_avg_lifespan = mean(temp_winter_avg_lifespan, na.rm = TRUE),
            avg_temp_exceeding_10_year_avg_lifespan = mean(temp_exceeding_10_year_avg_lifespan, na.rm = TRUE),
            avg_dd_year_sum_lifespan = mean(dd_year_sum_lifespan, na.rm = TRUE),
            avg_dd_year_avg_lifespan = mean(dd_year_avg_lifespan, na.rm = TRUE),
            avg_n_days_exceeding_10_year_avg_lifespan = mean(n_days_exceeding_10_year_avg_lifespan, na.rm = TRUE),
            avg_first_day_exceeding_10_julian_avg_lifespan = mean(first_day_exceeding_10_julian_avg_lifespan, na.rm = TRUE),
            avg_CPUE_Abbo_samesize_avg_lifespan = mean(CPUE_Abbo_samesize_avg_lifespan, na.rm = TRUE),
            # avg_totCPUE_Abborre = mean(totCPUE_Abborre, na.rm = TRUE),
            avg_cyprinids_avg_lifespan = mean(cyprinids_avg_lifespan, na.rm = TRUE))
            #avg_cyprinids = mean(cyprinids, na.rm = TRUE))

# merge:
table_final2<- inner_join(table_final1,avg_time_series, by = "sub.location_age")


# Extract mean stsp desnities in each sublocation during the years covered by the time series dataset, shall I
# choose the same interval fo all (typ 2002-2023), or better tailored for each sublocation, that is, taking
# the first and last year of data available for each sublocation. see range_years_subsets. 

# Step 1: exclude gear k064 and Join the year range info from range_years_subset7 into stsp
stsp_with_years <- stsp %>%
  filter(gear_code == "K064") %>%
  left_join(range_years_subset7 %>% select(sub.location, first_year, last_year), by = c("sub.location","location"))

# Step 2: Filter stsp based on the year range for each sub.location. Sublocation not included in the 
# range_years_subset7 are automatically excluded
filtered_stsp <- stsp_with_years %>%
  filter(year >= first_year & year <= last_year)

# Step 3: Calculate the average for each sub.location
stsp_time_series <- filtered_stsp %>%
  group_by(sub.location) %>%
  summarise(stsp_avg_time_series = mean(BIASmean, na.rm = TRUE))

# merge:
table_final3<- left_join(table_final2,stsp_time_series, by = "sub.location")

# same for conspecifics and other spp:
# Step 1: exclude gear k064 and Join the year range info from range_years_subset7 into stsp
length_age12_stack_with_years <- length_age12_stack %>%
  filter(gear_code == "K064") %>%
  left_join(range_years_subset7 %>% select(sub.location, first_year, last_year), by = c("sub.location","location"))

# Step 2: Filter  based on the year range for each sub.location. Sublocations not included in the 
# range_years_subset7 are automatically excluded
filtered_length_age12_stack <- length_age12_stack_with_years %>%
  filter(year >= first_year & year <= last_year)

# Step 3: Calculate the average for each sub.location
ABBOsamesize_time_series <- filtered_length_age12_stack %>%
  group_by(sub.location) %>%
  summarise(Abbo_samesize_avg_time_series = mean(CPUE_Abbo_samesize, na.rm = TRUE),
            cyprinids_avg_time_series = mean(cyprinids, na.rm = TRUE),
            all_prey_avg_time_series = mean(all_prey, na.rm = TRUE),
            clupeids_avg_time_series = mean(clupeids, na.rm = TRUE),
            year_temp_avg_time_series = mean(avg_temp_year, na.rm = TRUE),
            dd_year_avg_time_series = mean(dd_year, na.rm = TRUE),
            summer_temp_avg_time_series = mean(avg_temp_summer, na.rm = TRUE),
            winter_temp_avg_time_series = mean(avg_temp_winter, na.rm = TRUE),
            year_temp_exceeding_10_avg_time_series = mean(avg_temp_exceeding_10_year, na.rm = TRUE),
            n_days_exceeding_10_year_avg_time_series = mean(n_days_exceeding_10_year, na.rm = TRUE),
            first_day_exceeding_10_julian_avg_time_series = mean(first_day_exceeding_10_julian, na.rm = TRUE))

# merge:
table_final4<- left_join(table_final3,ABBOsamesize_time_series, by = "sub.location")
# and only signif trend:
table_final4_signif<- filter(table_final4, trend != "No trend")

##### exploratory plots #####
# visualize slope by site
ggplot(table_final4, aes(x = reorder(sub.location_age, slope_year), y = slope_year)) +
  geom_bar(stat = "identity", aes(fill = trend)) +
  coord_flip() +
  theme_minimal(base_size = 15) +
  labs(x = "Site", y = "Slope of length at age") +
  scale_fill_manual(values = c("No trend" = "grey", "Decline" = "red", "Increase" = "blue")) +
  theme(legend.position = "bottom")

# nice fig for printing:
dev.off()
tiff(filename = "G:/My Drive/FORCE_Analyses/Fig.tiff",
     units="in", width=12, height=9, res=600)

# barchart by age:
library(gplots)
avg<-tapply(table_final2$slope_year,list(table_final2$age,table_final2$trend),mean)
sdpl<-tapply(table_final2$slope_year,list(table_final2$age,table_final2$trend),sd)
l<-tapply(table_final2$slope_year,list(table_final2$age,table_final2$trend),length)
ci<-sdpl/sqrt(l)
barplot2(avg, beside=T,legend=T,plot.ci=T,ci.l=avg-ci,ci.u=avg+ci, ci.lwd=1,cex.axis=1.5,main = "slope") 

avg<-tapply(table_final2_signif$slope_year,list(table_final2_signif$age),mean)
sdpl<-tapply(table_final2_signif$slope_year,list(table_final2_signif$age),sd)
l<-tapply(table_final2_signif$slope_year,list(table_final2_signif$age),length)
ci<-sdpl/sqrt(l)
barplot2(avg, beside=T,legend=F,plot.ci=T,ci.l=avg-ci,ci.u=avg+ci, ci.lwd=1,cex.axis=1.5,main = "slope") 

# better plot:
# Calculate means and standard deviations
table_final2_avg_slope <- table_final2 %>%
  group_by(sub.location, trend) %>%
  summarise(
    mean_value = mean(slope_year),
    sd_value = sd(slope_year)
  )
# Create the bar chart
ggplot(table_final2_avg_slope, aes(x = sub.location, y = mean_value, col = trend)) +
  geom_bar(stat = "identity", position = position_dodge(), width = 0.7) +
  geom_errorbar(aes(ymin = mean_value - sd_value, ymax = mean_value + sd_value), 
                width = 0.2, position = position_dodge(0.7)) +
  #facet_wrap(~location)+
  labs(title = "Bar Chart with Means and Standard Deviations",
       x = "sub.location",
       y = "slope (mean)") +
  theme(legend.position="bottom")

# scatterplot of slope vs experienced STSP :
ggplot(table_final2_signif, aes(x = avg_BIASmean_avg_lifespan, y = slope_year, col = sub.location)) +
  geom_point() +
  #geom_smooth(method = "lm", se = FALSE) +
  theme(legend.position="bottom")

ggplot(table_final2_signif, aes(x = avg_BIASmean_avg_lifespan, y = slope_year)) +
  geom_point() +
  geom_smooth(method = "loess", se = FALSE) +
  theme(legend.position="bottom")

ggplot(table_final2, aes(x = avg_BIASmean_avg_lifespan, y = slope_year, col = trend)) +
  geom_point() +
  geom_smooth(method = "loess", se = FALSE) +
  theme(legend.position="bottom")

# scatterplot of slope vs experienced conspecifics :
ggplot(table_final2_signif, aes(x = avg_CPUE_Abbo_samesize_avg_lifespan, y = slope_year, col = sub.location)) +
  geom_point() +
  #geom_smooth(method = "lm", se = FALSE) +
  theme(legend.position="bottom")

ggplot(table_final2, aes(x = avg_CPUE_Abbo_samesize_avg_lifespan, y = slope_year, col = trend)) +
  geom_point() +
  geom_smooth(method = "loess", se = FALSE) +
  theme(legend.position="bottom")

# scatterplot of slope vs experienced cyprinids :
ggplot(table_final2_signif, aes(x = avg_cyprinids_avg_lifespan, y = slope_year, col = sub.location)) +
  geom_point() +
  #geom_smooth(method = "lm", se = FALSE) +
  theme(legend.position="bottom")

ggplot(table_final2, aes(x = avg_cyprinids_avg_lifespan, y = slope_year, col = trend)) +
  geom_point() +
  geom_smooth(method = "loess", se = FALSE) +
  theme(legend.position="bottom")

# scatterplot of slope vs ..:
ggplot(table_final5_signif, aes(x = stsp_avg_time_series, y = slope_year, col = sub.location)) +
  geom_point() +
  #geom_smooth(method = "lm", se = FALSE) +
  theme(legend.position="bottom")

ggplot(table_final5, aes(x = stsp_avg_time_series, y = slope_year, col = trend)) +
  geom_point() +
  geom_smooth(method = "loess", se = FALSE) +
  theme(legend.position="bottom")


##### models with only these covariates (no slopes of covariates):  old ####

# when considering avg of spp and temp over the life span: 
# full model
M1<-lm(slope_year ~ age + avg_BIASmean_avg_lifespan + avg_dd_year_avg_lifespan +
         avg_CPUE_Abbo_samesize_avg_lifespan +
         avg_cyprinids_avg_lifespan+
         distance,
        weights = 1/SE_slope, na.action = na.omit,data=table_final4_signif)
vif(M1)
summary(M1)
anova(M1)
plot(M1)

# reducing explanatory variables due to low sample size: however I reduce, stsp is the only signif
M1<-lm(slope_year ~ age + avg_BIASmean_avg_lifespan + avg_dd_year_avg_lifespan+
         avg_CPUE_Abbo_samesize_avg_lifespan,
         #avg_cyprinids_avg_lifespan+
         #distance,
       weights = 1/SE_slope, na.action = na.omit,data=table_final4_signif)
vif(M1)
summary(M1)
anova(M1)
plot(M1)
visreg(M1)

# delete cyprinid and distance. include an interaction: 
M1<-lm(slope_year ~ age * avg_BIASmean_avg_lifespan + 
         avg_dd_year_avg_lifespan +
         avg_CPUE_Abbo_samesize_avg_lifespan,
       weights = 1/SE_slope, na.action = na.omit,data=table_final4_signif)
summary(M1)
anova(M1)
visreg(M1, xvar = "avg_BIASmean_avg_lifespan", by = "age")

# try different temp variables
colnames(table_final4_signif)
M1<-lm(slope_year ~ age * avg_BIASmean_avg_lifespan + 
         avg_dd_year_avg_lifespan +
         avg_CPUE_Abbo_samesize_avg_lifespan,
       weights = 1/SE_slope, na.action = na.omit,data=table_final4_signif)
summary(M1)
anova(M1)

# avg_dd_year_avg_lifespan: Radj = 0.63. temp ns - BEST
# avg_temp_year_avg_lifespan: Radj = 0.62. temp ns
# avg_temp_summer_avg_lifespan: Radj = 0.63. temp ns - BEST
# avg_temp_winter_avg_lifespan: Radj = 0.62. temp ns
# avg_temp_exceeding_10_year_avg_lifespan: Radj = 0.62. temp ns
# avg_dd_year_sum_lifespan: Radj = 0.62. temp ns
# avg_n_days_exceeding_10_year_avg_lifespan: Radj = 0.62. temp ns
# avg_first_day_exceeding_10_julian_avg_lifespan: Radj = 0.64. temp ns - BEST

# introducing random factor (and deleting weight): ns
M3a<-gls(slope_year ~ age + avg_BIASmean_avg_lifespan + 
           avg_dd_year_avg_lifespan +
           avg_CPUE_Abbo_samesize_avg_lifespan, method = "REML",
         na.action = na.omit,data=table_final4_signif)
M3b<-lme(slope_year ~ age + avg_BIASmean_avg_lifespan + 
           avg_dd_year_avg_lifespan +
           avg_CPUE_Abbo_samesize_avg_lifespan, random = ~1|sub.location,method = "REML",
         na.action = na.omit,data=table_final4_signif)
anova(M3a,M3b)

### final:
M1<-lm(slope_year ~ age * avg_BIASmean_avg_lifespan + 
         avg_dd_year_avg_lifespan +
         avg_CPUE_Abbo_samesize_avg_lifespan,
       weights = 1/SE_slope, na.action = na.omit,data=table_final4_signif)
summary(M1)
anova(M1)
plot(M1)
# with or without interaction:  r is 0.63 vs 0.49!
visreg(M1, xvar = "avg_BIASmean_avg_lifespan", by = "age")
visreg(M1, "avg_BIASmean_avg_lifespan", by = "age", overlay = F, partial = T,
       strip.names=c("age: 2y", "age: 3y", "age:5y"),
       line=list(col="red"), points=list(cex=1, pch=16),
       ylab = "Slope coefficient of length at age", xlab = "Stickleback density")
#NICE FIG
dev.off()
tiff(filename = "G:/My Drive/FORCE_Analyses//Fig.tiff",
     units="in", width=8, height=5, res=600)

# compare to the model with avg current densities of spp and temp in each year range for sublocatiob:
# however I reduce, stsp and abbo are the only signif.  CLUPEIDS  COLLINEAR WITH TEMP    
M2<-lm(slope_year ~ age + stsp_avg_time_series + 
         # cyprinids_avg_time_series +
         # clupeids_avg_time_series +
         dd_year_avg_time_series +
         Abbo_samesize_avg_time_series,
       weights = 1/SE_slope, na.action = na.omit,data=table_final4_signif)
vif(M2)
summary(M2)
anova(M2)
plot(M2)
# with or without interaction:  r is 0.53 vs 0.52. reduce

# try different temp variables
colnames(table_final4_signif)
M2<-lm(slope_year ~ age + stsp_avg_time_series + 
         first_day_exceeding_10_julian_avg_time_series +
         Abbo_samesize_avg_time_series,
       weights = 1/SE_slope, na.action = na.omit,data=table_final4_signif)
summary(M2)
anova(M2)
plot(M2)

# dd_year_avg_time_series: Radj = 0.52. temp ns - 
# year_temp_avg_time_series: Radj = 0.53. temp ns - 
# summer_temp_avg_time_series: Radj = 0.52. temp ns
# winter_temp_avg_time_series: Radj = 0.53. temp ns
# year_temp_exceeding_10_avg_time_series: Radj = 0.49. temp ns
# n_days_exceeding_10_year_avg_time_series: Radj = 0.53. temp ns
# first_day_exceeding_10_julian_avg_time_series: Radj = 0.52. temp ns - 
# quite similar

# introducing random factor (and deleting weight): ns
M3a<-gls(slope_year ~ age + stsp_avg_time_series + 
           first_day_exceeding_10_julian_avg_time_series +
           Abbo_samesize_avg_time_series, method = "REML",
         na.action = na.omit,data=table_final4_signif)
M3b<-lme(slope_year ~ age + stsp_avg_time_series + 
           first_day_exceeding_10_julian_avg_time_series +
           Abbo_samesize_avg_time_series, random = ~1|sub.location,method = "REML",
         na.action = na.omit,data=table_final4_signif)
anova(M3a,M3b)

### final
M2<-lm(slope_year ~ age + stsp_avg_time_series + 
         dd_year_avg_time_series +
         Abbo_samesize_avg_time_series,
       weights = 1/SE_slope, na.action = na.omit,data=table_final4_signif)
summary(M2)
anova(M2)
plot(M2)
visreg(M2)

summary(table_final4_signif)
# show me where I have NA: Råneå
table_final4_signif[is.na(table_final4_signif$avg_BIASmean_avg_lifespan), ]
# so number of actual replicates used by models running on table_final4_signif is 30-1=29

# I am not using this one
summary(table_final4)
# show me where I have NA: Råneå and Kinnbäcksfjärden
table_final4[is.na(table_final4$avg_BIASmean_avg_lifespan), ]
# so number of actual replicates used by models running on table_final4 is 52-8=44



##### calculate slopes and p values of temporal trends also for stsp ####

# check if I need to remove gear other than k064: no need if I use stsp_with_years and filtered_stsp
table(stsp$sub.location,stsp$gear_code)
table(stsp_with_years$sub.location,stsp_with_years$gear_code)
table(filtered_stsp$sub.location,filtered_stsp$gear_code)
# I can use the dataset stsp_with_years if I want the slope over the whole period, while filtered_stsp if I 
# want the to calculate the slope only for those specifc years for which I have time series

### FOR SLOPES OVER THE WHOLE PERIOD (2002-2023): to do

### FOR SLOPES OVER THE YEARS OF EACH TIME SERIE:

# check if there is autocorrelation, to know whether to include year as random or not: nope
#####
# new addition: don't include a correlation str if not necessary. test for residual autocorrelation and/or
# run models without year as random and see how much difference there is: slope quite similars, SE reduced 
# for model without random factor, as expected

# check model for single site
unique(filtered_stsp$sub.location)
my_site_age1 <- filtered_stsp[filtered_stsp$sub.location == "Asköfjärden", ] # ok, no autocorr
my_site_age1 <- filtered_stsp[filtered_stsp$sub.location == "Vaxholm", ] # ok, no autocorr
my_site_age1 <- filtered_stsp[filtered_stsp$sub.location == "Finbo, Åland", ] #ok, no autocorr
my_site_age1 <- filtered_stsp[filtered_stsp$sub.location == "Forsmark", ] # ok, no autocorr
my_site_age1 <- filtered_stsp[filtered_stsp$sub.location == "Gaviksfjärden", ] # ok, no autocorr
my_site_age1 <- filtered_stsp[filtered_stsp$sub.location == "Holmön", ] # ok, no autocorr
my_site_age1 <- filtered_stsp[filtered_stsp$sub.location == "Kinnbäcksfjärden", ] # no stsp values
my_site_age1 <- filtered_stsp[filtered_stsp$sub.location == "Kumlinge, Åland", ] # very little autocorre
my_site_age1 <- filtered_stsp[filtered_stsp$sub.location == "Lagnö", ]  # no stsp values
my_site_age1 <- filtered_stsp[filtered_stsp$sub.location == "Långvindsfjärden", ] # ok, no autocorr
my_site_age1 <- filtered_stsp[filtered_stsp$sub.location == "Norrbyn", ]# very little autocorre
my_site_age1 <- filtered_stsp[filtered_stsp$sub.location == "Råneå", ] # no stsp values
my_site_age1 <- filtered_stsp[filtered_stsp$sub.location == "Karlskrona Ö skärgård", ] # ok, no autocorr

M1<-lm(BIASmean ~ year, 
        na.action=na.omit, data=my_site_age1) 
summary(M1)
#plot(M1)
E1<-resid(M1)
acf(E1)
# or
my_site_age1$E1<-resid(M1)
plot(E1~year, data=my_site_age1)
acf(my_site_age1$E1) # Significant spikes outside the blue bands suggest autocorrelation at those lags.
# install.packages("lmtest")
library(lmtest)
dwtest(M1)  # Durbin–Watson test
# DW ≈ 2: no autocorrelation.DW < 2: positive autocorrelation.DW > 2: negative autocorrelation.Check the p-value to assess significance.
# Alternatively:
library(car)
durbinWatsonTest(M1)  # from 'car' package, can consider higher lags
# Breusch–Godfrey test (general autocorrelation, higher lags). Use this to test for autocorrelation at one or more lags
# Test up to lag 4, adjust 'order' to what makes sense for your data
bgtest(M1, order = 4) # If the p-value is small, residuals show autocorrelation up to the specified lag.
# Box.test with Ljung-Box, test up to lag 10 (adjust as needed)
Box.test(my_site_age1$E1, lag = 10, type = "Ljung-Box") # Small p-value indicates residual autocorrelation across the tested lags.
#####
# extract slope coeff and SE: no need of corr str! (Hence for LRT)

# check model for single site
my_site_age1 <- filtered_stsp[filtered_stsp$sub.location == "Vaxholm", ] # ok, no autocorr
M1<-lm(BIASmean ~ year, 
       na.action=na.omit, data=my_site_age1) 
summary(M1)
coef_value<-summary(M1)$coefficients
coef_value[2]

# 1) extract slope
# to avoid lack of convergence I have to remove NA:
filtered_stsp_NA<-na.omit(filtered_stsp) 

result_slope_stsp <- vector("list")
for (sub.location in unique(filtered_stsp_NA$sub.location)) {
  my_site <- filtered_stsp_NA[filtered_stsp_NA$sub.location == sub.location, ]
  M3 <- lm(BIASmean ~ year, na.action=na.omit, data=my_site)
  coef_value<-summary(M3)$coefficients[2]
  result_slope_stsp[[sub.location]]<-coef_value # I need to index whatever object I m storing the value 
}

result_slope_stsp[[1]] #print the first object
head(result_slope_stsp)

# convert it into a dataframe:
library(plyr); library(dplyr)
Slope_matrix_stsp<-ldply(result_slope_stsp, rbind) 
# rename variables in columns:
setnames(Slope_matrix_stsp, old = c('.id','1'), new = c('sub.location','slope_year_stsp'))
head(Slope_matrix_stsp)

# 2) extract SE:
result_SE_stsp <- vector("list")
for (sub.location in unique(filtered_stsp_NA$sub.location)) {
  my_site <- filtered_stsp_NA[filtered_stsp_NA$sub.location == sub.location, ]
  M3 <- lm(BIASmean ~ year, na.action=na.omit, data=my_site)
  se_value<-summary(M3)$coefficients[4]
  result_SE_stsp[[sub.location]]<-se_value # I need to index whatever object I m storing the value 
}

result_SE_stsp[[1]] #print the first object
head(result_SE_stsp)

# convert it into a dataframe:
library(plyr); library(dplyr)
SE_matrix<-ldply(result_SE_stsp, rbind) 
# rename variables in columns:
setnames(SE_matrix, old = c('.id','1'), new = c('sub.location','SE_slope_stsp'))
head(SE_matrix)
# if ERROR, use:
#Slope_matrix<-do.call(rbind, result_slope) # not ideal but I found the way
#slope_year<-as.numeric(Slope_matrix[1:268])
#Site_ID_COORD<-names(result_slope)
#head(Site_ID_COORD)
#table_slopes<-cbind.data.frame(Site_ID_COORD,slope_year)
#head(table_slopes) # halleluja

# sort all as descending by site name:
detach(package:plyr)
table_coeff_stsp<-Slope_matrix_stsp %>% arrange(desc(sub.location))
table_SE_stsp<-SE_matrix %>% arrange(desc(sub.location))
head(table_coeff_stsp)
head(table_SE_stsp)

# 4. merge slopes, pvalues, SE 
table_final_stsp<- inner_join(table_coeff_stsp,table_SE_stsp, by = "sub.location")
head(table_final_stsp)

ggplot(table_final_stsp, aes(x = reorder(sub.location, slope_year_stsp), y = slope_year_stsp)) +
  geom_bar(stat = "identity") +
  coord_flip() +
  theme_minimal() +
  labs(x = "Site", y = "Slope of stsp") +
  #scale_fill_manual(values = c("No trend stsp" = "grey", "Decline stsp" = "red", "Increase stsp" = "blue")) +
  theme(legend.position = "bottom")

### old, with correlation str####
my_site_age1 <- filtered_stsp[filtered_stsp$sub.location == "Asköfjärden", ]
M1<-gls(BIASmean ~ year, correlation=corAR1(form=~year),
    na.action=na.omit,control = list(singular.ok = TRUE),method = "ML", data=my_site_age1) 
M2<-gls(BIASmean ~ 1, correlation=corAR1(form=~year),
        na.action=na.omit,control = list(singular.ok = TRUE),method = "ML", data=my_site_age1) 
# determine significance via LRT test (model comparison)
anova(M1, M2)
output_comparison<-anova(M1, M2)
output_comparison[2,"p-value"]
M3 <- gls(BIASmean ~ year, correlation=corAR1(form=~year),
          na.action=na.omit,control = list(singular.ok = TRUE),method = "REML", data=my_site_age1) 
summary(M3)
coef_value<-summary(M3)$coefficients
coef_value[["year"]]

# To extract stand error of slope:
summary(M3)$tTable[2,2] 

# calculate increase rate for specific site
# extract fitted values for the first and last year of sampling
F1<-fitted(M3)
F1
(3.1472869-0.3086581 )/0.3086581 *100 # 920% increase from 2005 to 2022  :0
# visual check:
visreg(M3)
plot(M3)

# to avoid lack of convergence I have to remove NA:
filtered_stsp_NA<-na.omit(filtered_stsp) 

# 1)extract LRT test pvalue for all sites:
result_LRT_stsp <- vector("list")
for (sub.location in unique(filtered_stsp_NA$sub.location)) {
  my_site <- filtered_stsp_NA[filtered_stsp_NA$sub.location == sub.location, ]
  M1 <- gls(BIASmean ~ year, correlation=corAR1(form=~year),
            na.action=na.omit,control = list(singular.ok = TRUE),method = "ML", data=my_site) 
  M2 <- gls(BIASmean ~ 1, correlation=corAR1(form=~year),
            na.action=na.omit,control = list(singular.ok = TRUE),method = "ML", data=my_site)
  anova(M1, M2)
  output_comparison<-anova(M1, M2)
  result_LRT_stsp[[sub.location]] <-output_comparison[2,"p-value"] # I need to index whatever object I m storing the value 
}

result_LRT_stsp[[1]] #print the first object
head(result_LRT_stsp)

# convert it into a dataframe:
#head(do.call(rbind, result_LRT_stsp))
library(plyr); library(dplyr)
#head(rbind.fill(result_LRT_stsp))
#head(rbindlist(result_LRT_stsp))
LRT_matrix_stsp<-ldply(result_LRT_stsp, rbind)#best way
# rename variables in columns:
library(data.table)
setnames(LRT_matrix_stsp, old = c('.id','1'), new = c('sub.location','pvalue_LRT_stsp'))
head(LRT_matrix_stsp)

# check how many p values are signif
check<-filter(LRT_matrix_stsp,pvalue_LRT_stsp<0.05) # 9 out of 11

# 2) extract slope
result_slope_stsp <- vector("list")
for (sub.location in unique(filtered_stsp_NA$sub.location)) {
  my_site <- filtered_stsp_NA[filtered_stsp_NA$sub.location == sub.location, ]
  M3 <- gls(BIASmean ~ year, correlation=corAR1(form=~year),
            na.action=na.omit,control = list(singular.ok = TRUE),method = "REML", data=my_site)
  coef_value<-summary(M3)$coefficients
  result_slope_stsp[[sub.location]]<-coef_value[["year"]]
}

result_slope_stsp[[1]] #print the first object
head(result_slope_stsp)

# convert it into a dataframe:
Slope_matrix_stsp<-ldply(result_slope_stsp, rbind) 
# rename variables in columns:
setnames(Slope_matrix_stsp, old = c('.id','1'), new = c('sub.location','slope_year_stsp'))
head(Slope_matrix_stsp)


# sort all as descending by site name:
detach(package:plyr)
table_LRT_pvalues_stsp<-LRT_matrix_stsp %>% arrange(desc(sub.location))
table_coeff_stsp<-Slope_matrix_stsp %>% arrange(desc(sub.location))
head(table_LRT_pvalues_stsp)
head(table_coeff_stsp)

# 4. merge slopes, pvalues
table_final_stsp<- inner_join(table_LRT_pvalues_stsp,table_coeff_stsp, by = "sub.location")
head(table_final_stsp)


# add categorical variable for slope with pos/neg/nonsignif levels:
attach(table_final_stsp)
table_final_stsp$trend_stsp[pvalue_LRT_stsp > 0.05] <- "No trend stsp"
table_final_stsp$trend_stsp[pvalue_LRT_stsp < 0.05 & slope_year_stsp < 0] <- "Decline stsp"
table_final_stsp$trend_stsp[pvalue_LRT_stsp < 0.05 & slope_year_stsp > 0] <- "Increase stsp"
table_final_stsp$all_trends_stsp[slope_year_stsp < 0] <- "all_declines stsp"
table_final_stsp$all_trends_stsp[slope_year_stsp > 0] <- "all_increases stsp"
detach(table_final_stsp)

table(table_final_stsp$trend_stsp)
table(table_final_stsp$all_trends_stsp)

### FOR SLOPES OVER THE WHOLE PERIOD (2002-2023): 
# check model for single site
my_site_age1 <- stsp_with_years[stsp_with_years$sub.location == "Asköfjärden", ]
M1<-gls(BIASmean ~ year, correlation=corAR1(form=~year),
        na.action=na.omit,control = list(singular.ok = TRUE),method = "ML", data=my_site_age1) 
M2<-gls(BIASmean ~ 1, correlation=corAR1(form=~year),
        na.action=na.omit,control = list(singular.ok = TRUE),method = "ML", data=my_site_age1) 
# determine significance via LRT test (model comparison)
anova(M1, M2)
output_comparison<-anova(M1, M2)
output_comparison[2,"p-value"]
M3 <- gls(BIASmean ~ year, correlation=corAR1(form=~year),
          na.action=na.omit,control = list(singular.ok = TRUE),method = "REML", data=my_site_age1) 
summary(M3)
coef_value<-summary(M3)$coefficients
coef_value[["year"]]

# To extract stand error of slope:
summary(M3)$tTable[2,2] 

# calculate increase rate for specific site
# extract fitted values for the first and last year of sampling
F1<-fitted(M3)
F1
(2.7808249-0.2481430 )/0.2481430 *100 # 1021% increase from 2002 to 2023  :0
# visual check:
visreg(M3)
plot(M3)

# to avoid lack of convergence I have to remove NA: (no matters if I have NA in first_year, as I won't need those locations)
stsp_with_years_NA<-na.omit(stsp_with_years) 

# 1)extract LRT test pvalue for all sites:
result_LRT <- vector("list")
for (sub.location in unique(stsp_with_years_NA$sub.location)) {
  my_site <- stsp_with_years_NA[stsp_with_years_NA$sub.location == sub.location, ]
  M1 <- gls(BIASmean ~ year, correlation=corAR1(form=~year),
            na.action=na.omit,control = list(singular.ok = TRUE),method = "ML", data=my_site) 
  M2 <- gls(BIASmean ~ 1, correlation=corAR1(form=~year),
            na.action=na.omit,control = list(singular.ok = TRUE),method = "ML", data=my_site)
  anova(M1, M2)
  output_comparison<-anova(M1, M2)
  result_LRT[[sub.location]] <-output_comparison[2,"p-value"] # I need to index whatever object I m storing the value 
}

result_LRT[[1]] #print the first object
head(result_LRT)

# convert it into a dataframe:
#head(do.call(rbind, result_LRT))
library(plyr); library(dplyr)
#head(rbind.fill(result_LRT))
#head(rbindlist(result_LRT))
LRT_matrix<-ldply(result_LRT, rbind)#best way
# rename variables in columns:
library(data.table)
setnames(LRT_matrix, old = c('.id','1'), new = c('sub.location','pvalue_LRT_stsp_whole_period'))
head(LRT_matrix)

# check how many p values are signif
check<-filter(LRT_matrix,pvalue_LRT_stsp_whole_period<0.05) # 7 out of 11

# 2) extract slope
result_slope <- vector("list")
for (sub.location in unique(stsp_with_years_NA$sub.location)) {
  my_site <- stsp_with_years_NA[stsp_with_years_NA$sub.location == sub.location, ]
  M3 <- gls(BIASmean ~ year, correlation=corAR1(form=~year),
            na.action=na.omit,control = list(singular.ok = TRUE),method = "REML", data=my_site)
  coef_value<-summary(M3)$coefficients
  result_slope[[sub.location]]<-coef_value[["year"]]
}

result_slope[[1]] #print the first object
head(result_slope)

# convert it into a dataframe:
Slope_matrix<-ldply(result_slope, rbind) 
# rename variables in columns:
setnames(Slope_matrix, old = c('.id','1'), new = c('sub.location','slope_year_stsp_whole_period'))
head(Slope_matrix)
# if ERROR, use:
#Slope_matrix<-do.call(rbind, result_slope) # not ideal but I found the way
#slope_year<-as.numeric(Slope_matrix[1:268])
#Site_ID_COORD<-names(result_slope)
#head(Site_ID_COORD)
#table_slopes<-cbind.data.frame(Site_ID_COORD,slope_year)
#head(table_slopes) # halleluja

# sort all as descending by site name:
detach(package:plyr)
table_LRT_pvalues<-LRT_matrix %>% arrange(desc(sub.location))
table_coeff<-Slope_matrix %>% arrange(desc(sub.location))
head(table_LRT_pvalues)
head(table_coeff)

# 4. merge slopes, pvalues
table_final_stsp_whole_period<- inner_join(table_LRT_pvalues,table_coeff, by = "sub.location")
head(table_final_stsp_whole_period)

# add categorical variable for slope with pos/neg/nonsignif levels:
attach(table_final_stsp_whole_period)
table_final_stsp_whole_period$trend_stsp_whole_period[pvalue_LRT_stsp_whole_period > 0.05] <- "No trend stsp whole period"
table_final_stsp_whole_period$trend_stsp_whole_period[pvalue_LRT_stsp_whole_period < 0.05 & slope_year_stsp_whole_period < 0] <- "Decline stsp whole period"
table_final_stsp_whole_period$trend_stsp_whole_period[pvalue_LRT_stsp_whole_period < 0.05 & slope_year_stsp_whole_period > 0] <- "Increase stsp whole period"
table_final_stsp_whole_period$all_trends_stsp_whole_period[slope_year_stsp_whole_period < 0] <- "all_declines stsp whole period"
table_final_stsp_whole_period$all_trends_stsp_whole_period[slope_year_stsp_whole_period > 0] <- "all_increases stsp whole period"
detach(table_final_stsp_whole_period)

table(table_final_stsp_whole_period$trend_stsp_whole_period)
table(table_final_stsp_whole_period$all_trends_stsp_whole_period)

ggplot(table_final_stsp_whole_period, aes(x = reorder(sub.location, slope_year_stsp_whole_period), y = slope_year_stsp_whole_period)) +
  geom_bar(stat = "identity", aes(fill = trend_stsp_whole_period)) +
  coord_flip() +
  theme_minimal() +
  labs(x = "Site", y = "Slope of stsp whole period") +
  scale_fill_manual(values = c("No trend stsp whole period" = "grey", "Decline stsp whole period" = "red", "Increase stsp whole period" = "blue")) +
  theme(legend.position = "bottom")

# merge
table_final5<- left_join(table_final4,table_final_stsp, by = "sub.location")
table_final6<- left_join(table_final5,table_final_stsp_whole_period, by = "sub.location")

# subset with only significant trends:
table_final6_signif<-table_final6 %>%
  filter(pvalue_LRT < 0.05)

colnames(table_final6)




##### calculate slopes and p values of temporal trends also for conspecifics and cyprininds ####

### FOR SLOPES OVER THE WHOLE PERIOD (2002-2023): to do

### FOR SLOPES OVER THE YEARS OF EACH TIME SERIE:

# WHERE TO FIND TIME SERIES OF CONSPECIFICS and cyprininds: gillnets_pool_lag_time 
# WHICH are THE VARIABLES? CPUE_Abborre_less25 and CPUE_Abborre_25andabove and cyprinids

# Step 1: make a subset with conspeicfics and cypriningds time series and Join the year range info from range_years_subset7 
CPUE_Abborre_with_years <- gillnets_pool_lag_time %>%
  select(location, sub.location, year,CPUE_Abborre_less25, CPUE_Abborre_25andabove, totCPUE_Abborre, avg_year_temp,
         cyprinids) %>%
  left_join(range_years_subset7 %>% select(location,sub.location, first_year, last_year), by = c("sub.location","location"))

# Step 2: Filter this based on the year range for each sub.location. Sublocation not included in the 
# range_years_subset7 are automatically excluded
filtered_CPUE_Abborre <- CPUE_Abborre_with_years %>%
  filter(year >= first_year & year <= last_year)

#### calculate slopes and SE for CPUE_Abborre_less25 in the time range of (perch) time series:####

# check if there is autocorrelation, to know whether to include year as random or not: 
# new addition: don't include a correlation str if not necessary. test for residual autocorrelation and/or
# run models without random and see how much difference there is

# check model for single site
unique(filtered_CPUE_Abborre$sub.location)
my_site_age1 <- filtered_CPUE_Abborre[filtered_CPUE_Abborre$sub.location == "Asköfjärden", ] # ok, no autocorr
my_site_age1 <- filtered_CPUE_Abborre[filtered_CPUE_Abborre$sub.location == "Vaxholm", ] # ok, no autocorr
my_site_age1 <- filtered_CPUE_Abborre[filtered_CPUE_Abborre$sub.location == "Finbo, Åland", ] #ok, no autocorr
my_site_age1 <- filtered_CPUE_Abborre[filtered_CPUE_Abborre$sub.location == "Forsmark", ] # ok, no autocorr
my_site_age1 <- filtered_CPUE_Abborre[filtered_CPUE_Abborre$sub.location == "Gaviksfjärden", ] # ok, no autocorr
my_site_age1 <- filtered_CPUE_Abborre[filtered_CPUE_Abborre$sub.location == "Holmön", ] # ok, no autocorr
my_site_age1 <- filtered_CPUE_Abborre[filtered_CPUE_Abborre$sub.location == "Kinnbäcksfjärden", ] # ok, no autocorr
my_site_age1 <- filtered_CPUE_Abborre[filtered_CPUE_Abborre$sub.location == "Kumlinge, Åland", ] # ok, no autocorr
my_site_age1 <- filtered_CPUE_Abborre[filtered_CPUE_Abborre$sub.location == "Lagnö", ]  # ok, no autocorr
my_site_age1 <- filtered_CPUE_Abborre[filtered_CPUE_Abborre$sub.location == "Långvindsfjärden", ] # ok, no autocorr
my_site_age1 <- filtered_CPUE_Abborre[filtered_CPUE_Abborre$sub.location == "Norrbyn", ]# ok, no autocorr
my_site_age1 <- filtered_CPUE_Abborre[filtered_CPUE_Abborre$sub.location == "Råneå", ] #ok, no autocorr
my_site_age1 <- filtered_CPUE_Abborre[filtered_CPUE_Abborre$sub.location == "Karlskrona Ö skärgård", ] # ok, no autocorr

M1<-lm(CPUE_Abborre_less25 ~ year, 
       na.action=na.omit, data=my_site_age1) 
summary(M1)
#plot(M1)
E1<-resid(M1)
acf(E1)
# or
my_site_age1$E1<-resid(M1)
plot(E1~year, data=my_site_age1)
acf(my_site_age1$E1) # Significant spikes outside the blue bands suggest autocorrelation at those lags.
# install.packages("lmtest")
library(lmtest)
dwtest(M1)  # Durbin–Watson test
# DW ≈ 2: no autocorrelation.DW < 2: positive autocorrelation.DW > 2: negative autocorrelation.Check the p-value to assess significance.
# Alternatively:
library(car)
durbinWatsonTest(M1)  # from 'car' package, can consider higher lags
# Breusch–Godfrey test (general autocorrelation, higher lags). Use this to test for autocorrelation at one or more lags
# Test up to lag 4, adjust 'order' to what makes sense for your data
bgtest(M1, order = 4) # If the p-value is small, residuals show autocorrelation up to the specified lag.
# Box.test with Ljung-Box, test up to lag 10 (adjust as needed)
Box.test(my_site_age1$E1, lag = 10, type = "Ljung-Box") # Small p-value indicates residual autocorrelation across the tested lags.

# extract slope coeff and SE: no need of corr str! (Hence for LRT)

# check model for single site
my_site_age1 <- filtered_CPUE_Abborre[filtered_CPUE_Abborre$sub.location == "Vaxholm", ] #
M1<-lm(CPUE_Abborre_less25 ~ year, 
       na.action=na.omit, data=my_site_age1) 
summary(M1)
coef_value<-summary(M1)$coefficients
coef_value[2]
coef_value[4]

# 1) extract slope
# to avoid lack of convergence I have to remove NA:
# filtered_CPUE_Abborre_NA<-na.omit(filtered_CPUE_Abborre) 

result_slope_abbo_less25 <- vector("list")
for (sub.location in unique(filtered_CPUE_Abborre$sub.location)) {
  my_site <- filtered_CPUE_Abborre[filtered_CPUE_Abborre$sub.location == sub.location, ]
  M3 <- lm(CPUE_Abborre_less25 ~ year, na.action=na.omit, data=my_site)
  coef_value<-summary(M3)$coefficients[2]
  result_slope_abbo_less25[[sub.location]]<-coef_value # I need to index whatever object I m storing the value 
}

result_slope_abbo_less25[[1]] #print the first object
head(result_slope_abbo_less25)

# convert it into a dataframe:
library(plyr); library(dplyr)
Slope_matrix_abbo_less25<-ldply(result_slope_abbo_less25, rbind) 
# rename variables in columns:
setnames(Slope_matrix_abbo_less25, old = c('.id','1'), new = c('sub.location','slope_abbo_less25'))
head(Slope_matrix_abbo_less25)

# 2) extract SE:
result_SE_abbo_less25 <- vector("list")
for (sub.location in unique(filtered_CPUE_Abborre$sub.location)) {
  my_site <- filtered_CPUE_Abborre[filtered_CPUE_Abborre$sub.location == sub.location, ]
  M3 <- lm(CPUE_Abborre_less25 ~ year, na.action=na.omit, data=my_site)
  se_value<-summary(M3)$coefficients[4]
  result_SE_abbo_less25[[sub.location]]<-se_value # I need to index whatever object I m storing the value 
}

result_SE_abbo_less25[[1]] #print the first object
head(result_SE_abbo_less25)

# convert it into a dataframe:
SE_matrix_abbo_less25<-ldply(result_SE_abbo_less25, rbind) 
# rename variables in columns:
setnames(SE_matrix_abbo_less25, old = c('.id','1'), new = c('sub.location','SE_abbo_less25'))
head(SE_matrix_abbo_less25)
# if ERROR, use:
#Slope_matrix<-do.call(rbind, result_slope) # not ideal but I found the way
#slope_year<-as.numeric(Slope_matrix[1:268])
#Site_ID_COORD<-names(result_slope)
#head(Site_ID_COORD)
#table_slopes<-cbind.data.frame(Site_ID_COORD,slope_year)
#head(table_slopes) # halleluja

#### calculate slopes and SE for CPUE_Abborre_25andabove in the time range of (perch) time series:####

# check if there is autocorrelation, to know whether to include year as random or not: 
# new addition: don't include a correlation str if not necessary. test for residual autocorrelation and/or
# run models without random and see how much difference there is

# check model for single site
unique(filtered_CPUE_Abborre$sub.location)
my_site_age1 <- filtered_CPUE_Abborre[filtered_CPUE_Abborre$sub.location == "Asköfjärden", ] # ok, no autocorr
my_site_age1 <- filtered_CPUE_Abborre[filtered_CPUE_Abborre$sub.location == "Vaxholm", ] # ok, no autocorr
my_site_age1 <- filtered_CPUE_Abborre[filtered_CPUE_Abborre$sub.location == "Finbo, Åland", ] #ok, no autocorr
my_site_age1 <- filtered_CPUE_Abborre[filtered_CPUE_Abborre$sub.location == "Forsmark", ] # ok, no autocorr
my_site_age1 <- filtered_CPUE_Abborre[filtered_CPUE_Abborre$sub.location == "Gaviksfjärden", ] # ok, no autocorr
my_site_age1 <- filtered_CPUE_Abborre[filtered_CPUE_Abborre$sub.location == "Holmön", ] # ok, no autocorr
my_site_age1 <- filtered_CPUE_Abborre[filtered_CPUE_Abborre$sub.location == "Kinnbäcksfjärden", ] # ok, no autocorr
my_site_age1 <- filtered_CPUE_Abborre[filtered_CPUE_Abborre$sub.location == "Kumlinge, Åland", ] # ok, no autocorr
my_site_age1 <- filtered_CPUE_Abborre[filtered_CPUE_Abborre$sub.location == "Lagnö", ]  # ok, no autocorr
my_site_age1 <- filtered_CPUE_Abborre[filtered_CPUE_Abborre$sub.location == "Långvindsfjärden", ] # ok, no autocorr
my_site_age1 <- filtered_CPUE_Abborre[filtered_CPUE_Abborre$sub.location == "Norrbyn", ]# ok, no autocorr
my_site_age1 <- filtered_CPUE_Abborre[filtered_CPUE_Abborre$sub.location == "Råneå", ] #ok, no autocorr
my_site_age1 <- filtered_CPUE_Abborre[filtered_CPUE_Abborre$sub.location == "Karlskrona Ö skärgård", ] # ok, no autocorr

M1<-lm(CPUE_Abborre_25andabove ~ year, 
       na.action=na.omit, data=my_site_age1) 
summary(M1)
#plot(M1)
E1<-resid(M1)
acf(E1)
# or
my_site_age1$E1<-resid(M1)
plot(E1~year, data=my_site_age1)
acf(my_site_age1$E1) # Significant spikes outside the blue bands suggest autocorrelation at those lags.
# install.packages("lmtest")
library(lmtest)
dwtest(M1)  # Durbin–Watson test
# DW ≈ 2: no autocorrelation.DW < 2: positive autocorrelation.DW > 2: negative autocorrelation.Check the p-value to assess significance.
# Alternatively:
library(car)
durbinWatsonTest(M1)  # from 'car' package, can consider higher lags
# Breusch–Godfrey test (general autocorrelation, higher lags). Use this to test for autocorrelation at one or more lags
# Test up to lag 4, adjust 'order' to what makes sense for your data
bgtest(M1, order = 4) # If the p-value is small, residuals show autocorrelation up to the specified lag.
# Box.test with Ljung-Box, test up to lag 10 (adjust as needed)
Box.test(my_site_age1$E1, lag = 10, type = "Ljung-Box") # Small p-value indicates residual autocorrelation across the tested lags.

# extract slope coeff and SE: no need of corr str! (Hence for LRT)

# check model for single site
my_site_age1 <- filtered_CPUE_Abborre[filtered_CPUE_Abborre$sub.location == "Vaxholm", ] #
M1<-lm(CPUE_Abborre_25andabove ~ year, 
       na.action=na.omit, data=my_site_age1) 
summary(M1)
coef_value<-summary(M1)$coefficients
coef_value[2]
coef_value[4]

# 1) extract slope
# to avoid lack of convergence I have to remove NA:
# filtered_CPUE_Abborre_NA<-na.omit(filtered_CPUE_Abborre) 

result_slope_abbo_25andabove <- vector("list")
for (sub.location in unique(filtered_CPUE_Abborre$sub.location)) {
  my_site <- filtered_CPUE_Abborre[filtered_CPUE_Abborre$sub.location == sub.location, ]
  M3 <- lm(CPUE_Abborre_25andabove ~ year, na.action=na.omit, data=my_site)
  coef_value<-summary(M3)$coefficients[2]
  result_slope_abbo_25andabove[[sub.location]]<-coef_value # I need to index whatever object I m storing the value 
}

result_slope_abbo_25andabove[[1]] #print the first object
head(result_slope_abbo_25andabove)

# convert it into a dataframe:
library(plyr); library(dplyr)
Slope_matrix_abbo_25andabove<-ldply(result_slope_abbo_25andabove, rbind) 
# rename variables in columns:
setnames(Slope_matrix_abbo_25andabove, old = c('.id','1'), new = c('sub.location','slope_abbo_25andabove'))
head(Slope_matrix_abbo_25andabove)

# 2) extract SE:
result_SE_abbo_25andabove <- vector("list")
for (sub.location in unique(filtered_CPUE_Abborre$sub.location)) {
  my_site <- filtered_CPUE_Abborre[filtered_CPUE_Abborre$sub.location == sub.location, ]
  M3 <- lm(CPUE_Abborre_25andabove ~ year, na.action=na.omit, data=my_site)
  se_value<-summary(M3)$coefficients[4]
  result_SE_abbo_25andabove[[sub.location]]<-se_value # I need to index whatever object I m storing the value 
}

result_SE_abbo_25andabove[[1]] #print the first object
head(result_SE_abbo_25andabove)

# convert it into a dataframe:
SE_matrix_abbo_25andabove<-ldply(result_SE_abbo_25andabove, rbind) 
# rename variables in columns:
setnames(SE_matrix_abbo_25andabove, old = c('.id','1'), new = c('sub.location','SE_abbo_25andabove'))
head(SE_matrix_abbo_25andabove)
# if ERROR, use:
#Slope_matrix<-do.call(rbind, result_slope) # not ideal but I found the way
#slope_year<-as.numeric(Slope_matrix[1:268])
#Site_ID_COORD<-names(result_slope)
#head(Site_ID_COORD)
#table_slopes<-cbind.data.frame(Site_ID_COORD,slope_year)
#head(table_slopes) # halleluja

#### calculate slopes and SE for ciprinids in the time range of (perch) time series:####

# check if there is autocorrelation, to know whether to include year as random or not: 
# new addition: don't include a correlation str if not necessary. test for residual autocorrelation and/or
# run models without random and see how much difference there is

# check model for single site
unique(filtered_CPUE_Abborre$sub.location)
my_site_age1 <- filtered_CPUE_Abborre[filtered_CPUE_Abborre$sub.location == "Asköfjärden", ] # ok, no autocorr
my_site_age1 <- filtered_CPUE_Abborre[filtered_CPUE_Abborre$sub.location == "Vaxholm", ] # ok, no autocorr
my_site_age1 <- filtered_CPUE_Abborre[filtered_CPUE_Abborre$sub.location == "Finbo, Åland", ] #ok, no autocorr
my_site_age1 <- filtered_CPUE_Abborre[filtered_CPUE_Abborre$sub.location == "Forsmark", ] # ok, no autocorr
my_site_age1 <- filtered_CPUE_Abborre[filtered_CPUE_Abborre$sub.location == "Gaviksfjärden", ] # ok, no autocorr
my_site_age1 <- filtered_CPUE_Abborre[filtered_CPUE_Abborre$sub.location == "Holmön", ] # ok, no autocorr
my_site_age1 <- filtered_CPUE_Abborre[filtered_CPUE_Abborre$sub.location == "Kinnbäcksfjärden", ] # ok, no autocorr
my_site_age1 <- filtered_CPUE_Abborre[filtered_CPUE_Abborre$sub.location == "Kumlinge, Åland", ] # ok, no autocorr
my_site_age1 <- filtered_CPUE_Abborre[filtered_CPUE_Abborre$sub.location == "Lagnö", ]  # ok, no autocorr
my_site_age1 <- filtered_CPUE_Abborre[filtered_CPUE_Abborre$sub.location == "Långvindsfjärden", ] # ok, no autocorr
my_site_age1 <- filtered_CPUE_Abborre[filtered_CPUE_Abborre$sub.location == "Norrbyn", ]# ok, no autocorr
my_site_age1 <- filtered_CPUE_Abborre[filtered_CPUE_Abborre$sub.location == "Råneå", ] #ok, no autocorr
my_site_age1 <- filtered_CPUE_Abborre[filtered_CPUE_Abborre$sub.location == "Karlskrona Ö skärgård", ] # ok, no autocorr

M1<-lm(cyprinids ~ year, 
       na.action=na.omit, data=my_site_age1) 
summary(M1)
#plot(M1)
E1<-resid(M1)
acf(E1)
# or
my_site_age1$E1<-resid(M1)
plot(E1~year, data=my_site_age1)
acf(my_site_age1$E1) # Significant spikes outside the blue bands suggest autocorrelation at those lags.
# install.packages("lmtest")
library(lmtest)
dwtest(M1)  # Durbin–Watson test
# DW ≈ 2: no autocorrelation.DW < 2: positive autocorrelation.DW > 2: negative autocorrelation.Check the p-value to assess significance.
# Alternatively:
library(car)
durbinWatsonTest(M1)  # from 'car' package, can consider higher lags
# Breusch–Godfrey test (general autocorrelation, higher lags). Use this to test for autocorrelation at one or more lags
# Test up to lag 4, adjust 'order' to what makes sense for your data
bgtest(M1, order = 4) # If the p-value is small, residuals show autocorrelation up to the specified lag.
# Box.test with Ljung-Box, test up to lag 10 (adjust as needed)
Box.test(my_site_age1$E1, lag = 10, type = "Ljung-Box") # Small p-value indicates residual autocorrelation across the tested lags.

# extract slope coeff and SE: no need of corr str! (Hence for LRT)

# check model for single site
my_site_age1 <- filtered_CPUE_Abborre[filtered_CPUE_Abborre$sub.location == "Vaxholm", ] #
M1<-lm(cyprinids ~ year, 
       na.action=na.omit, data=my_site_age1) 
summary(M1)
coef_value<-summary(M1)$coefficients
coef_value[2]
coef_value[4]

# 1) extract slope
# to avoid lack of convergence I have to remove NA:
# filtered_CPUE_Abborre_NA<-na.omit(filtered_CPUE_Abborre) 

result_slope_cyprinids <- vector("list")
for (sub.location in unique(filtered_CPUE_Abborre$sub.location)) {
  my_site <- filtered_CPUE_Abborre[filtered_CPUE_Abborre$sub.location == sub.location, ]
  M3 <- lm(cyprinids ~ year, na.action=na.omit, data=my_site)
  coef_value<-summary(M3)$coefficients[2]
  result_slope_cyprinids[[sub.location]]<-coef_value # I need to index whatever object I m storing the value 
}

result_slope_cyprinids[[1]] #print the first object
head(result_slope_cyprinids)

# convert it into a dataframe:
library(plyr); library(dplyr)
Slope_matrix_cyprinids<-ldply(result_slope_cyprinids, rbind) 
# rename variables in columns:
setnames(Slope_matrix_cyprinids, old = c('.id','1'), new = c('sub.location','slope_cyprinids'))
head(Slope_matrix_cyprinids)

# 2) extract SE:
result_SE_cyprinids <- vector("list")
for (sub.location in unique(filtered_CPUE_Abborre$sub.location)) {
  my_site <- filtered_CPUE_Abborre[filtered_CPUE_Abborre$sub.location == sub.location, ]
  M3 <- lm(cyprinids ~ year, na.action=na.omit, data=my_site)
  se_value<-summary(M3)$coefficients[4]
  result_SE_cyprinids[[sub.location]]<-se_value # I need to index whatever object I m storing the value 
}

result_SE_cyprinids[[1]] #print the first object
head(result_SE_cyprinids)

# convert it into a dataframe:
SE_matrix_cyprinids<-ldply(result_SE_cyprinids, rbind) 
# rename variables in columns:
setnames(SE_matrix_cyprinids, old = c('.id','1'), new = c('sub.location','SE_cyprinids'))
head(SE_matrix_cyprinids)
# if ERROR, use:
#Slope_matrix<-do.call(rbind, result_slope) # not ideal but I found the way
#slope_year<-as.numeric(Slope_matrix[1:268])
#Site_ID_COORD<-names(result_slope)
#head(Site_ID_COORD)
#table_slopes<-cbind.data.frame(Site_ID_COORD,slope_year)
#head(table_slopes) # halleluja


# sort all as descending by site name:
detach(package:plyr)
table_coeff_abbo_less25<-Slope_matrix_abbo_less25 %>% arrange(desc(sub.location))
table_SE_abbo_less25<-SE_matrix_abbo_less25 %>% arrange(desc(sub.location))
table_coeff_abbo_25andabove<-Slope_matrix_abbo_25andabove %>% arrange(desc(sub.location))
table_SE_abbo_25andabove<-SE_matrix_abbo_25andabove %>% arrange(desc(sub.location))
table_coeff_cyprinids<-Slope_matrix_cyprinids %>% arrange(desc(sub.location))
table_SE_cyprinids<-SE_matrix_cyprinids %>% arrange(desc(sub.location))
head(table_coeff_abbo_less25)
head(table_SE_abbo_less25)
head(table_coeff_abbo_25andabove)
head(table_SE_abbo_25andabove)
head(table_coeff_cyprinids)
head(table_SE_cyprinids)

# merge all
table_final_abbo_less25<- inner_join(table_coeff_abbo_less25,table_SE_abbo_less25, by = "sub.location")
table_final_abbo_25andabove<- inner_join(table_coeff_abbo_25andabove,table_SE_abbo_25andabove, by = "sub.location")
table_final_cyprinids<- inner_join(table_coeff_cyprinids,table_SE_cyprinids, by = "sub.location")
table_final_abbo_cyprinids<- inner_join(table_final_abbo_less25,table_final_abbo_25andabove, by = "sub.location")
table_final_abbo_cyprinids1<- inner_join(table_final_abbo_cyprinids,table_final_cyprinids, by = "sub.location")
table_final_abbo_cyprinids1


##### calculate slopes and p values of temporal trends also for temp variables ####

### FOR SLOPES OVER THE YEARS OF EACH TIME SERIE: 

# WHERE TO FIND TIME SERIES OF temp var: temp_satellite_all
# WHICH are THE VARIABLES? 
# dd_year
# avg_temp_year
# avg_temp_summer
# avg_temp_winter
# n_days_exceeding_10_year
# first_day_exceeding_10_julian

# Step 1: make a subset with temp time series and Join the year range info from range_years_subset7 
temp_satellite_all_with_years <- temp_satellite_all %>%
  left_join(range_years_subset7 %>% select(location,sub.location, first_year, last_year), by = c("sub.location","location"))

# Step 2: Filter this based on the year range for each sub.location. Sublocation not included in the 
# range_years_subset7 are automatically excluded
filtered_temp_satellite_all <- temp_satellite_all_with_years %>%
  filter(year >= first_year & year <= last_year)

#### calculate slopes and SE for dd_year in the time range of (perch) time series:####
# check if there is autocorrelation, to know whether to include year as random or not: 
# new addition: don't include a correlation str if not necessary. test for residual autocorrelation and/or
# run models without random and see how much difference there is

# check model for single site
unique(filtered_temp_satellite_all$sub.location)
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Asköfjärden", ] # ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Vaxholm", ] # ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Finbo, Åland", ] #ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Forsmark", ] # ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Gaviksfjärden", ] # ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Holmön", ] # ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Kinnbäcksfjärden", ] # ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Kumlinge, Åland", ] # ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Lagnö", ]  # ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Långvindsfjärden", ] # ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Norrbyn", ]# ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Råneå", ] #ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Karlskrona Ö skärgård", ] # ok, no autocorr

M1<-lm(dd_year ~ year, 
       na.action=na.omit, data=my_site_age1) 
summary(M1)
#plot(M1)
E1<-resid(M1)
acf(E1)
# or
my_site_age1$E1<-resid(M1)
plot(E1~year, data=my_site_age1)
acf(my_site_age1$E1) # Significant spikes outside the blue bands suggest autocorrelation at those lags.
# install.packages("lmtest")
library(lmtest)
dwtest(M1)  # Durbin–Watson test
# DW ≈ 2: no autocorrelation.DW < 2: positive autocorrelation.DW > 2: negative autocorrelation.Check the p-value to assess significance.
# Alternatively:
library(car)
durbinWatsonTest(M1)  # from 'car' package, can consider higher lags
# Breusch–Godfrey test (general autocorrelation, higher lags). Use this to test for autocorrelation at one or more lags
# Test up to lag 4, adjust 'order' to what makes sense for your data
bgtest(M1, order = 4) # If the p-value is small, residuals show autocorrelation up to the specified lag.
# Box.test with Ljung-Box, test up to lag 10 (adjust as needed)
Box.test(my_site_age1$E1, lag = 10, type = "Ljung-Box") # Small p-value indicates residual autocorrelation across the tested lags.

# extract slope coeff and SE: no need of corr str! (Hence for LRT)

# check model for single site
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Vaxholm", ] #
M1<-lm(dd_year ~ year, 
       na.action=na.omit, data=my_site_age1) 
summary(M1)
coef_value<-summary(M1)$coefficients
coef_value[2]
coef_value[4]

# 1) extract slope
# to avoid lack of convergence I have to remove NA:
# filtered_CPUE_Abborre_NA<-na.omit(filtered_CPUE_Abborre) 

result_slope_dd_year <- vector("list")
for (sub.location in unique(filtered_temp_satellite_all$sub.location)) {
  my_site <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == sub.location, ]
  M3 <- lm(dd_year ~ year, na.action=na.omit, data=my_site)
  coef_value<-summary(M3)$coefficients[2]
  result_slope_dd_year[[sub.location]]<-coef_value # I need to index whatever object I m storing the value 
}

result_slope_dd_year[[1]] #print the first object
head(result_slope_dd_year)

# convert it into a dataframe:
library(plyr); library(dplyr)
Slope_matrix_dd_year<-ldply(result_slope_dd_year, rbind) 
# rename variables in columns:
setnames(Slope_matrix_dd_year, old = c('.id','1'), new = c('sub.location','slope_dd_year'))
head(Slope_matrix_dd_year)

# 2) extract SE:
result_SE_dd_year <- vector("list")
for (sub.location in unique(filtered_temp_satellite_all$sub.location)) {
  my_site <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == sub.location, ]
  M3 <- lm(dd_year ~ year, na.action=na.omit, data=my_site)
  se_value<-summary(M3)$coefficients[4]
  result_SE_dd_year[[sub.location]]<-se_value # I need to index whatever object I m storing the value 
}

result_SE_dd_year[[1]] #print the first object
head(result_SE_dd_year)

# convert it into a dataframe:
SE_matrix_dd_year<-ldply(result_SE_dd_year, rbind) 
# rename variables in columns:
setnames(SE_matrix_dd_year, old = c('.id','1'), new = c('sub.location','SE_dd_year'))
head(SE_matrix_dd_year)
# if ERROR, use:
#Slope_matrix<-do.call(rbind, result_slope) # not ideal but I found the way
#slope_year<-as.numeric(Slope_matrix[1:268])
#Site_ID_COORD<-names(result_slope)
#head(Site_ID_COORD)
#table_slopes<-cbind.data.frame(Site_ID_COORD,slope_year)
#head(table_slopes) # halleluja


#### calculate slopes and SE for avg_temp_year in the time range of (perch) time series:####
# check if there is autocorrelation, to know whether to include year as random or not: 
# new addition: don't include a correlation str if not necessary. test for residual autocorrelation and/or
# run models without random and see how much difference there is

# check model for single site
unique(filtered_temp_satellite_all$sub.location)
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Asköfjärden", ] # ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Vaxholm", ] # ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Finbo, Åland", ] #ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Forsmark", ] # ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Gaviksfjärden", ] # ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Holmön", ] # ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Kinnbäcksfjärden", ] # ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Kumlinge, Åland", ] # ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Lagnö", ]  # ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Långvindsfjärden", ] # ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Norrbyn", ]# ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Råneå", ] #ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Karlskrona Ö skärgård", ] # ok, no autocorr

M1<-lm(avg_temp_year ~ year, 
       na.action=na.omit, data=my_site_age1) 
summary(M1)
#plot(M1)
E1<-resid(M1)
acf(E1)
# or
my_site_age1$E1<-resid(M1)
plot(E1~year, data=my_site_age1)
acf(my_site_age1$E1) # Significant spikes outside the blue bands suggest autocorrelation at those lags.
# install.packages("lmtest")
library(lmtest)
dwtest(M1)  # Durbin–Watson test
# DW ≈ 2: no autocorrelation.DW < 2: positive autocorrelation.DW > 2: negative autocorrelation.Check the p-value to assess significance.
# Alternatively:
library(car)
durbinWatsonTest(M1)  # from 'car' package, can consider higher lags
# Breusch–Godfrey test (general autocorrelation, higher lags). Use this to test for autocorrelation at one or more lags
# Test up to lag 4, adjust 'order' to what makes sense for your data
bgtest(M1, order = 4) # If the p-value is small, residuals show autocorrelation up to the specified lag.
# Box.test with Ljung-Box, test up to lag 10 (adjust as needed)
Box.test(my_site_age1$E1, lag = 10, type = "Ljung-Box") # Small p-value indicates residual autocorrelation across the tested lags.

# extract slope coeff and SE: no need of corr str! (Hence for LRT)

# check model for single site
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Vaxholm", ] #
M1<-lm(avg_temp_year ~ year, 
       na.action=na.omit, data=my_site_age1) 
summary(M1)
coef_value<-summary(M1)$coefficients
coef_value[2]
coef_value[4]

# 1) extract slope
# to avoid lack of convergence I have to remove NA:
# filtered_CPUE_Abborre_NA<-na.omit(filtered_CPUE_Abborre) 

result_slope_avg_temp_year <- vector("list")
for (sub.location in unique(filtered_temp_satellite_all$sub.location)) {
  my_site <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == sub.location, ]
  M3 <- lm(avg_temp_year ~ year, na.action=na.omit, data=my_site)
  coef_value<-summary(M3)$coefficients[2]
  result_slope_avg_temp_year[[sub.location]]<-coef_value # I need to index whatever object I m storing the value 
}

result_slope_avg_temp_year[[1]] #print the first object
head(result_slope_avg_temp_year)

# convert it into a dataframe:
library(plyr); library(dplyr)
Slope_matrix_avg_temp_year<-ldply(result_slope_avg_temp_year, rbind) 
# rename variables in columns:
setnames(Slope_matrix_avg_temp_year, old = c('.id','1'), new = c('sub.location','slope_avg_temp_year'))
head(Slope_matrix_avg_temp_year)

# 2) extract SE:
result_SE_avg_temp_year <- vector("list")
for (sub.location in unique(filtered_temp_satellite_all$sub.location)) {
  my_site <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == sub.location, ]
  M3 <- lm(avg_temp_year ~ year, na.action=na.omit, data=my_site)
  se_value<-summary(M3)$coefficients[4]
  result_SE_avg_temp_year[[sub.location]]<-se_value # I need to index whatever object I m storing the value 
}

result_SE_avg_temp_year[[1]] #print the first object
head(result_SE_avg_temp_year)

# convert it into a dataframe:
SE_matrix_avg_temp_year<-ldply(result_SE_avg_temp_year, rbind) 
# rename variables in columns:
setnames(SE_matrix_avg_temp_year, old = c('.id','1'), new = c('sub.location','SE_avg_temp_year'))
head(SE_matrix_avg_temp_year)
# if ERROR, use:
#Slope_matrix<-do.call(rbind, result_slope) # not ideal but I found the way
#slope_year<-as.numeric(Slope_matrix[1:268])
#Site_ID_COORD<-names(result_slope)
#head(Site_ID_COORD)
#table_slopes<-cbind.data.frame(Site_ID_COORD,slope_year)
#head(table_slopes) # halleluja






#### calculate slopes and SE for avg_temp_summer in the time range of (perch) time series:####
# check if there is autocorrelation, to know whether to include year as random or not: 
# new addition: don't include a correlation str if not necessary. test for residual autocorrelation and/or
# run models without random and see how much difference there is

# check model for single site
unique(filtered_temp_satellite_all$sub.location)
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Asköfjärden", ] # ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Vaxholm", ] # ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Finbo, Åland", ] #ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Forsmark", ] # ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Gaviksfjärden", ] # ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Holmön", ] # ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Kinnbäcksfjärden", ] # ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Kumlinge, Åland", ] # ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Lagnö", ]  # ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Långvindsfjärden", ] # ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Norrbyn", ]# ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Råneå", ] #ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Karlskrona Ö skärgård", ] # ok, no autocorr

M1<-lm(avg_temp_summer ~ year, 
       na.action=na.omit, data=my_site_age1) 
summary(M1)
#plot(M1)
E1<-resid(M1)
acf(E1)
# or
my_site_age1$E1<-resid(M1)
plot(E1~year, data=my_site_age1)
acf(my_site_age1$E1) # Significant spikes outside the blue bands suggest autocorrelation at those lags.
# install.packages("lmtest")
library(lmtest)
dwtest(M1)  # Durbin–Watson test
# DW ≈ 2: no autocorrelation.DW < 2: positive autocorrelation.DW > 2: negative autocorrelation.Check the p-value to assess significance.
# Alternatively:
library(car)
durbinWatsonTest(M1)  # from 'car' package, can consider higher lags
# Breusch–Godfrey test (general autocorrelation, higher lags). Use this to test for autocorrelation at one or more lags
# Test up to lag 4, adjust 'order' to what makes sense for your data
bgtest(M1, order = 4) # If the p-value is small, residuals show autocorrelation up to the specified lag.
# Box.test with Ljung-Box, test up to lag 10 (adjust as needed)
Box.test(my_site_age1$E1, lag = 10, type = "Ljung-Box") # Small p-value indicates residual autocorrelation across the tested lags.

# extract slope coeff and SE: no need of corr str! (Hence for LRT)

# check model for single site
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Vaxholm", ] #
M1<-lm(avg_temp_summer ~ year, 
       na.action=na.omit, data=my_site_age1) 
summary(M1)
coef_value<-summary(M1)$coefficients
coef_value[2]
coef_value[4]

# 1) extract slope
# to avoid lack of convergence I have to remove NA:
# filtered_CPUE_Abborre_NA<-na.omit(filtered_CPUE_Abborre) 

result_slope_avg_temp_summer <- vector("list")
for (sub.location in unique(filtered_temp_satellite_all$sub.location)) {
  my_site <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == sub.location, ]
  M3 <- lm(avg_temp_summer ~ year, na.action=na.omit, data=my_site)
  coef_value<-summary(M3)$coefficients[2]
  result_slope_avg_temp_summer[[sub.location]]<-coef_value # I need to index whatever object I m storing the value 
}

result_slope_avg_temp_summer[[1]] #print the first object
head(result_slope_avg_temp_summer)

# convert it into a dataframe:
library(plyr); library(dplyr)
Slope_matrix_avg_temp_summer<-ldply(result_slope_avg_temp_summer, rbind) 
# rename variables in columns:
setnames(Slope_matrix_avg_temp_summer, old = c('.id','1'), new = c('sub.location','slope_avg_temp_summer'))
head(Slope_matrix_avg_temp_summer)

# 2) extract SE:
result_SE_avg_temp_summer <- vector("list")
for (sub.location in unique(filtered_temp_satellite_all$sub.location)) {
  my_site <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == sub.location, ]
  M3 <- lm(avg_temp_summer ~ year, na.action=na.omit, data=my_site)
  se_value<-summary(M3)$coefficients[4]
  result_SE_avg_temp_summer[[sub.location]]<-se_value # I need to index whatever object I m storing the value 
}

result_SE_avg_temp_summer[[1]] #print the first object
head(result_SE_avg_temp_summer)

# convert it into a dataframe:
SE_matrix_avg_temp_summer<-ldply(result_SE_avg_temp_summer, rbind) 
# rename variables in columns:
setnames(SE_matrix_avg_temp_summer, old = c('.id','1'), new = c('sub.location','SE_avg_temp_summer'))
head(SE_matrix_avg_temp_summer)
# if ERROR, use:
#Slope_matrix<-do.call(rbind, result_slope) # not ideal but I found the way
#slope_year<-as.numeric(Slope_matrix[1:268])
#Site_ID_COORD<-names(result_slope)
#head(Site_ID_COORD)
#table_slopes<-cbind.data.frame(Site_ID_COORD,slope_year)
#head(table_slopes) # halleluja

#### calculate slopes and SE for avg_temp_winter in the time range of (perch) time series:####
# check if there is autocorrelation, to know whether to include year as random or not: 
# new addition: don't include a correlation str if not necessary. test for residual autocorrelation and/or
# run models without random and see how much difference there is

# check model for single site
unique(filtered_temp_satellite_all$sub.location)
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Asköfjärden", ] # ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Vaxholm", ] # ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Finbo, Åland", ] #ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Forsmark", ] # ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Gaviksfjärden", ] # ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Holmön", ] # ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Kinnbäcksfjärden", ] # ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Kumlinge, Åland", ] # ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Lagnö", ]  # ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Långvindsfjärden", ] # ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Norrbyn", ]# ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Råneå", ] #ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Karlskrona Ö skärgård", ] # ok, no autocorr

M1<-lm(avg_temp_winter ~ year, 
       na.action=na.omit, data=my_site_age1) 
summary(M1)
#plot(M1)
E1<-resid(M1)
acf(E1)
# or
my_site_age1$E1<-resid(M1)
plot(E1~year, data=my_site_age1)
acf(my_site_age1$E1) # Significant spikes outside the blue bands suggest autocorrelation at those lags.
# install.packages("lmtest")
library(lmtest)
dwtest(M1)  # Durbin–Watson test
# DW ≈ 2: no autocorrelation.DW < 2: positive autocorrelation.DW > 2: negative autocorrelation.Check the p-value to assess significance.
# Alternatively:
library(car)
durbinWatsonTest(M1)  # from 'car' package, can consider higher lags
# Breusch–Godfrey test (general autocorrelation, higher lags). Use this to test for autocorrelation at one or more lags
# Test up to lag 4, adjust 'order' to what makes sense for your data
bgtest(M1, order = 4) # If the p-value is small, residuals show autocorrelation up to the specified lag.
# Box.test with Ljung-Box, test up to lag 10 (adjust as needed)
Box.test(my_site_age1$E1, lag = 10, type = "Ljung-Box") # Small p-value indicates residual autocorrelation across the tested lags.

# extract slope coeff and SE: no need of corr str! (Hence for LRT)

# check model for single site
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Vaxholm", ] #
M1<-lm(avg_temp_winter ~ year, 
       na.action=na.omit, data=my_site_age1) 
summary(M1)
coef_value<-summary(M1)$coefficients
coef_value[2]
coef_value[4]

# 1) extract slope
# to avoid lack of convergence I have to remove NA:
# filtered_CPUE_Abborre_NA<-na.omit(filtered_CPUE_Abborre) 

result_slope_avg_temp_winter <- vector("list")
for (sub.location in unique(filtered_temp_satellite_all$sub.location)) {
  my_site <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == sub.location, ]
  M3 <- lm(avg_temp_winter ~ year, na.action=na.omit, data=my_site)
  coef_value<-summary(M3)$coefficients[2]
  result_slope_avg_temp_winter[[sub.location]]<-coef_value # I need to index whatever object I m storing the value 
}

result_slope_avg_temp_winter[[1]] #print the first object
head(result_slope_avg_temp_winter)

# convert it into a dataframe:
library(plyr); library(dplyr)
Slope_matrix_avg_temp_winter<-ldply(result_slope_avg_temp_winter, rbind) 
# rename variables in columns:
setnames(Slope_matrix_avg_temp_winter, old = c('.id','1'), new = c('sub.location','slope_avg_temp_winter'))
head(Slope_matrix_avg_temp_winter)

# 2) extract SE:
result_SE_avg_temp_winter <- vector("list")
for (sub.location in unique(filtered_temp_satellite_all$sub.location)) {
  my_site <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == sub.location, ]
  M3 <- lm(avg_temp_winter ~ year, na.action=na.omit, data=my_site)
  se_value<-summary(M3)$coefficients[4]
  result_SE_avg_temp_winter[[sub.location]]<-se_value # I need to index whatever object I m storing the value 
}

result_SE_avg_temp_winter[[1]] #print the first object
head(result_SE_avg_temp_winter)

# convert it into a dataframe:
SE_matrix_avg_temp_winter<-ldply(result_SE_avg_temp_winter, rbind) 
# rename variables in columns:
setnames(SE_matrix_avg_temp_winter, old = c('.id','1'), new = c('sub.location','SE_avg_temp_winter'))
head(SE_matrix_avg_temp_winter)
# if ERROR, use:
#Slope_matrix<-do.call(rbind, result_slope) # not ideal but I found the way
#slope_year<-as.numeric(Slope_matrix[1:268])
#Site_ID_COORD<-names(result_slope)
#head(Site_ID_COORD)
#table_slopes<-cbind.data.frame(Site_ID_COORD,slope_year)
#head(table_slopes) # halleluja

#### calculate slopes and SE for n_days_exceeding_10_year in the time range of (perch) time series:####
# check if there is autocorrelation, to know whether to include year as random or not: 
# new addition: don't include a correlation str if not necessary. test for residual autocorrelation and/or
# run models without random and see how much difference there is

# check model for single site
unique(filtered_temp_satellite_all$sub.location)
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Asköfjärden", ] # ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Vaxholm", ] # ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Finbo, Åland", ] #ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Forsmark", ] # ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Gaviksfjärden", ] # ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Holmön", ] # ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Kinnbäcksfjärden", ] # ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Kumlinge, Åland", ] # ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Lagnö", ]  # ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Långvindsfjärden", ] # ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Norrbyn", ]# ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Råneå", ] #ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Karlskrona Ö skärgård", ] # ok, no autocorr

M1<-lm(n_days_exceeding_10_year ~ year, 
       na.action=na.omit, data=my_site_age1) 
summary(M1)
#plot(M1)
E1<-resid(M1)
acf(E1)
# or
my_site_age1$E1<-resid(M1)
plot(E1~year, data=my_site_age1)
acf(my_site_age1$E1) # Significant spikes outside the blue bands suggest autocorrelation at those lags.
# install.packages("lmtest")
library(lmtest)
dwtest(M1)  # Durbin–Watson test
# DW ≈ 2: no autocorrelation.DW < 2: positive autocorrelation.DW > 2: negative autocorrelation.Check the p-value to assess significance.
# Alternatively:
library(car)
durbinWatsonTest(M1)  # from 'car' package, can consider higher lags
# Breusch–Godfrey test (general autocorrelation, higher lags). Use this to test for autocorrelation at one or more lags
# Test up to lag 4, adjust 'order' to what makes sense for your data
bgtest(M1, order = 4) # If the p-value is small, residuals show autocorrelation up to the specified lag.
# Box.test with Ljung-Box, test up to lag 10 (adjust as needed)
Box.test(my_site_age1$E1, lag = 10, type = "Ljung-Box") # Small p-value indicates residual autocorrelation across the tested lags.

# extract slope coeff and SE: no need of corr str! (Hence for LRT)

# check model for single site
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Vaxholm", ] #
M1<-lm(n_days_exceeding_10_year ~ year, 
       na.action=na.omit, data=my_site_age1) 
summary(M1)
coef_value<-summary(M1)$coefficients
coef_value[2]
coef_value[4]

# 1) extract slope
# to avoid lack of convergence I have to remove NA:
# filtered_CPUE_Abborre_NA<-na.omit(filtered_CPUE_Abborre) 

result_slope_n_days_exceeding_10_year <- vector("list")
for (sub.location in unique(filtered_temp_satellite_all$sub.location)) {
  my_site <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == sub.location, ]
  M3 <- lm(n_days_exceeding_10_year ~ year, na.action=na.omit, data=my_site)
  coef_value<-summary(M3)$coefficients[2]
  result_slope_n_days_exceeding_10_year[[sub.location]]<-coef_value # I need to index whatever object I m storing the value 
}

result_slope_n_days_exceeding_10_year[[1]] #print the first object
head(result_slope_n_days_exceeding_10_year)

# convert it into a dataframe:
library(plyr); library(dplyr)
Slope_matrix_n_days_exceeding_10_year<-ldply(result_slope_n_days_exceeding_10_year, rbind) 
# rename variables in columns:
setnames(Slope_matrix_n_days_exceeding_10_year, old = c('.id','1'), new = c('sub.location','slope_n_days_exceeding_10_year'))
head(Slope_matrix_n_days_exceeding_10_year)

# 2) extract SE:
result_SE_n_days_exceeding_10_year <- vector("list")
for (sub.location in unique(filtered_temp_satellite_all$sub.location)) {
  my_site <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == sub.location, ]
  M3 <- lm(n_days_exceeding_10_year ~ year, na.action=na.omit, data=my_site)
  se_value<-summary(M3)$coefficients[4]
  result_SE_n_days_exceeding_10_year[[sub.location]]<-se_value # I need to index whatever object I m storing the value 
}

result_SE_n_days_exceeding_10_year[[1]] #print the first object
head(result_SE_n_days_exceeding_10_year)

# convert it into a dataframe:
SE_matrix_n_days_exceeding_10_year<-ldply(result_SE_n_days_exceeding_10_year, rbind) 
# rename variables in columns:
setnames(SE_matrix_n_days_exceeding_10_year, old = c('.id','1'), new = c('sub.location','SE_n_days_exceeding_10_year'))
head(SE_matrix_n_days_exceeding_10_year)
# if ERROR, use:
#Slope_matrix<-do.call(rbind, result_slope) # not ideal but I found the way
#slope_year<-as.numeric(Slope_matrix[1:268])
#Site_ID_COORD<-names(result_slope)
#head(Site_ID_COORD)
#table_slopes<-cbind.data.frame(Site_ID_COORD,slope_year)
#head(table_slopes) # halleluja


#### calculate slopes and SE for first_day_exceeding_10_julian in the time range of (perch) time series:####
# check if there is autocorrelation, to know whether to include year as random or not: 
# new addition: don't include a correlation str if not necessary. test for residual autocorrelation and/or
# run models without random and see how much difference there is

# check model for single site
unique(filtered_temp_satellite_all$sub.location)
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Asköfjärden", ] # ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Vaxholm", ] # ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Finbo, Åland", ] #ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Forsmark", ] # ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Gaviksfjärden", ] # ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Holmön", ] # ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Kinnbäcksfjärden", ] # ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Kumlinge, Åland", ] # ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Lagnö", ]  # ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Långvindsfjärden", ] # ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Norrbyn", ]# ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Råneå", ] #ok, no autocorr
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Karlskrona Ö skärgård", ] # ok, no autocorr

M1<-lm(first_day_exceeding_10_julian ~ year, 
       na.action=na.omit, data=my_site_age1) 
summary(M1)
#plot(M1)
E1<-resid(M1)
acf(E1)
# or
my_site_age1$E1<-resid(M1)
plot(E1~year, data=my_site_age1)
acf(my_site_age1$E1) # Significant spikes outside the blue bands suggest autocorrelation at those lags.
# install.packages("lmtest")
library(lmtest)
dwtest(M1)  # Durbin–Watson test
# DW ≈ 2: no autocorrelation.DW < 2: positive autocorrelation.DW > 2: negative autocorrelation.Check the p-value to assess significance.
# Alternatively:
library(car)
durbinWatsonTest(M1)  # from 'car' package, can consider higher lags
# Breusch–Godfrey test (general autocorrelation, higher lags). Use this to test for autocorrelation at one or more lags
# Test up to lag 4, adjust 'order' to what makes sense for your data
bgtest(M1, order = 4) # If the p-value is small, residuals show autocorrelation up to the specified lag.
# Box.test with Ljung-Box, test up to lag 10 (adjust as needed)
Box.test(my_site_age1$E1, lag = 10, type = "Ljung-Box") # Small p-value indicates residual autocorrelation across the tested lags.

# extract slope coeff and SE: no need of corr str! (Hence for LRT)

# check model for single site
my_site_age1 <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == "Vaxholm", ] #
M1<-lm(first_day_exceeding_10_julian ~ year, 
       na.action=na.omit, data=my_site_age1) 
summary(M1)
coef_value<-summary(M1)$coefficients
coef_value[2]
coef_value[4]

# 1) extract slope
# to avoid lack of convergence I have to remove NA:
# filtered_CPUE_Abborre_NA<-na.omit(filtered_CPUE_Abborre) 

result_slope_first_day_exceeding_10_julian <- vector("list")
for (sub.location in unique(filtered_temp_satellite_all$sub.location)) {
  my_site <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == sub.location, ]
  M3 <- lm(first_day_exceeding_10_julian ~ year, na.action=na.omit, data=my_site)
  coef_value<-summary(M3)$coefficients[2]
  result_slope_first_day_exceeding_10_julian[[sub.location]]<-coef_value # I need to index whatever object I m storing the value 
}

result_slope_first_day_exceeding_10_julian[[1]] #print the first object
head(result_slope_first_day_exceeding_10_julian)

# convert it into a dataframe:
library(plyr); library(dplyr)
Slope_matrix_first_day_exceeding_10_julian<-ldply(result_slope_first_day_exceeding_10_julian, rbind) 
# rename variables in columns:
setnames(Slope_matrix_first_day_exceeding_10_julian, old = c('.id','1'), new = c('sub.location','slope_first_day_exceeding_10_julian'))
head(Slope_matrix_first_day_exceeding_10_julian)

# 2) extract SE:
result_SE_first_day_exceeding_10_julian <- vector("list")
for (sub.location in unique(filtered_temp_satellite_all$sub.location)) {
  my_site <- filtered_temp_satellite_all[filtered_temp_satellite_all$sub.location == sub.location, ]
  M3 <- lm(first_day_exceeding_10_julian ~ year, na.action=na.omit, data=my_site)
  se_value<-summary(M3)$coefficients[4]
  result_SE_first_day_exceeding_10_julian[[sub.location]]<-se_value # I need to index whatever object I m storing the value 
}

result_SE_first_day_exceeding_10_julian[[1]] #print the first object
head(result_SE_first_day_exceeding_10_julian)

# convert it into a dataframe:
SE_matrix_first_day_exceeding_10_julian<-ldply(result_SE_first_day_exceeding_10_julian, rbind) 
# rename variables in columns:
setnames(SE_matrix_first_day_exceeding_10_julian, old = c('.id','1'), new = c('sub.location','SE_first_day_exceeding_10_julian'))
head(SE_matrix_first_day_exceeding_10_julian)
# if ERROR, use:
#Slope_matrix<-do.call(rbind, result_slope) # not ideal but I found the way
#slope_year<-as.numeric(Slope_matrix[1:268])
#Site_ID_COORD<-names(result_slope)
#head(Site_ID_COORD)
#table_slopes<-cbind.data.frame(Site_ID_COORD,slope_year)
#head(table_slopes) # halleluja

# sort all as descending by site name:
detach(package:plyr)
table_coeff_dd_year<-Slope_matrix_dd_year %>% arrange(desc(sub.location))
table_SE_dd_year<-SE_matrix_dd_year %>% arrange(desc(sub.location))
table_coeff_avg_temp_year<-Slope_matrix_avg_temp_year %>% arrange(desc(sub.location))
c<-SE_matrix_avg_temp_year %>% arrange(desc(sub.location))
table_coeff_avg_temp_summer<-Slope_matrix_avg_temp_summer %>% arrange(desc(sub.location))
table_SE_avg_temp_summer<-SE_matrix_avg_temp_summer %>% arrange(desc(sub.location))
table_coeff_avg_temp_winter<-Slope_matrix_avg_temp_winter %>% arrange(desc(sub.location))
table_SE_avg_temp_winter<-SE_matrix_avg_temp_winter %>% arrange(desc(sub.location))
table_coeff_n_days_exceeding_10_year<-Slope_matrix_n_days_exceeding_10_year %>% arrange(desc(sub.location))
table_SE_n_days_exceeding_10_year<-SE_matrix_n_days_exceeding_10_year %>% arrange(desc(sub.location))
table_coeff_first_day_exceeding_10_julian<-Slope_matrix_first_day_exceeding_10_julian%>% arrange(desc(sub.location))
table_SE_first_day_exceeding_10_julian<-SE_matrix_first_day_exceeding_10_julian %>% arrange(desc(sub.location))

head(table_coeff_dd_year)
head(table_SE_dd_year)
head(table_coeff_avg_temp_year)
head(table_SE_avg_temp_year)
head(table_coeff_avg_temp_summer)
head(table_SE_avg_temp_summer)
head(table_coeff_avg_temp_winter)
head(table_SE_avg_temp_winter)
head(table_coeff_n_days_exceeding_10_year)
head(table_SE_n_days_exceeding_10_year)
head(table_coeff_first_day_exceeding_10_julian)
head(table_SE_first_day_exceeding_10_julian)

# merge all
table_final_temp <- table_coeff_dd_year %>%
  inner_join(table_SE_dd_year, by = "sub.location") %>%
  inner_join(table_coeff_avg_temp_year, by = "sub.location") %>%
  inner_join(table_SE_avg_temp_year, by = "sub.location")%>%
  inner_join(table_coeff_avg_temp_summer, by = "sub.location") %>%
  inner_join(table_SE_avg_temp_summer, by = "sub.location") %>%
  inner_join(table_coeff_avg_temp_winter, by = "sub.location")%>%
  inner_join(table_SE_avg_temp_winter, by = "sub.location") %>%
  inner_join(table_coeff_n_days_exceeding_10_year, by = "sub.location") %>%
  inner_join(table_SE_n_days_exceeding_10_year, by = "sub.location")%>%
  inner_join(table_coeff_first_day_exceeding_10_julian, by = "sub.location") %>%
  inner_join(table_SE_first_day_exceeding_10_julian, by = "sub.location")


##### model with slopes of covariates as explanatory  ####

# merge coeff from perch length with all coeff and SE from covariates:
# you need to add a variable in table_final1 that is "sub.location", it got lost after skipping the computations of 
# covariate means over the time
head(table_final1)
head(table_final_stsp)
head(table_final_abbo_cyprinids1)
head(table_final_temp)

library(stringr)

table_final2 <- table_final1 %>%
  mutate(
    sub.location = str_remove(sub.location_age, "_\\d+$"),
    age = str_extract(sub.location_age, "\\d+$") |> as.integer()
  )

# validate that all rows match the expected pattern
bad_rows <- !grepl("_\\d+$", table_final2$sub.location_age)
which(bad_rows)

# merge all
table_final3 <- table_final2 %>%
  inner_join(table_final_stsp, by = "sub.location") %>%
  inner_join(table_final_abbo_cyprinids1, by = "sub.location") %>%
  inner_join(table_final_temp, by = "sub.location")

# create one variable with values from abbo less 25 and 25 and above depending on the age of the response:
table_final3$slope_abbo_comparable_size <- ifelse(table_final3$age %in% c(2, 3), table_final3$slope_abbo_less25,
              ifelse(table_final3$age %in% c(4, 5), table_final3$slope_abbo_25andabove, NA))
# same for SE:
table_final3$SE_abbo_comparable_size <- ifelse(table_final3$age %in% c(2, 3), table_final3$SE_abbo_less25,
                                                  ifelse(table_final3$age %in% c(4, 5), table_final3$SE_abbo_25andabove, NA))

# export to excel:
library(openxlsx)
write.xlsx(table_final3, file="G:\\My Drive\\table_final3.xlsx",
           sheetName = "", colNames = TRUE, rowNames = TRUE, append = F)

# or: 
# install.packages("writexl")  # if needed
library(writexl)

# For a single data.frame:
write_xlsx(length_age12_stack_time_series7, path = "G:/My Drive/length_age12_stack_time_series7.xlsx")



#### exploration of models, number of explanatory and random factors ####
### beyond optimal model without interactions
M1<-lm(slope_year ~ age + slope_year_stsp + slope_abbo_comparable_size + slope_cyprinids 
       + slope_dd_year,
       weights = 1/(SE_slope)^2, na.action = na.omit,data=table_final3)
vif(M1)
cor.test(table_final3$slope_year_stsp,table_final3$slope_dd_year)
plot(table_final3$slope_year_stsp,table_final3$slope_dd_year)
# some collinearity between stsp and dd_lat - maybe not with other temp variable?
cor.test(table_final3$slope_year_stsp,table_final3$slope_avg_temp_year) # strong coll
cor.test(table_final3$slope_year_stsp,table_final3$slope_avg_temp_summer) # strong coll
cor.test(table_final3$slope_year_stsp,table_final3$slope_avg_temp_winter) # moderate coll
cor.test(table_final3$slope_year_stsp,table_final3$slope_n_days_exceeding_10_year) # moderate coll
cor.test(table_final3$slope_year_stsp,table_final3$slope_first_day_exceeding_10_julian) # low coll

# leave temp out for now, and also cyprinids, include interaction
M1<-lm(slope_year ~ age * slope_year_stsp + slope_abbo_comparable_size ,
       weights = 1/(SE_slope)^2, na.action = na.omit,data=table_final3)
summary(M1)


# testing if random factor is significant withouth weight. delete temp for now: it is
M0<-gls(slope_year ~ age + slope_year_stsp + slope_abbo_comparable_size,
        method = "REML", na.action = na.omit,data=table_final3)
M2<-lme(slope_year ~ age + slope_year_stsp + slope_abbo_comparable_size,
        random = ~1|sub.location,method = "REML",
        na.action = na.omit,data=table_final3)
anova(M0,M2)
anova.lme(M2, type = "marginal", adjustSigma = F) 
rsquared(M2)

# Most likely I will need a random factor, and the weight and including temp and maybe cyprinids in different models
# test also if slope_abbo_comparable_size perform better than the other abbo variables
# test different alternative temp variables

# 1) using lme4:
library(lme4)
m1 <- lmer(slope_year ~ age + slope_year_stsp + slope_abbo_comparable_size  + (1 | sub.location),
          data = table_final3,
          weights = 1 / (SE_slope^2),   # SE is per-observation standard error of y
          REML = TRUE)
summary(m1)

# 2) using nlme:
m_nlme <- lme(
  fixed  = slope_year ~ age + slope_year_stsp + slope_abbo_comparable_size,                 # fixed effects
  random = ~ 1 | sub.location,           # random intercept
  data   = table_final3,
  weights = varFixed(~ SE_slope^2),           # known residual variance ∝ SE^2
  method = "REML"
)

summary(m_nlme)

# 3) multilevel meta-analysis - great if y is an estimate with SE (for effect sizes estimated with a precision, SE)
library(metafor)
m_meta <- rma.mv(
  yi = slope_year,              # the estimate per unit
  V  = SE_slope^2,              # its sampling variance
  mods = ~ age + slope_year_stsp + slope_abbo_comparable_size,         # fixed effects (include interactions with *)
  random = ~ 1 | sub.location,   # random effect for location
  data = table_final3,
  method = "REML"
)

summary(m_meta)

# comparing with a modek withouth random factor:

m_meta2 <- rma.mv(
  yi = slope_year,              # the estimate per unit
  V  = SE_slope^2,              # its sampling variance
  mods = ~ age + slope_year_stsp + slope_abbo_comparable_size,         # fixed effects (include interactions with *)
  #random = ~ 1 | sub.location,   # random effect for location
  data = table_final3,
  method = "REML"
)

summary(m_meta2)
anova(m_meta,m_meta2) # signific

# let's go for (3)

# HOW MANY PREDICTORS TO INCLUDE IN THE MODEL?
# iF i USE the 10:1 rule of thumb, considering that I have 44 replicates,  I can include 4 factors + interactions 
# since each interaction represents one additional parameters
# however, if random factor is signif (and it is), I have to be more conservative
### calculate  effective sample size (ESS) to know how many predictors I can include:
# The effective sample size (ESS) in a mixed model accounts for the fact that observations within the same cluster
# (e.g., site) are correlated. the formula is: n(eff) = n/(1+(m-1)p), Where:
# n = total number of observations = 44
# m = average cluster size (observations per site) = 
# p = intra-class correlation (ICC), i.e., proportion of variance explained by the random effect
# and p is random effect variance (sigma site^2)/(sigma site^2+sigma residual^2)
# but sigma residual is not estimated with the meta-analysis because the residual (within‑effect)
# variance is fixed to the values I have given, i.e. SE_slope^2.
# hence, I use this formula:

Vi <- table_final3$SE_slope^2
tau2 <- m_meta$sigma2[1]           # random effect variance
mean_V <- mean(Vi, na.rm = TRUE)   # average sampling variance

ICC <- tau2 / (tau2 + mean_V)
m <- 44 / 11                       # average cluster size
n_eff <- 44 / (1 + (m - 1) * ICC)

ICC # proportion of variance explained by the random effect
n_eff # effective sample size: 18
# that means that I can include only 2 factors!

# and if I redo this starting from a model with no fixed explanatory variable but only the random factor: SAME!
m_meta0 <- rma.mv(
  yi = slope_year,              # the estimate per unit
  V  = SE_slope^2,              # its sampling variance
  mods = ~ 1,         # fixed effects (include interactions with *)
  random = ~ 1 | sub.location,   # random effect for location
  data = table_final3,
  method = "REML"
)

summary(m_meta0)
Vi <- table_final3$SE_slope^2
tau2 <- m_meta$sigma2[1]           # random effect variance
mean_V <- mean(Vi, na.rm = TRUE)   # average sampling variance

ICC <- tau2 / (tau2 + mean_V)
m <- 44 / 11                       # average cluster size
n_eff <- 44 / (1 + (m - 1) * ICC)

ICC # proportion of variance explained by the random effect
n_eff # effective sample size: 18

##### multilevel meta-analysis - run separate models with separate explanatory variables ####
library(metafor)

# In meta-analysis, the variance explained is about heterogeneity (between-effect variance), not raw outcome 
# variance. The usual metric is pseudo-R², which measures the proportion of heterogeneity explained by moderators.
# How to calculate pseudo-R² in metafor: Fit two models:Unconditional model (no moderators)and Full model
# (with moderators and compute pseudo_R2 as below

# unconditional model: no moderators (fixed factors)
m_meta0 <- rma.mv(
  yi = slope_year,              # the estimate per unit
  V  = SE_slope^2,              # its sampling variance
  mods = ~ 1,         # fixed effects (include interactions with *)
  random = ~ 1 | sub.location,   # random effect for location
  data = table_final3,
  method = "REML"
)

# models with moderators:
# stsp and age: stsp signif positive
m_meta1 <- rma.mv(
  yi = slope_year,              # the estimate per unit
  V  = SE_slope^2,              # its sampling variance
  mods = ~ age + slope_year_stsp,         # fixed effects (include interactions with *)
  random = ~ 1 | sub.location,   # random effect for location
  data = table_final3,
  method = "REML"
)
summary(m_meta1)
# pseudo-R2:
tau2_null <- m_meta0$sigma2[1]
tau2_full <- m_meta1$sigma2[1]

pseudo_R2 <- (tau2_null - tau2_full) / tau2_null
pseudo_R2 # 0.40

# age and conspecifics: none signif
m_meta2 <- rma.mv(
  yi = slope_year,              # the estimate per unit
  V  = SE_slope^2,              # its sampling variance
  mods = ~ age + slope_abbo_comparable_size,         # fixed effects (include interactions with *)
  random = ~ 1 | sub.location,   # random effect for location
  data = table_final3,
  method = "REML"
)
summary(m_meta2)
# pseudo-R2:
tau2_null <- m_meta0$sigma2[1]
tau2_full <- m_meta2$sigma2[1]
pseudo_R2 <- (tau2_null - tau2_full) / tau2_null
pseudo_R2 # 0.02


# stsp and conspecifics: stsp signif positive
m_meta2 <- rma.mv(
  yi = slope_year,              # the estimate per unit
  V  = SE_slope^2,              # its sampling variance
  mods = ~ slope_year_stsp + slope_abbo_comparable_size,         # fixed effects (include interactions with *)
  random = ~ 1 | sub.location,   # random effect for location
  data = table_final3,
  method = "REML"
)
summary(m_meta2)

# pseudo-R2:
tau2_null <- m_meta0$sigma2[1]
tau2_full <- m_meta2$sigma2[1]
pseudo_R2 <- (tau2_null - tau2_full) / tau2_null
pseudo_R2 # 0.35

# abbo less25 and age: none signif
m_meta3 <- rma.mv(
  yi = slope_year,              # the estimate per unit
  V  = SE_slope^2,              # its sampling variance
  mods = ~ age + slope_abbo_less25,         # fixed effects (include interactions with *)
  random = ~ 1 | sub.location,   # random effect for location
  data = table_final3,
  method = "REML"
)
summary(m_meta3)

# pseudo-R2:
tau2_null <- m_meta0$sigma2[1]
tau2_full <- m_meta3$sigma2[1]

pseudo_R2 <- (tau2_null - tau2_full) / tau2_null
pseudo_R2 # negative

# abbo more than 25 and age: none signif
m_meta4 <- rma.mv(
  yi = slope_year,              # the estimate per unit
  V  = SE_slope^2,              # its sampling variance
  mods = ~ age + slope_abbo_25andabove,         # fixed effects (include interactions with *)
  random = ~ 1 | sub.location,   # random effect for location
  data = table_final3,
  method = "REML"
)
summary(m_meta4)

# pseudo-R2:
tau2_null <- m_meta0$sigma2[1]
tau2_full <- m_meta4$sigma2[1]

pseudo_R2 <- (tau2_null - tau2_full) / tau2_null
pseudo_R2 # 0.03

# abbo less25 and stsp: stsp signif
m_meta5 <- rma.mv(
  yi = slope_year,              # the estimate per unit
  V  = SE_slope^2,              # its sampling variance
  mods = ~ slope_year_stsp + slope_abbo_less25,         # fixed effects (include interactions with *)
  random = ~ 1 | sub.location,   # random effect for location
  data = table_final3,
  method = "REML"
)
summary(m_meta5)
# pseudo-R2:
tau2_null <- m_meta0$sigma2[1]
tau2_full <- m_meta5$sigma2[1]
pseudo_R2 <- (tau2_null - tau2_full) / tau2_null
pseudo_R2 # 0.36


# abbo more25 and stsp: stsp signif
m_meta6 <- rma.mv(
  yi = slope_year,              # the estimate per unit
  V  = SE_slope^2,              # its sampling variance
  mods = ~ slope_year_stsp + slope_abbo_25andabove,         # fixed effects (include interactions with *)
  random = ~ 1 | sub.location,   # random effect for location
  data = table_final3,
  method = "REML"
)
summary(m_meta6)
# pseudo-R2:
tau2_null <- m_meta0$sigma2[1]
tau2_full <- m_meta6$sigma2[1]
pseudo_R2 <- (tau2_null - tau2_full) / tau2_null
pseudo_R2 # 0.34

# dd_year and age: dd_year signif posit
m_meta7 <- rma.mv(
  yi = slope_year,              # the estimate per unit
  V  = SE_slope^2,              # its sampling variance
  mods = ~ age + slope_dd_year,         # fixed effects (include interactions with *)
  random = ~ 1 | sub.location,   # random effect for location
  data = table_final3,
  method = "REML"
)
summary(m_meta7)
# pseudo-R2:
tau2_null <- m_meta0$sigma2[1]
tau2_full <- m_meta7$sigma2[1]
pseudo_R2 <- (tau2_null - tau2_full) / tau2_null
pseudo_R2 # 0.33

# slope_avg_year_temp and age: slope_avg_temp_year signif posit
m_meta7 <- rma.mv(
  yi = slope_year,              # the estimate per unit
  V  = SE_slope^2,              # its sampling variance
  mods = ~ age + slope_avg_temp_year,         # fixed effects (include interactions with *)
  random = ~ 1 | sub.location,   # random effect for location
  data = table_final3,
  method = "REML"
)
summary(m_meta7)
# pseudo-R2:
tau2_null <- m_meta0$sigma2[1]
tau2_full <- m_meta7$sigma2[1]
pseudo_R2 <- (tau2_null - tau2_full) / tau2_null
pseudo_R2 # 0.47


# slope_avg_year_summer and age: slope_avg_temp_summer signif posit
m_meta7 <- rma.mv(
  yi = slope_year,              # the estimate per unit
  V  = SE_slope^2,              # its sampling variance
  mods = ~ age + slope_avg_temp_summer,         # fixed effects (include interactions with *)
  random = ~ 1 | sub.location,   # random effect for location
  data = table_final3,
  method = "REML"
)
summary(m_meta7)
# pseudo-R2:
tau2_full <- m_meta7$sigma2[1]
pseudo_R2 <- (tau2_null - tau2_full) / tau2_null
pseudo_R2 # 0.36

# slope_avg_year_winter and age: slope_avg_year_winter signif posit
m_meta8 <- rma.mv(
  yi = slope_year,              # the estimate per unit
  V  = SE_slope^2,              # its sampling variance
  mods = ~ age + slope_avg_temp_winter,         # fixed effects (include interactions with *)
  random = ~ 1 | sub.location,   # random effect for location
  data = table_final3,
  method = "REML"
)
summary(m_meta8)
# pseudo-R2:
tau2_full <- m_meta8$sigma2[1]
pseudo_R2 <- (tau2_null - tau2_full) / tau2_null
pseudo_R2 # 0.45

# slope_n_days_exceeding_10_year  and age: slope_n_days_exceeding_10_year signif posit
m_meta8 <- rma.mv(
  yi = slope_year,              # the estimate per unit
  V  = SE_slope^2,              # its sampling variance
  mods = ~ age + slope_n_days_exceeding_10_year,         # fixed effects (include interactions with *)
  random = ~ 1 | sub.location,   # random effect for location
  data = table_final3,
  method = "REML"
)
summary(m_meta8)
# pseudo-R2:
tau2_full <- m_meta8$sigma2[1]
pseudo_R2 <- (tau2_null - tau2_full) / tau2_null
pseudo_R2 # 0.60

# slope_first_day_exceeding_10_julian and age: none signif
m_meta8 <- rma.mv(
  yi = slope_year,              # the estimate per unit
  V  = SE_slope^2,              # its sampling variance
  mods = ~ age + slope_first_day_exceeding_10_julian,         # fixed effects (include interactions with *)
  random = ~ 1 | sub.location,   # random effect for location
  data = table_final3,
  method = "REML"
)
summary(m_meta8)
# pseudo-R2:
tau2_full <- m_meta8$sigma2[1]
pseudo_R2 <- (tau2_null - tau2_full) / tau2_null
pseudo_R2 # negative

# cyprinids and age: none signif
m_meta8 <- rma.mv(
  yi = slope_year,              # the estimate per unit
  V  = SE_slope^2,              # its sampling variance
  mods = ~ age + slope_cyprinids,         # fixed effects (include interactions with *)
  random = ~ 1 | sub.location,   # random effect for location
  data = table_final3,
  method = "REML"
)
summary(m_meta8)
# pseudo-R2:
tau2_full <- m_meta8$sigma2[1]
pseudo_R2 <- (tau2_null - tau2_full) / tau2_null
pseudo_R2 # 0.01

# cautiously testing stsp and temp together, moderate collineraity: slope_n_days_exceeding_10_year is signif
cor.test(table_final3$slope_year_stsp,table_final3$slope_n_days_exceeding_10_year, method = "spearman") # moderate coll
m_meta8 <- rma.mv(
  yi = slope_year,              # the estimate per unit
  V  = SE_slope^2,              # its sampling variance
  mods = ~ slope_n_days_exceeding_10_year + slope_year_stsp,         # fixed effects (include interactions with *)
  random = ~ 1 | sub.location,   # random effect for location
  data = table_final3,
  method = "REML"
)
summary(m_meta8)
# pseudo-R2:
tau2_full <- m_meta8$sigma2[1]
pseudo_R2 <- (tau2_null - tau2_full) / tau2_null
pseudo_R2 # 0.62

# cautiously testing an interaction: nine signif
m_meta8 <- rma.mv(
  yi = slope_year,              # the estimate per unit
  V  = SE_slope^2,              # its sampling variance
  mods = ~ slope_n_days_exceeding_10_year * slope_year_stsp,         # fixed effects (include interactions with *)
  random = ~ 1 | sub.location,   # random effect for location
  data = table_final3,
  method = "REML"
)
summary(m_meta8)
# pseudo-R2:
tau2_full <- m_meta8$sigma2[1]
pseudo_R2 <- (tau2_null - tau2_full) / tau2_null
pseudo_R2 # 0.59

# cautiously testing stsp and temp together, strong collineraity: none signif
cor.test(table_final3$slope_dd_year,table_final3$slope_n_days_exceeding_10_year, method = "spearman") # moderate coll
m_meta8 <- rma.mv(
  yi = slope_year,              # the estimate per unit
  V  = SE_slope^2,              # its sampling variance
  mods = ~ slope_dd_year + slope_year_stsp,         # fixed effects (include interactions with *)
  random = ~ 1 | sub.location,   # random effect for location
  data = table_final3,
  method = "REML"
)
summary(m_meta8)
# pseudo-R2:
tau2_full <- m_meta8$sigma2[1]
pseudo_R2 <- (tau2_null - tau2_full) / tau2_null
pseudo_R2 # 0.33

# cautiously testing an interaction: n0ne signif
m_meta8 <- rma.mv(
  yi = slope_year,              # the estimate per unit
  V  = SE_slope^2,              # its sampling variance
  mods = ~ slope_dd_year * slope_year_stsp,         # fixed effects (include interactions with *)
  random = ~ 1 | sub.location,   # random effect for location
  data = table_final3,
  method = "REML"
)
summary(m_meta8)
# pseudo-R2:
tau2_full <- m_meta8$sigma2[1]
pseudo_R2 <- (tau2_null - tau2_full) / tau2_null
pseudo_R2 # 0.24


# best two factors model so far is: slope_n_days_exceeding_10_year
# if I remove age R2 is only two units lower (age indeed is ns)
m_meta8 <- rma.mv(
  yi = slope_year,              # the estimate per unit
  V  = SE_slope^2,              # its sampling variance
  mods = ~ slope_n_days_exceeding_10_year,         # fixed effects (include interactions with *)
  random = ~ 1 | sub.location,   # random effect for location
  data = table_final3,
  method = "REML"
)
summary(m_meta8)
# pseudo-R2:
tau2_full <- m_meta8$sigma2[1]
pseudo_R2 <- (tau2_null - tau2_full) / tau2_null
pseudo_R2 # 0.58

##### plotting from meta-analysis models -  exploration ####

m_meta8 <- rma.mv(
  yi = slope_year,              # the estimate per unit
  V  = SE_slope^2,              # its sampling variance
  mods = ~ slope_n_days_exceeding_10_year,         # fixed effects (include interactions with *)
  random = ~ 1 | sub.location,   # random effect for location
  data = table_final3,
  method = "REML"
)
summary(m_meta8)
# pseudo-R2:
tau2_full <- m_meta8$sigma2[1]
pseudo_R2 <- (tau2_null - tau2_full) / tau2_null
pseudo_R2 # 0.58


# 1) quick plot, moderator not centered
# Build a grid of moderator values spanning the observed range
x <- with(table_final3, slope_n_days_exceeding_10_year)
x_seq <- seq(min(x, na.rm = TRUE), max(x, na.rm = TRUE), length.out = 200)

# Get predictions at each value of the moderator
# For rma/rma.mv, use 'newmods' to pass the moderator values
pred <- predict(m_meta8, newmods = x_seq)

# Plot: fitted line + 95% CI band, plus raw points for reference
plot(x, table_final3$slope_year,
     pch = 19, col = rgb(0,0,0,0.35),
     xlab = "Slope of number of days exceeding 10C (per year)",
     ylab = "Slope of length at age")
lines(x_seq, pred$pred, lwd = 2, col = "#1f77b4")
lines(x_seq, pred$ci.lb, lwd = 1, lty = 2, col = "#1f77b4")
lines(x_seq, pred$ci.ub, lwd = 1, lty = 2, col = "#1f77b4")

# Optional: add a semi-transparent confidence band
polygon(
  x = c(x_seq, rev(x_seq)),
  y = c(pred$ci.lb, rev(pred$ci.ub)),
  col = adjustcolor("#1f77b4", alpha.f = 0.15),
  border = NA
)

# Optional: add a rug to show data density along x
rug(x, col = "#666666")

# What it shows: The estimated change in slope_year as the moderator increases, with uncertainty (95% CI). 
# Random intercepts are not added; this is the overall (population-level) partial effect.

# 2) Centering the moderator (recommended for interpretability) --- IT'S THE SAME
# If you want the intercept to correspond to a meaningful value (e.g., the sample mean of the moderator), 
# you can center the moderator first. The shape of the line is the same, but the intercept becomes more 
# interpretable.

table_final3$x_c <- scale(table_final3$slope_n_days_exceeding_10_year, center = TRUE, scale = FALSE)

m_meta8c <- rma.mv(
  yi     = slope_year,
  V      = SE_slope^2,
  mods   = ~ x_c,
  random = ~ 1 | sub.location,
  data   = table_final3,
  method = "REML"
)

# Prediction grid around the centered scale
x_seq_c <- seq(min(table_final3$x_c, na.rm = TRUE),
               max(table_final3$x_c, na.rm = TRUE),
               length.out = 200)
pred_c <- predict(m_meta8c, newmods = x_seq_c)

# Plot on original scale but use predictions from centered model
x_mean <- attr(table_final3$x_c, "scaled:center")
x_seq_orig <- x_seq_c + x_mean

plot(table_final3$slope_n_days_exceeding_10_year, table_final3$slope_year,
     pch = 19, col = rgb(0,0,0,0.35),
     xlab = "Slope of number of days exceeding 10C (per year)",
     ylab = "Slope of length at age")
lines(x_seq_orig, pred_c$pred, lwd = 2, col = "#2ca02c")
polygon(
  x = c(x_seq_orig, rev(x_seq_orig)),
  y = c(pred_c$ci.lb, rev(pred_c$ci.ub)),
  col = adjustcolor("#2ca02c", alpha.f = 0.15),
  border = NA
)
# rug(table_final3$slope_n_days_exceeding_10_year, col = "#666666")

#NB: Use predict() with newmods for any rma/rma.mv model; when there are multiple moderators, pass a design matrix
# via model.matrix(...)[, -1].

# 3) USING VISREG FOR A CLEAN PARTIAL EFFECT PLOT: not working

visreg(m_meta8, "slope_n_days_exceeding_10_year",
       overlay = TRUE, rug = TRUE,
       data = table_final3,
       xlab = "Slope of number of days exceeding 10C (per year)",
       ylab = "Slope of length at age")

# 4) Predicting within specific clusters 
# f you want location-specific curves (adding empirical Bayes random intercepts), you can extract BLUPs and shift the line per cluster. 

# Empirical Bayes estimates (BLUPs) of random intercepts per location
bl <- ranef(m_meta8)  # list; for simple random intercept, first element is the location-level effects
bl_df <- as.data.frame(bl[[1]])
names(bl_df) <- c("sub.location", "blup")

# Choose a few locations to display
set.seed(1)
locs <- sample(bl_df$sub.location, size = min(6, nrow(bl_df)))

x_seq <- seq(min(table_final3$slope_n_days_exceeding_10_year, na.rm = TRUE),
             max(table_final3$slope_n_days_exceeding_10_year, na.rm = TRUE),
             length.out = 150)
pred <- predict(m_meta8, newmods = x_seq)

plot(NA, xlim = range(x_seq),
     ylim = range(c(pred$ci.lb, pred$ci.ub)),
     xlab = "Days exceeding threshold (per year)",
     ylab = "Estimated slope per year (yi)")

# Overall line
lines(x_seq, pred$pred, lwd = 2, col = "black")

# Add location-specific shifts
cols <- RColorBrewer::brewer.pal(6, "Set2")
i <- 1
for (loc in locs) {
  shift <- bl_df$blup[bl_df$sub.location == loc]
  lines(x_seq, pred$pred + shift, col = cols[i], lwd = 2)
  i <- i + 1
}
legend("topleft", legend = c("Overall", locs),
       col = c("black", cols[1:length(locs)]), lwd = 2, bty = "n")

# 5) using ggplot2

library(metafor)
library(ggplot2)

# Build a sequence over the observed moderator range
x <- table_final3$slope_n_days_exceeding_10_year
x_seq <- seq(min(x, na.rm = TRUE), max(x, na.rm = TRUE), length.out = 300)

# Get predictions for each x value (fixed part, random effects = 0)
pred <- predict(m_meta8, newmods = x_seq)

# Combine into a tidy data frame for ggplot
pred_df <- data.frame(
  slope_n_days_exceeding_10_year = x_seq,
  fit  = pred$pred,
  lwr  = pred$ci.lb,
  upr  = pred$ci.ub
)

# Plot
ggplot() +
  # Raw points (semi-transparent)
  geom_point(
    data = table_final3,
    aes(x = slope_n_days_exceeding_10_year, y = slope_year),
    color = "black", alpha = 0.35, size = 2
  ) +
  # 95% CI ribbon
  geom_ribbon(
    data = pred_df,
    aes(x = slope_n_days_exceeding_10_year, ymin = lwr, ymax = upr),
    fill = "#1f77b4", alpha = 0.15
  ) +
  # Fitted line
  geom_line(
    data = pred_df,
    aes(x = slope_n_days_exceeding_10_year, y = fit),
    color = "#1f77b4", linewidth = 1.2
  ) +
  labs(
    x = "Slope of No. of days exceeding 10C",
    y = "Slope of length at age",
    title = "Partial effect of days exceeding threshold on yearly slope",
    subtitle = "rma.mv fixed-effect relationship with 95% CI"
  ) +
  theme_classic(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

#### BEST models (with dots coloured by age) ####

library(metafor)
library(ggplot2)

### model with slope_n_days_exceeding_10_year
m_meta8 <- rma.mv(
  yi = slope_year,              # the estimate per unit
  V  = SE_slope^2,              # its sampling variance
  mods = ~ slope_n_days_exceeding_10_year,         # fixed effects (include interactions with *)
  random = ~ 1 | sub.location,   # random effect for location
  data = table_final3,
  method = "REML"
)
summary(m_meta8)
# pseudo-R2:
tau2_full <- m_meta8$sigma2[1]
pseudo_R2 <- (tau2_null - tau2_full) / tau2_null
pseudo_R2 # 0.58

# --- Build prediction grid for the moderator ---
x <- table_final3$slope_n_days_exceeding_10_year
x_seq <- seq(min(x, na.rm = TRUE), max(x, na.rm = TRUE), length.out = 300)

pred <- predict(m_meta8, newmods = x_seq)

pred_df <- data.frame(
  slope_n_days_exceeding_10_year = x_seq,
  fit  = pred$pred,
  lwr  = pred$ci.lb,
  upr  = pred$ci.ub
)

# --- Ensure age is treated as a factor with clear labels ---
table_final3$age_f <- factor(table_final3$age,
                             levels = c(2, 3, 4, 5),
                             labels = c("Age 2", "Age 3", "Age 4", "Age 5"))

# --- Plot ---
ggplot() +
  # Raw points colored by age (semi-transparent)
  geom_point(
    data = table_final3,
    aes(x = slope_n_days_exceeding_10_year, y = slope_year, color = age_f),
    alpha = 0.60, size = 2.3
  ) +
  # CI ribbon (overall marginal effect)
  geom_ribbon(
    data = pred_df,
    aes(x = slope_n_days_exceeding_10_year, ymin = lwr, ymax = upr),
    fill = "#1f77b4", alpha = 0.15, inherit.aes = FALSE
  ) +
  # Fitted line
  geom_line(
    data = pred_df,
    aes(x = slope_n_days_exceeding_10_year, y = fit),
    color = "#1f77b4", linewidth = 1.2, inherit.aes = FALSE
  ) +
  scale_color_brewer(palette = "Set2", name = "Age group") +
  labs(
    x = "Slope of No. of days exceeding 10°C",
    y = "Slope of length at age",
    title = "Partial effect of (one) moderator",
    subtitle = "Population-level (fixed part) with 95% CI; points colored by age"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.minor = element_blank(),
    legend.position = "right"
  )

### model with stsp:
m_meta8 <- rma.mv(
  yi = slope_year,              # the estimate per unit
  V  = SE_slope^2,              # its sampling variance
  mods = ~ slope_year_stsp,         # fixed effects (include interactions with *)
  random = ~ 1 | sub.location,   # random effect for location
  data = table_final3,
  method = "REML"
)
summary(m_meta8)
# pseudo-R2:
tau2_full <- m_meta8$sigma2[1]
pseudo_R2 <- (tau2_null - tau2_full) / tau2_null
pseudo_R2 # 0.58

# --- Build prediction grid for the moderator ---
x <- table_final3$slope_year_stsp
x_seq <- seq(min(x, na.rm = TRUE), max(x, na.rm = TRUE), length.out = 300)

pred <- predict(m_meta8, newmods = x_seq)

pred_df <- data.frame(
  slope_year_stsp = x_seq,
  fit  = pred$pred,
  lwr  = pred$ci.lb,
  upr  = pred$ci.ub
)

# --- Ensure age is treated as a factor with clear labels ---
table_final3$age_f <- factor(table_final3$age,
                             levels = c(2, 3, 4, 5),
                             labels = c("Age 2", "Age 3", "Age 4", "Age 5"))

# --- Plot ---
ggplot() +
  # Raw points colored by age (semi-transparent)
  geom_point(
    data = table_final3,
    aes(x = slope_year_stsp, y = slope_year, color = age_f),
    alpha = 0.60, size = 2.3
  ) +
  # CI ribbon (overall marginal effect)
  geom_ribbon(
    data = pred_df,
    aes(x = slope_year_stsp, ymin = lwr, ymax = upr),
    fill = "#1f77b4", alpha = 0.15, inherit.aes = FALSE
  ) +
  # Fitted line
  geom_line(
    data = pred_df,
    aes(x = slope_year_stsp, y = fit),
    color = "#1f77b4", linewidth = 1.2, inherit.aes = FALSE
  ) +
  scale_color_brewer(palette = "Set2", name = "Age group") +
  labs(
    x = "Slope of stickleback density",
    y = "Slope of length at age",
    title = "Partial effect of (one) moderator",
    subtitle = "Population-level (fixed part) with 95% CI; points colored by age"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.minor = element_blank(),
    legend.position = "right"
  )

### model with slope_avg_temp_year:
m_meta8 <- rma.mv(
  yi = slope_year,              # the estimate per unit
  V  = SE_slope^2,              # its sampling variance
  mods = ~ slope_avg_temp_year,         # fixed effects (include interactions with *)
  random = ~ 1 | sub.location,   # random effect for location
  data = table_final3,
  method = "REML"
)
summary(m_meta8)
# pseudo-R2:
tau2_full <- m_meta8$sigma2[1]
pseudo_R2 <- (tau2_null - tau2_full) / tau2_null
pseudo_R2 # 0.58

# --- Build prediction grid for the moderator ---
x <- table_final3$slope_avg_temp_year
x_seq <- seq(min(x, na.rm = TRUE), max(x, na.rm = TRUE), length.out = 300)

pred <- predict(m_meta8, newmods = x_seq)

pred_df <- data.frame(
  slope_avg_temp_year = x_seq,
  fit  = pred$pred,
  lwr  = pred$ci.lb,
  upr  = pred$ci.ub
)

# --- Ensure age is treated as a factor with clear labels ---
table_final3$age_f <- factor(table_final3$age,
                             levels = c(2, 3, 4, 5),
                             labels = c("Age 2", "Age 3", "Age 4", "Age 5"))

# --- Plot ---
ggplot() +
  # Raw points colored by age (semi-transparent)
  geom_point(
    data = table_final3,
    aes(x = slope_avg_temp_year, y = slope_year, color = age_f),
    alpha = 0.60, size = 2.3
  ) +
  # CI ribbon (overall marginal effect)
  geom_ribbon(
    data = pred_df,
    aes(x = slope_avg_temp_year, ymin = lwr, ymax = upr),
    fill = "#1f77b4", alpha = 0.15, inherit.aes = FALSE
  ) +
  # Fitted line
  geom_line(
    data = pred_df,
    aes(x = slope_avg_temp_year, y = fit),
    color = "#1f77b4", linewidth = 1.2, inherit.aes = FALSE
  ) +
  scale_color_brewer(palette = "Set2", name = "Age group") +
  labs(
    x = "Slope of average year temperature",
    y = "Slope of length at age",
    title = "Partial effect of (one) moderator",
    subtitle = "Population-level (fixed part) with 95% CI; points colored by age"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.minor = element_blank(),
    legend.position = "right"
  )


#### MAX CODES FOR BOOTSTRAPPING ####
# last update to the his script on september 2026 (skip three older previous versions)
library(lme4)
library(tidyr)
library(dplyr)
library(purrr)
library(ggbeeswarm)
library(readr)
library(broom.mixed)
library(lubridate)
library(stringr)
library(ggplot2)
theme_set(theme_light())

### Read data

# Read length-data (I also take temperature from here)
d <- length_age12_stack_time_series7 |>
  mutate(
    year_ct = year - min(year),
    year_f = as.factor(year),
    yday = yday(dmy(catch_date)),
    yday_ct = yday - min(yday),
    # Make a new column called location to match stickleback data
    location = str_remove(sub.location_age, "_.*"),
    location_age_f = as.factor(sub.location_age)
  )

unique(d$location)
table(length_age12_stack_time_series7$location,length_age12_stack_time_series7$sub.location)
unique(filtered_stsp$sub.location)
# SD note: sublocations are the originally spatial units, and are also in the stsp dataset.
# not a big deal in this case as each location corresponds to one sublocation,
# but maybe good to keep sublocation for reference, e.g. match the names in the other analysis
# also lat and long will be a bit different

stick <- filtered_stsp |>
  mutate(
    year_ct = year - min(year),
    year_f = as.factor(year),
    # I assume these sites below are similar (they are mismatching otherwise)
    location = case_when(
      location == "Torhamn, Karlskrona Ö skärgård" ~ "Karlskrona Ö skärgård",
      location == "Askrikefjärden" ~ "Vaxholm",
      TRUE ~ location
    )
  ) |>
  drop_na(BIASmean)

# First fit a model to get the main response (slope of length-at-age). Do this by location and age
size_slopes <- d |>
  group_by(location, age) |>
  group_modify(~ {
    m <- lmer(
      total_length ~ year_ct + yday_ct + (1 | year_f),
      data = .x,
      REML = TRUE
    )
    
    tidy(m, effects = "fixed") |>
      filter(term == "year_ct") |>
      mutate(
        size_slope = estimate,
        size_slope_se = std.error,
        .keep = "none"
      )
  }) |>
  ungroup() |>
  mutate(weights_sc = (1 / size_slope_se^2) / mean(1 / size_slope_se^2))


# SD question: why this weight? This step is purely for scaling, not statistics.
# It rescales the weights so that The average weight = 1
#The regression behaves like an ordinary regression in terms of scale
#Coefficients remain numerically stable.The intercept is interpretable.Prediction is numerically well-behaved

### Do the full bootstrap

# Prepare for the main boot strap by setting globally relevant ranges of predictor values
# for the conditional predictions, so that we use the same new_data in the prediction
# across all bootsrapts

# SD: I get it now, this step serves only to obtain relevant ranges of slopes. That is, temp_trends 
# is never used later, but I use bootstrap (dvs resampling) of the temp and stsp data within each location

temp_trends <- d |>
  distinct(location, year_ct, avg_temp_year) |> # removes duplicate rows, keeping only unique combinations of the variables. 
  #SD: I think year_ct and avg_temp_year are redundant, as they both have a different value for each year
  group_by(location) |>
  group_modify(~ {
    m <- lm(avg_temp_year ~ year_ct, data = .x)
    tibble(temp_slope = coef(m)[["year_ct"]])
  }) |>
  ungroup()

stick_trends <- stick |>
  group_by(location) |>
  group_modify(~ {
    m <- lm(BIASmean ~ year_ct, data = .x)
    tibble(stick_slope = coef(m)[["year_ct"]])
  }) |>
  ungroup()

temp_grid_global <- seq(
  min(temp_trends$temp_slope, na.rm = TRUE),
  max(temp_trends$temp_slope, na.rm = TRUE),
  length.out = 60
)

stick_grid_global <- seq(
  min(stick_trends$stick_slope, na.rm = TRUE),
  max(stick_trends$stick_slope, na.rm = TRUE),
  length.out = 60
)

# no need to set relevant ranges for slope of length too? no, because the ranges are used to make predictions

# Bootstrap! Approach is to fit models to the covariates on bootstrapped data, then n times,
# fit a model with the length trend as the response and the n_th covariate slope as the covariate

nboot <- 500 # Max did it 5000 in the last version, check
set.seed(123) # ensures you get the same “random” bootstrap each time 

boot_results <- map(seq_len(nboot), function(b) {
  # Bootstrap length trends (resample years within location-age groups)
  size_slopes <- d |>
    group_by(location, age) |>
    slice_sample(prop = 1, replace = TRUE) |>
    ungroup() |>
    group_by(location, age) |>
    group_modify(~ {
      # m <- lmer(
      #   total_length ~ year_ct + yday_ct + (1|year_f),
      #   data = .x,
      #   REML = TRUE
      # )
      m <- lm(
        total_length ~ year_ct + yday_ct, # SD: I think we may need a random factor year here? Test differences in the results. no convergence
        data = .x
      )
      tidy(m, effects = "fixed") |>
        filter(term == "year_ct") |>
        mutate(size_slope = estimate, size_slope_se = std.error, .keep = "none")
    }) |>
    ungroup() |>
    mutate(weights_sc = (1 / size_slope_se^2) / mean(1 / size_slope_se^2))
  
  # Bootstrap temperature trends
  temp_slopes <- d |>
    distinct(year_ct, avg_temp_year, location) |>
    group_by(location) |>
    slice_sample(prop = 1, replace = TRUE) |> # takes 100% of rows per group (same size as the original), with replacement.
    ungroup() |>
    group_by(location) |>
    group_modify(~ {
      m <- lm(avg_temp_year ~ year_ct, data = .x)
      tibble(temp_slope = coef(m)[["year_ct"]])
    }) |>
    ungroup()
  
  # SD: we have 1 unique temp value per location and year, which is repeated a number of time that depends
  # on how many fish were measured. How can we bootstrap that??  I am resampling the duplicate rows.
  # shouldn't we move distinct before the bootstrapping? If after, as it was now, all duplicates disappear
  # and the bootstrap sample has exactly the same set of rows every time, in a new order
  # we maybe should bootstrap over years, not over raw rows. but then we loose the matching temp-year?
  # I don't think so, as some years get repeated, some years get left out ->  which creates variation in the estimated trend.
  # NOW IT IS FIXED
  
  # Bootstrap stickleback trends
  stick_slopes <- stick |>
    group_by(location) |>
    slice_sample(prop = 1, replace = TRUE) |>
    ungroup() |>
    group_by(location) |>
    group_modify(~ {
      m <- lm(BIASmean ~ year_ct, data = .x)
      tibble(stick_slope = coef(m)[["year_ct"]])
    }) |>
    ungroup()
  
  # Join with length-trend data
  d2 <- size_slopes |>
    left_join(temp_slopes, by = "location") |>
    left_join(stick_slopes, by = "location")
  
  #SD: size_slopes: 52 rows (one per location) — not fixed anylonger.values change each bootstrap
  #temp_slopes: also 52 rows, one slope per location — but values change each bootstrap
  #stick_slopes: also 52 rows, one slope per location — values change each bootstrap
  # 500*52 = 26000, do I have 26000 "replicates" now? do I need a random factor location in the next model?
  # YES we do, now fixed
  
  # Some models fail, especially as we increase the number of bootstrap replicates. This avoids breaking the entire loop
  m2 <- tryCatch(lmer(
    #size_slope ~ temp_slope*age + stick_slope*age + (1|location),
    #size_slope ~ stick_slope*age + (1|location), # if I want to include temp and stsp in alternative models pga collinearity
    size_slope ~ temp_slope*age + (1|location), # if I want to include temp and stsp in alternative models pga collinearity
    data = d2,
    weights = weights_sc # does it still make sense to include weight? try also without
  ),
  error = function(e) NULL
  )
  
  if (is.null(m2)) return(NULL)
  
  # Coefficients
  coef_tbl <- tidy(m2) |>
    dplyr::select(-effect, -group) |>
    # start R2
    bind_rows(
      tibble(
        term = c("R2m", "R2c"),
        estimate = as.numeric(MuMIn::r.squaredGLMM(m2))
      )
    ) |> 
    # end R2
    # filter(term %in% c("temp_slope", "stick_slope")) |>
    mutate(boot_id = b)
  
  # Coefficients
  #coef_tbl <- tidy(m2) |>
  #  dplyr::select(-effect, -group) |>
  #  # filter(term %in% c("temp_slope", "stick_slope")) |>
  #  mutate(boot_id = b)
  
  # Reference values when making the conditional predictions for the other variable
  temp_ref <- mean(d2$temp_slope, na.rm = TRUE)
  stick_ref <- mean(d2$stick_slope, na.rm = TRUE)
  
  # Temperature predictions
  pred_temp <- expand_grid(
    age         = c(2:5),
    boot_id     = b,
    variable    = "temperature",
    temp_slope  = temp_grid_global,
    stick_slope = stick_ref
  )
  
  pred_temp$pred_size_slope <- predict(m2, newdata = pred_temp, re.form = NA)
  
  # Stickleback prediction
  pred_stick <- expand_grid(
    age         = c(2:5),
    boot_id     = b,
    variable    = "stickleback",
    temp_slope  = temp_ref,
    stick_slope = stick_grid_global
  )
  
  pred_stick$pred_size_slope <- predict(m2, newdata = pred_stick, re.form = NA)
  
  # Bootstrap-level correlation between covariates
  cor_tbl <- tibble(
    boot_id = b,
    cor_temp_stick = cor(
      d2$temp_slope,
      d2$stick_slope,
      use = "complete.obs"
    )
  )
  
  list(
    coef = coef_tbl,
    pred = bind_rows(pred_temp, pred_stick),
    cor_covars = cor_tbl
  )
})


boot_results <- boot_results[!sapply(boot_results, is.null)]

# Collect bootstrap output
coef_boot <- map_dfr(boot_results, "coef")
pred_boot <- map_dfr(boot_results, "pred")
cor_boot <- map_dfr(boot_results, "cor_covars")

pred_boot <- pred_boot |>
  left_join(cor_boot, by = "boot_id")

### Summarise and plot output

# Summarize output
coef_summary <- coef_boot |>
  summarise(
    median = median(estimate),
    lwr_95 = quantile(estimate, 0.025),
    upr_95 = quantile(estimate, 0.975),
    .by = term
  )

pred_summary_stick <- pred_boot |>
  # filter(between(cor_temp_stick, -0.5, 0.5)) |>
  filter(variable == "stickleback") |>
  summarise(
    est = mean(pred_size_slope),
    lwr = quantile(pred_size_slope, 0.1),
    upr = quantile(pred_size_slope, 0.9),
    .by = c(stick_slope, variable, age)
  )

pred_summary_temp <- pred_boot |>
  # filter(between(cor_temp_stick, -0.5, 0.5)) |>
  filter(variable == "temperature") |>
  summarise(
    est = mean(pred_size_slope),
    lwr = quantile(pred_size_slope, 0.1),
    upr = quantile(pred_size_slope, 0.9),
    .by = c(temp_slope, variable, age)
  )

pred_summary <- bind_rows(
  pred_summary_temp |>
    rename(x = temp_slope),
  pred_summary_stick |>
    rename(x = stick_slope)
)

# Plot
# coefficient distributions
coef_summary <- coef_boot |> 
  summarise(
    prop_positive = mean(estimate > 0),
    max_est = max(estimate),
    min_est = min(estimate),
#    median_est = median(estimate),
#    mean_est = mean(estimate),
    .by = term
  ) |> 
  mutate(
    label = round(prop_positive, 2),
    y_pos = max_est + 0.05 * (max_est - min_est)
  ) |> 
  filter(!grepl("sd", term))

# export table with summary of bootstrapped estimates
write.xlsx(coef_summary, file="C:/RprojectsSerena/FORCE_Analyses/coef_summary.xlsx",
           sheetName = "", colNames = TRUE, rowNames = TRUE, append = F)

coef_boot |> 
  filter(!grepl("sd", term)) |> 
  ggplot(aes(term, estimate)) +
  facet_wrap(~term, scales = "free") +
  geom_quasirandom(data = coef_boot |> 
                     filter(!grepl("sd", term)) |> 
                     group_by(term) |> 
                     slice_sample(n = 200),
                   alpha = 0.1) +
  geom_hline(yintercept = 0, alpha = 0.5, linetype = 2) +
  geom_boxplot(width = 0.1, alpha = 0.5, fill = NA, size = 1, outliers = FALSE) +
  theme(axis.text.x = element_blank(),
        axis.title.x = element_blank()) +
  labs(y = "Estimate") +
  geom_text(
    data = coef_summary,
    aes(x = term, y = y_pos, label = label),
    hjust = -0.5, vjust = 1,
    inherit.aes = FALSE,
    size = 3
  )

# Covariate correlation
ggplot(cor_boot, aes(x = cor_temp_stick)) +
  geom_histogram(bins = 30) +
  coord_cartesian(expand = 0) +
  labs(x = "Correlation(temp slope, stick slope)")

summary(cor_boot$cor_temp_stick)
summary(abs(cor_boot$cor_temp_stick))

# Conditional predictions
pred_summary |>
  ggplot(aes(x = x, y = est, color = factor(age), fill = factor(age))) +
  geom_ribbon(aes(ymin = lwr, ymax = upr), alpha = 0.2, color = NA) +
  geom_line() +
  #facet_grid(variable~age) +
  facet_wrap(~variable, scales = "free_x") +
  labs(x = "Covariate trend", y = "Predicted size trend") +
  scale_color_manual(values = c("orange","green", "red", "blue" )) + # change colors here
  scale_fill_manual(values = c("orange","green", "red", "blue")) + # change colors here
  theme_minimal() +
  theme(
    legend.position = "right",
    text = element_text(size = 13)
  )


tiff(filename = "C:/RprojectsSerena/FORCE_Analyses/Fig.tiff",
     units="in", width=5, height=4.5, res=600)

### TO DO (SD) - done, see notes
# try with random factor year when estimating slope of length per site*age
# try models with either stsp*age and temp*age
# does it still make sense to include weight? try also without


##### old ####
### select only the significant slope of stsp: 26 obs
table_final6_signif_stsp <- table_final6_signif %>%
  filter(pvalue_LRT_stsp < 0.05)

# N=26
# dd collinear with stsp
M1<-lm(slope_year ~ age * slope_year_stsp + 
         # dd_year_avg_time_series +
         Abbo_samesize_avg_time_series,
       weights = 1/SE_slope, na.action = na.omit,data=table_final6_signif_stsp)
#vif(M1)
summary(M1)
anova(M1)
plot(M1)
visreg(M1)

# random factor: ns
M3a<-gls(slope_year ~ age * slope_year_stsp + 
           # dd_year_avg_time_series +
           Abbo_samesize_avg_time_series, method = "REML",
         na.action = na.omit,data=table_final6_signif_stsp)
M3b<-lme(slope_year ~ age * slope_year_stsp + 
           # dd_year_avg_time_series +
           Abbo_samesize_avg_time_series, random = ~1|sub.location,method = "REML",
         na.action = na.omit,data=table_final6_signif_stsp)
anova(M3a,M3b)

### cobsider also ns slopes of stsp:table_final6_signif dataset, N=30
M1<-lm(slope_year ~ age * slope_year_stsp + 
         dd_year_avg_time_series +
         Abbo_samesize_avg_time_series,
       weights = 1/SE_slope, na.action = na.omit,data=table_final6_signif)
vif(M1)
summary(M1)
anova(M1)
plot(M1)
visreg(M1)

# random factor: ns
M3a<-gls(slope_year ~ age * slope_year_stsp + 
           dd_year_avg_time_series +
           Abbo_samesize_avg_time_series, method = "REML",
         na.action = na.omit,data=table_final6_signif)
M3b<-lme(slope_year ~ age * slope_year_stsp + 
           dd_year_avg_time_series +
           Abbo_samesize_avg_time_series, random = ~1|sub.location,method = "REML",
         na.action = na.omit,data=table_final6_signif)
anova(M3a,M3b)

# when considering as covariates slopes of stsp over the whole period (2002-2023)
### only signif:
table_final6_signif_stsp_whole_period <- table_final6_signif %>%
  filter(pvalue_LRT_stsp_whole_period < 0.05)

M1<-lm(slope_year ~ age *slope_year_stsp_whole_period + 
         #dd_year_avg_time_series +
         Abbo_samesize_avg_time_series,
       weights = 1/SE_slope, na.action = na.omit,data=table_final6_signif_stsp_whole_period)
vif(M1)
summary(M1)
anova(M1)
plot(M1)
visreg(M1)

# random factor: signif
M3a<-gls(slope_year ~ age * slope_year_stsp_whole_period + 
           #dd_year_avg_time_series +
           Abbo_samesize_avg_time_series, method = "REML",
         na.action = na.omit,data=table_final6_signif_stsp_whole_period)
M3b<-lme(slope_year ~ age * slope_year_stsp_whole_period + 
           #dd_year_avg_time_series +
           Abbo_samesize_avg_time_series, random = ~1|sub.location,method = "REML",
         na.action = na.omit,data=table_final6_signif_stsp_whole_period)
anova(M3a,M3b)

# final:
M3b<-lme(slope_year ~ age * slope_year_stsp_whole_period + 
           #dd_year_avg_time_series +
           Abbo_samesize_avg_time_series, random = ~1|sub.location,method = "REML",
         na.action = na.omit,data=table_final6_signif_stsp_whole_period)
# marginal anova:
anova.lme(M3b, type = "marginal") 
summary(M3b)
rsquared(M3b) 

# when considering as covariates slopes of stsp over the whole period (2002-2023)
### also not signif:
M1<-lm(slope_year ~ age * slope_year_stsp_whole_period + 
         dd_year_avg_time_series +
         Abbo_samesize_avg_time_series,
       weights = 1/SE_slope, na.action = na.omit,data=table_final6_signif)
vif(M1)
summary(M1)
anova(M1)
plot(M1)
visreg(M1)

# random factor:signif
M3a<-gls(slope_year ~ age * slope_year_stsp_whole_period + 
           dd_year_avg_time_series +
           Abbo_samesize_avg_time_series, method = "REML",
         na.action = na.omit,data=table_final6_signif)
M3b<-lme(slope_year ~ age * slope_year_stsp_whole_period + 
           dd_year_avg_time_series +
           Abbo_samesize_avg_time_series, random = ~1|sub.location,method = "REML",
         na.action = na.omit,data=table_final6_signif)
anova(M3a,M3b)


# final:
M3b<-lme(slope_year ~ age * slope_year_stsp_whole_period + 
           dd_year_avg_time_series +
           Abbo_samesize_avg_time_series, random = ~1|sub.location,method = "REML",
         na.action = na.omit,data=table_final6_signif)
# marginal anova:
anova.lme(M3b, type = "marginal") 
summary(M3b)
rsquared(M3b) 


summary(table_final6_signif_stsp)
# show me where I have NA: Råneå
table_final6_signif_stsp[is.na(table_final6_signif_stsp$slope_year_stsp), ]
# so number of actual replicates used by models running on table_final4_signif is 30-1=29
