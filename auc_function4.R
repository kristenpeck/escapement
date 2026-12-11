#AUC estimator - function

# CCH:
# Dec 28 2020
# Simplified function version of Steve's AUC estimator. 
# Full equations in earlier version of code

# Dec 25 2020 fixed bug in zero.pred.start
# This is an R version of Steve's AUC estimator.
# Requires a data frame with at least 2 columns: julian date and count data
# Requires at least 2 surveys
# this version includes a calculator for adjusted fish days for 
# res time sensitivity tests.


#this script added to by K. Peck in 2021, 2022, fixed in 2023, used in 2024, 2025 and 2026
# it draws from SILs entered in the BC16 StreamInpection table, to which 
# obs efficiency is manually added in SIL(YEAR)OBSEFFICIENCY.csv
# based on comments
#Added individual species obeff in 2026


library(readxl)
library(tidyverse)
library(lubridate)


# Organize data from BC16 ####

options(scipen = 999)

# stream groupings:
group1 <- tibble(group.name = "Bulkley-Morice",
                 StreamName=c("BULKLEY RIVER - UPPER","MORICE RIVER",
                              "MORICE LAKE","TELKWA RIVER","GOSNELL CREEK",
                              "NANIKA RIVER","ATNA RIVER AND LAKE",
                              "OWEN CREEK","TOUHY CREEK","LAMPREY CREEK"))
group2 <- tibble(group.name = "Bear",
                 StreamName=c("BEAR RIVER","ASITKA LAKE","BEAR LAKE",
                              "SALIX CREEK","AZUKLOTZ CREEK"))
group3 <- tibble(group.name = "Lower Babine",
                 StreamName= c("MORRISON CREEK","TAHLO CREEK - (LOWER)",
                               "TAHLO CREEK - UPPER (SALMON CR.)",
                               "BABINE RIVER (SECTION 4)",
                               "BABINE RIVER (SECTION 5)",
                               "BABINE RIVER (SECTIONS 1 - 3)",
                               "NILKITKWA RIVER",	"ONERKA LAKE","NICHYESKWA RIVER",
                               "NINE MILE CREEK","FIVE MILE CREEK"))
group4 <- tibble(group.name = "Upper Babine",
                 StreamName=c("SHASS CREEK","SUTHERLAND RIVER",
                              "PIERRE CREEK","TWAIN CREEK","FOUR MILE CREEK",
                              "SOCKEYE CREEK (BABINE)", "TACHEK CREEK",
                              "SIX MILE CREEK (GULLWING CR.)","BABINE LAKE"))
group5 <- tibble(group.name = "Middle Skeena",
                 StreamName=c("ZYMOETZ RIVER - UPPER","KITSEGUECLA RIVER"))
group6 <- tibble(group.name = "Upper Skeena",
                 StreamName=c("KLUATANTAN LAKE","CHIPMUNK CREEK",
                              "KLUAYAZ CREEK & LAKE","SICINTINE RIVER AND LAKE",
                              "MOTASE LAKE","SKEENA RIVER - NORTH","OTSI CREEK",
                              "KLUAKAZ CREEK"))
group7 <- tibble(group.name="Spawning Channel",
                 StreamName=c("FULTON RIVER","PINKUT CREEK"))


groups <- rbind(group1,group2,group3,group4,group5,group6, group7)


## grab data out of the BC16 db export## NOTE this sheet does not change

streams<- read_excel("Streams.xlsx", sheet = "Streams") %>% 
  select(StreamId,StatArea,StreamName,REG_NAME)

#Export the SILs table, name with "-year" and add in the observer efficiency:

# bc16SILraw <- read_excel("StreamInspection-2025.xlsx") %>%
#     left_join(streams,by=c("StreamID"="StreamId"))
#export SILs and add column "ObsEfficiency" and manually fill in from comments
# bc16SILraw %>%
#   mutate(ObsEfficiency = 1) %>%
#   write_csv("SIL2025OBSEFFICIENCY.csv")


# check if obs eff is good or needs re-assessing:

bc16SIL <- read_excel("SIL2026OBSEFFICIENCY.xlsx") %>% 
  dplyr::left_join(streams,by=c("StreamID"="StreamId")) %>% 
  mutate(ObsEfficiency = as.numeric(ObsEfficiency)) %>% 
  mutate(Sock_AL_EstTotal = round(Sock_AL_Spawning/ObsEfficiency,0)) %>% 
  mutate(Chinook_AL_EstTotal = round(Chinook_AL_Spawning/ObsEfficiency,0)) %>% 
  mutate(Coho_AL_EstTotal = round(Coho_AL_Spawning/ObsEfficiency,0)) %>% 
  mutate(Pink_AL_EstTotal = round(Pink_AL_Spawning/ObsEfficiency,0)) %>% 
  mutate(SilDate = ymd(SilDate), 
         Sock_AL_Spawning = as.numeric(Sock_AL_Spawning),
         Sock_AL_Hold = as.numeric(Sock_AL_Hold),
         Sock_AL_EstTotal = as.numeric(Sock_AL_EstTotal),
         Sock_AD_Obs = as.numeric(Sock_AD_Obs),
         Coho_AL_Spawning = as.numeric(Coho_AL_Spawning),
         Coho_AL_Hold = as.numeric(Coho_AL_Hold),
         Coho_AL_EstTotal = as.numeric(Coho_AL_EstTotal),
         Pink_AL_Hold = as.numeric(Pink_AL_Hold),
         Pink_AL_Spawning = as.numeric(Pink_AL_Spawning),
         Pink_AL_EstTotal = as.numeric(Pink_AL_EstTotal),
         Chinook_AL_Spawning = as.numeric(Chinook_AL_Spawning),
         Chinook_AL_Hold = as.numeric(Chinook_AL_Hold),
         Chinook_AL_EstTotal = as.numeric(Chinook_AL_EstTotal)) %>% 
  filter(PrimaryPurpose %in% "Spawner Counts") %>% 
  filter(PrimaryInspMode %in% c("Helicopter","Stream Walk")) %>% 
  mutate(starttime = substr(StartTime,12,19),
         startdatetime = ymd_hms(paste(SilDate, starttime))) %>%
  mutate(endtime = substr(StopTime,12,19),
         enddatetime = ymd_hms(paste(SilDate, endtime))) %>%
  mutate(Julian = yday(SilDate)) %>%
  select(SilID,StreamID,StreamName,Year=`Inspection Year`,Date=SilDate,
         Julian,startdatetime,enddatetime,Observer,
         PrimaryInspMode,TargetSockeye,TargetCoho,TargetChin,
         TargetPink, Sock_AL_Hold,
         Sock_AL_Spawning,Sock_AL_ObsTotal,expanded.SK=Sock_AL_EstTotal,
         Sock_AD_Obs, Sock_AL_EstReliability, Sock_AL_FishCountability,
         Coho_AL_Hold,Coho_AL_Spawning,Coho_AL_ObsTotal,
         expanded.CO=Coho_AL_EstTotal,Coho_AL_EstReliability, 
         Coho_AD_Obs, Coho_AL_FishCountability,
         Pink_AL_Hold,Pink_AL_Spawning,Pink_AL_ObsTotal, 
         Pink_AD_Obs, expanded.PK=Pink_AL_EstTotal,
         Chinook_AL_Hold,Chinook_AL_Spawning,Chinook_AL_ObsTotal,
         expanded.CH=Chinook_AL_EstTotal,Chinook_AL_EstReliability,
         Chinook_AD_Obs, Chinook_AL_FishCountability)  %>% 
  arrange(Date)
str(bc16SIL)


# Identify stream where each species was targeted at least once:

SKstreams <- bc16SIL %>% 
  filter(TargetSockeye %in% T) %>% 
  arrange(StreamName)
SKstreams <- unique(SKstreams$StreamName)

COstreams <- bc16SIL %>% 
  filter(TargetCoho %in% T)%>% 
  arrange(StreamName)
COstreams <- unique(COstreams$StreamName)

CHstreams <- bc16SIL %>% 
  filter(TargetChin %in% T)%>% 
  arrange(StreamName)
CHstreams <- unique(CHstreams$StreamName)

PKstreams <- bc16SIL %>% 
  filter(TargetPink %in% T)%>% 
  arrange(StreamName)
PKstreams <- unique(PKstreams$StreamName)


SK.data.setup <- vector("list",length(SKstreams))
names(SK.data.setup) <- SKstreams

for (i in 1:length(SKstreams)){
  SK.data.setup[[i]] <- bc16SIL %>% 
      filter(StreamName %in% SKstreams[i]) %>% 
      select(Date,julian=Julian, count.hold = Sock_AL_Hold, 
             count.spawner=Sock_AL_Spawning,
             count.dead = Sock_AD_Obs,
             expanded = expanded.SK, Observer) %>% #ObsEfficiency, 
      as.data.frame() %>% 
    write_csv(file = paste0("./SK2026/",SKstreams[i],"2026",".csv"))
    }

# just for 2022-add observation for lower tahlo:

# SK.data.setup[]$`TAHLO CREEK - (LOWER)`[4,"Date"] <- ymd("2022-10-10")
# SK.data.setup[]$`TAHLO CREEK - (LOWER)`[4,"julian"] <- yday(ymd("2022-10-10"))
# SK.data.setup[]$`TAHLO CREEK - (LOWER)`[4,"expanded.SK"] <- 0


#CO

CO.data.setup <- vector("list",length(COstreams))
names(CO.data.setup) <- COstreams

for (i in 1:length(COstreams)){
  CO.data.setup[[i]] <- bc16SIL %>% 
    filter(StreamName %in% COstreams[i]) %>% 
    select(Date,julian=Julian, count.hold = Coho_AL_Hold, 
           count.spawner=Coho_AL_Spawning,
           count.dead = Coho_AD_Obs,
           expanded = expanded.CO, Observer) %>% #ObsEfficiency, 
    as.data.frame() %>% 
    write_csv(file=paste0("./CO2026/",COstreams[i],"2026",".csv"))
}


CH.data.setup <- vector("list",length(CHstreams))
names(CH.data.setup) <- CHstreams

for (i in 1:length(CHstreams)){
  CH.data.setup[[i]] <- bc16SIL %>% 
    filter(StreamName %in% CHstreams[i]) %>% 
    select(Date, julian=Julian, count.hold = Chinook_AL_Hold, 
           count.spawner=Chinook_AL_Spawning,
           count.dead = Chinook_AD_Obs,
           expanded = expanded.CH, Observer) %>% #ObsEfficiency, 
    as.data.frame() %>% 
    write_csv(paste0("./CH2026/",CHstreams[i],"2026",".csv"))
}

PK.data.setup <- vector("list",length(PKstreams))
names(PK.data.setup) <- PKstreams

for (i in 1:length(PKstreams)){
  PK.data.setup[[i]] <- bc16SIL %>% 
    filter(StreamName %in% PKstreams[i]) %>% 
    select(Date,julian=Julian, count.hold = Pink_AL_Hold, 
           count.spawner=Pink_AL_Spawning,
           count.dead = Pink_AD_Obs,
           expanded = expanded.PK, Observer) %>%
    #mutate(expanded = count.spawner/0.8) %>%  
    as.data.frame() %>% 
    write_csv(file = paste0("./PK2026/",PKstreams[i],"2026",".csv"))
}

SK.data.setup
CH.data.setup
CO.data.setup
PK.data.setup




SK.df <- do.call(rbind.data.frame, SK.data.setup) 

SK.df <- SK.df %>% 
  mutate(stream = gsub("\\..*","",row.names(SK.df))) %>% 
  mutate(year = year(Date), species = "SK") %>% 
  mutate(stream = ifelse(stream %in% "TAHLO CREEK - UPPER (SALMON CR",
                         "TAHLO CREEK - UPPER (SALMON CR.)",stream)) %>% 
  left_join(groups, by=c("stream"="StreamName")) 
  
unique(SK.df$group.name)


# Plot expanded stream observations by stream group:

(plot.SK.Bear <- ggplot(SK.df[SK.df$group.name %in% c("Bear"),], aes(x=julian))+
  geom_point(aes(y=expanded, col=stream), size=1.5) +
  geom_line(aes(y=expanded, col=stream), linewidth=1) +
  labs(col="", y="expanded SK spawners", x="Julian day")+
  theme(legend.position = "bottom")+
    guides(color = guide_legend(nrow = 2, byrow = TRUE)))

(plot.SK.L.Babine <- ggplot(SK.df[SK.df$group.name %in% c("Lower Babine"),], aes(x=julian))+
  geom_point(aes(y=expanded, col=stream), size=1.5) +
  geom_line(aes(y=expanded, col=stream), linewidth=1) +
  labs(col="",y="expanded SK spawners", x="Julian day")+
    theme(legend.position = "bottom")+
    guides(color = guide_legend(nrow = 4, byrow = TRUE)))

(plot.SK.U.Babine <- ggplot(SK.df[SK.df$group.name %in% c("Upper Babine"),], aes(x=julian))+
    geom_point(aes(y=expanded, col=stream), size=1.5) +
    geom_line(aes(y=expanded, col=stream), linewidth=1) +
    labs(col="",y="expanded SK spawners", x="Julian day")+
    theme(legend.position = "bottom")+
    guides(color = guide_legend(nrow = 4, byrow = TRUE)))

(plot.SK.Bulkey.Morice <- ggplot(SK.df[SK.df$group.name %in% c("Bulkley-Morice"),], aes(x=julian))+
  geom_point(aes(y=expanded, col=stream), size=1.5) +
  geom_line(aes(y=expanded, col=stream), linewidth=1) +
  labs(col="",y="expanded SK spawners", x="Julian day")+
    theme(legend.position = "bottom")+
    guides(color = guide_legend(nrow = 2, byrow = TRUE)))

SK.df %>% 
  select(stream,Date,count.hold, count.spawner, count.dead,expanded)

#CH

CH.df <- do.call(rbind.data.frame, CH.data.setup) 

CH.df <- CH.df %>% 
  mutate(stream = gsub("\\..*","",row.names(CH.df))) %>% 
  mutate(year = year(Date), species = "CH") %>% 
  mutate(stream = ifelse(stream %in% "TAHLO CREEK - UPPER (SALMON CR",
                         "TAHLO CREEK - UPPER (SALMON CR.)",stream)) %>% 
  left_join(groups, by=c("stream"="StreamName")) 

unique(CH.df$group.name)


(plot.CH.Bear <- ggplot(CH.df[CH.df$group.name %in% c("Bear"),], aes(x=julian))+
  geom_point(aes(y=expanded, col=stream), size=1.5) +
  geom_line(aes(y=expanded, col=stream), linewidth=1) +
  labs(col="Chinook\n Stream",y="expanded CH spawners", x="Julian day")+
    theme(legend.position = "bottom")+
    guides(color = guide_legend(nrow=2, byrow = T)))

(plot.CH.L.Babine <- ggplot(CH.df[CH.df$group.name %in% c("Lower Babine"),], aes(x=julian))+
  geom_point(aes(y=expanded, col=stream), size=1.5) +
  geom_line(aes(y=expanded, col=stream), linewidth=1) +
  labs(col="Chinook\n Stream",y="expanded CH spawners", x="Julian day")+
    theme(legend.position = "bottom")+
    guides(color = guide_legend(nrow=2, byrow = T)) )

(plot.CH.Bulkley.Morice <- ggplot(CH.df[CH.df$group.name %in% c("Bulkley-Morice"),], aes(x=julian))+
  geom_point(aes(y=expanded, col=stream), size=1.5) +
  geom_line(aes(y=expanded, col=stream), linewidth=1) +
  labs(col="Chinook\n Stream",y="expanded CH spawners", x="Julian day")+
    theme(legend.position = "bottom")+
    guides(color = guide_legend(nrow=2, byrow = T)))

CH.df %>% 
  select(stream,Date,year,species,count.hold, count.spawner, count.dead, expanded)

#CO

CO.df <- do.call(rbind.data.frame, CO.data.setup) 

CO.df <- CO.df %>% 
  mutate(stream = gsub("\\..*","",row.names(CO.df))) %>% 
  mutate(year = year(Date), species = "CO") %>% 
  mutate(stream = ifelse(stream %in% "TAHLO CREEK - UPPER (SALMON CR",
                         "TAHLO CREEK - UPPER (SALMON CR.)",stream)) %>% 
  left_join(groups, by=c("stream"="StreamName")) 

unique(CO.df$group.name)


(plot.CO.Bear <- ggplot(CO.df[CO.df$group.name %in% c("Bear"),], aes(x=julian))+
  geom_point(aes(y=expanded, col=stream), size=1.5) +
  geom_line(aes(y=expanded, col=stream), linewidth=1) +
  labs(col = "Coho\n Stream",y="expanded CO spawners", x="Julian day")+
    theme(legend.position = "bottom"))

(plot.CO.L.Babine <- ggplot(CO.df[CO.df$group.name %in% c("Lower Babine"),], aes(x=julian))+
  geom_point(aes(y=expanded, col=stream), size=1.5) +
  geom_line(aes(y=expanded, col=stream), linewidth=1) +
  labs(col = "Coho\n Stream",y="expanded CO spawners", x="Julian day")+
    theme(legend.position = "bottom"))

(plot.CO.Bulkley.Morice <- ggplot(CO.df[CO.df$group.name %in% c("Bulkley-Morice"),], aes(x=julian))+
  geom_point(aes(y=expanded, col=stream), size=1.5) +
  geom_line(aes(y=expanded, col=stream), linewidth=1) +
  labs(col = "Coho\n Stream",y="expanded CO spawners", x="Julian day")+
    theme(legend.position = "bottom"))

(plot.CO.Mid.Skeena<- ggplot(CO.df[CO.df$group.name %in% c("Middle Skeena"),], aes(x=julian))+
  geom_point(aes(y=expanded, col=stream), size=1.5) +
  geom_line(aes(y=expanded, col=stream), linewidth=1) +
  labs(col = "Coho\n Stream",,y="expanded CO spawners", x="Julian day")+
    theme(legend.position = "bottom"))


CO.df %>% 
  select(stream,Date,count.hold, count.spawner, count.dead, expanded)


#PK
PK.df <- do.call(rbind.data.frame, PK.data.setup) 

PK.df <- PK.df %>% 
  mutate(stream = gsub("\\..*","",row.names(PK.df))) %>% 
  mutate(year = year(Date), species = "PK") %>% 
  left_join(groups, by=c("stream"="StreamName")) 

(plot.PK <- ggplot(PK.df, aes(x=julian))+
  geom_point(aes(y=expanded, col=stream), size=1.5) +
  geom_line(aes(y=expanded, col=stream), linewidth=1) +
  labs(col="Pink\n Stream",,y="expanded PK spawners", x="Julian day")+
    theme(legend.position="bottom")+
    guides(col=guide_legend(nrow=3,byrow=TRUE)))

PK.df %>% 
  select(stream,Date,count.hold, count.spawner, count.dead, expanded)


# # # # # # # # # # # # # # # # # # #
#### Formulas for fish days and AUC ####
# # # # # # # # # # # # # # # # # # #


#Charmaine's original functions:

# 
# data <- read.csv("data/Nanika_2019.csv")
# 
# organize_data <- function (data) {
# 
# data %>%
# 
#   add_row(julian=0, count=0) %>%
#   arrange(julian) %>%
#   mutate(day = julian,
#          count = count / obs.eff) %>%
#   select(count, day)%>%
#   mutate(survey = seq(1, nrow(data)+1, by=1))
# 
# }
# 

# #calculate fish days
# 
# calc_fish_days <- function (data) {
# 
#   data$day[data$day == 0] <- data$day[2] -
#     (min(res.time, ((data$count[2] /
#                        (sqrt((data$count[3] - data$count[2])^2))) *
#                       (data$day[3] - data$day[2]))))
# 
#   data %>% mutate(day_1 = lag(day)) %>% mutate(count_1 = lag(count)) %>%
#     mutate(int= day - day_1) %>%
#     mutate(fish_days = int*(count+count_1)) %>%
#     summarize(fish_days = sum(na.omit(fish_days)))
# 
# }
# 
# calc_fish_days(organize_data(data.raw))

#calculate estimate # this should just be a straight fish days/res.time.. but does something a bit different
# 
# calc_auc_est <- function (data) {
# 
#   fish_days <-  fish_days <- data %>%
#     organize_data() %>%
#     calc_fish_days()
# 
#   data <-  data %>% organize_data()
# 
#   ((fish_days +
#       (data$count[length(data$count)] *
#          ((max(data$day) +
#              min(res.time, ((data$count[length(data$count)] /
#                                sqrt((data$count[nrow(data)]- data$count[nrow(data)-1])^2)) *
#                               (data$day[nrow(data)] - data$day[nrow(data)-1])))) - max(data$day))))/2)/
#     res.time
# 
# }
# calc_auc_est(data.raw)
# 
# # 
# calc_auc_est(data)





# Example data 
data.raw <- data.frame(expanded = c(113/0.85,420/0.85,32/.9),
                   julian = c(241,252,261))
ggplot(data.raw)+
  geom_point(aes(x=julian,y=expanded))+
  geom_line(aes(x=julian,y=expanded))

# 
# # Nanika BF observations from 2018:
# 
# data.BFNan2018 <- data.frame(expanded = c(3125,6931,6225,7987,831),
#                              julian = c(246,256,264,270,285))
# 
# ggplot(data.BFNan2018)+
#   geom_point(aes(x=julian,y=expanded))+
#   geom_line(aes(x=julian,y=expanded))
# 
# #BF used a residence time of 15 days and got an estimate of 15301 (looks like he used both holding and spawning)
# 
# 
# 
# # Nanika BF observations from 2019:
# 
# data.BFNan2019 <- data.frame(expanded = c(0,10579,13958,7753,224),
#                              julian = c(240,253,265,276,290))
# 
# ggplot(data.BFNan2019)+
#   geom_point(aes(x=julian,y=expanded))+
#   geom_line(aes(x=julian,y=expanded))
# #BF used a residence time of 21 days and got an estimate of 24517 (looks like he used both holding and spawning)
# 
# 
# 
# # Babine S4 BF observations from 2018:
# 
# data.BFBab42018 <- data.frame(expanded = c(0,0,33,8222,11444,3389,1933,18,33,4,0),
#                               julian = c(248,257,265,271,283,290,297,309,318,327,338))
# 
# ggplot(data.BFBab42018)+
#   geom_point(aes(x=julian,y=expanded))+
#   geom_line(aes(x=julian,y=expanded))
# #BF used a residence time of 18 days and got an estimate of 12875
# #He appeared to use both holding and spawning fish in this one
# 
# 
# 
# # Babine S4 BF observations from 2019:
# 
# data.BFBab42019 <- data.frame(expanded = c(0,2111,7667,1500,58),
#                              julian = c(251,264,275,289,298))
# 
# ggplot(data.BFBab42019)+
#   geom_point(aes(x=julian,y=expanded))+
#   geom_line(aes(x=julian,y=expanded))
# #BF used a residence time of 18 days and got an estimate of 7667. 
# #Can't reproduce so I guess he just picked the peak count?
# 
# 
# 
# # Babine S4 BF observations from 2020:
# 
# data.BFBab42020 <- data.frame(expanded = c(0,200,700,211,7,0),
#                               julian = c(259,267,275,287,301,308))
# 
# ggplot(data.BFBab42020)+
#   geom_point(aes(x=julian,y=expanded))+
#   geom_line(aes(x=julian,y=expanded))
# #BF used a residence time of 18 days and got an estimate of 700
# # auc is 634... so he used the peak count instead looks like.


# # Hypothetical Nanika from 2023:
# 
# data.KPNan2023 <- data.frame(expanded = c(315,476),
#                               julian = c(252,264))
# yday(ymd("2023-09-09"))
# 
# ggplot(data.KPNan2023)+
#   geom_point(aes(x=julian,y=expanded))+
#   geom_line(aes(x=julian,y=expanded))
# #Used a residence time of 15 days and got an estimate of  with both holding and spawning fish together
# 

#Hypothetical Nanika from 2023:

data.KPNan2024 <- data.frame(expanded = c(1125,3047,3763,1882),
                              julian = c(240,252,260,271))
yday(ymd("2024-09-27"))

ggplot(data.KPNan2024)+
  geom_point(aes(x=julian,y=expanded))+
  geom_line(aes(x=julian,y=expanded))
#Used a residence time of 15 days and got an estimate of  with both holding and spawning fish together



# # Hypothetical BearR PK from 2023:
# 
# data.KPBearR2023 <- data.frame(expanded = c(2,20,19,15),
#                              julian = c(233,244,255,265))
# yday(ymd("2023-09-22"))
# 
# ggplot(data.KPNan2023)+
#   geom_point(aes(x=julian,y=expanded))+
#   geom_line(aes(x=julian,y=expanded))
# #Used a residence time of 15 days and got an estimate of  with both holding and spawning fish together
# 
# 
# # Checking BF's calc of Chinook AUC:
# 
# data.BFBab42019CH <- data.frame(expanded = c(0,244,622,128,70,0),
#                              julian = c(251,264,275,289,298,317))
# 
# 
# ggplot(data.BFBab42019CH)+
#   geom_point(aes(x=julian,y=expanded))+
#   geom_line(aes(x=julian,y=expanded))
# #Used a residence time of 18 days and got an estimate of 703 with just spawning fish (AUC=730, maybe typo?) 
# 
# 
# data.BFMor2019CH <- data.frame(expanded = c(4560,4489,8850,39),
#                                 julian = c(240,253,265,290))
# 
# 
# ggplot(data.BFMor2019CH)+
#   geom_point(aes(x=julian,y=expanded))+
#   geom_line(aes(x=julian,y=expanded))
# #Used a residence time of 21 days and got an estimate of 11838 with just surveys before Nov..weird extra in Dec 
# # cannot reproduce with or without holding fish..
# 
# 
# data.BFMor2018CH <- data.frame(expanded = c(5994,7600,8000,8149,674),
#                                julian = c(246,256,264,270,285))
# 
# ggplot(data.BFMor2018CH)+
#   geom_point(aes(x=julian,y=expanded))+
#   geom_line(aes(x=julian,y=expanded))
# 
# #residence time of 21, est of 14700 appeared to use the holding fish as well as spawners, though this might have been a typo...
# # AUC est 14684
# 
#TBC downstream of fence:
data.Tobog2023 <- data.frame(expanded = c(146,182,166),
                             julian = c(276,285,296))

ggplot(data.Tobog2023)+
  geom_point(aes(x=julian,y=expanded))+
  geom_line(aes(x=julian,y=expanded))


data.MorrisonLk2024 <- data.frame(expanded = c(146,182,166),
                             julian = c(276,285,296))

ggplot(data.MorrisonLk2024)+
  geom_point(aes(x=julian,y=expanded))+
  geom_line(aes(x=julian,y=expanded))


data.BearR2024lower <- data.frame(expanded = c((118/.8),91/.85,1/.8),
                                  julian = c(248,262,273))


data.BearR2024upper <- data.frame(expanded = c(950/.9,980/.85,22.8),
                             julian = c(248,262,273))
data.Pierre2024 <- data.frame(expanded = c(562,1937,2800,1300),
                                  julian = c(213,222,235,241))


ggplot()+
  geom_line(data = data.BearR2024lower, aes(x=julian,y=expanded), col="blue")+
  geom_line(data = data.BearR2024upper, aes(x=julian,y=expanded), col="green")

data.Onerka2025 <- data.frame(expanded = c(0,88,41,33),
                              julian = c(252,261,273,281))

## Functions-KP adjusted ##

#this function adds a first 0 to the observations at day 0, and another 0 count at the end
#I made this function calculate the first theoretical day instead of having it in the calc_fish_days function



organize_data <- function (data) {
  
  data %>%
    mutate(count=as.numeric(expanded)) %>% 
    add_row(julian=0, count=0) %>%
    add_row(julian = 364, count=0) %>% 
    arrange(julian) %>%
    select(count, day=julian)%>%
    mutate(survey = seq(1, nrow(data)+2, by=1)) %>%  #numbers the surveys
    #add theoretical first day
    mutate(day.x1 = lead(day,1)-res.time) %>% 
    mutate(day.x2 = lead(day,1)-
             lead(count,1)/(abs(lead(count,2)-lead(count,1))/(lead(day,2)-lead(day,1)))) %>% 
    mutate(day = ifelse(day %in% 0, pmax(day.x1,day.x2, na.rm=T),day)) %>% 
    #add theoretical last day 
    mutate(day.x3 = lag(day,1)+res.time) %>% 
    mutate(day.x4 = lag(day,1)-
             lag(count,1)/(abs(lag(count,2)-lag(count,1))/(lag(day,2)-lag(day,1)))) %>% 
    mutate(day = ifelse(day %in% last(day), pmin(day.x3,day.x4, na.rm=T),day)) %>% 
    select(-c(day.x1,day.x2, day.x3, day.x4))
}   






# Fish days function:

calc_fish_days <- function (data) {
  
  data %>% mutate(day_1 = lag(day)) %>% 
    mutate(count_1 = lag(count)) %>%
    mutate(int = day - day_1) %>% 
    mutate(fish_days = c(NA,diff(day)*zoo::rollmean(count,2))) %>% 
    summarize(fish_days = sum(na.omit(fish_days))) 
}


# AUC calc (fish days/RT)

calc_auc_est <- function (data) {
  data %>% 
    organize_data() %>% 
    calc_fish_days() %>% 
    mutate(auc = fish_days/res.time) %>% 
    select(auc)
}


#example data analysis - Morrison Lk 2025
data.df <- data.frame(expanded = c(30,110,95,48,6),
                            julian = c(254,266,275,282,293))


res.time = 8
organize_data(data = data.raw)
calc_fish_days(organize_data(data.raw))
calc_auc_est(data.raw)





#example data analysis - 2026
data.df <- data.frame(expanded = c(5100/.8,4000/.8),
                      julian = c(257,267))

res.time = 12
organize_data(data = data.df)
calc_fish_days(organize_data(data.df))
calc_auc_est(data.df)



# AUC estimates ####

#set observer efficiency and residence time. 

#this not used
obs.eff <- 1 #is 1, this is because counts are already expanded by obs.eff

min.res.time <- 10
max.res.time <- 10

min.obs.eff <- 1
max.obs.eff <- 1


#stream by stream:

res.time.df <- read_excel("AUC_residencetime.xlsx", 
                          sheet="ResidenceTime")


# Sockeye

res.time.AUC.SK <- res.time.df %>% 
  filter(calc.type %in% "AUC", year %in% 2026, species %in% "SK")
unique(res.time.AUC.SK$species)

x <- intersect(names(SK.data.setup), unique(res.time.AUC.SK$stream))

AUC.SK <- SK.data.setup[x]

# loop all AUC calcs

SK.AUC.estimates <- data.frame(stream = names(AUC.SK), 
                               res.time = NA, fish.days = NA, auc.est = NA)

for (i in 1:length(names(AUC.SK))){
  data <- data.frame(AUC.SK[i])
  names(data) <-  c("Date", "julian", "count.hold", "count.spawner", 
                    "count.dead", "expanded", "Observer")
  res.time <- unlist(c(res.time.AUC.SK[which(res.time.AUC.SK$stream %in% names(AUC.SK[i])),
                                       "residence.time1"], use.names= F))
  
  org.data <- organize_data(data)
  SK.AUC.estimates$res.time[i] <- res.time
  SK.AUC.estimates$fish.days[i] <- round(calc_fish_days(org.data),0)
  SK.AUC.estimates$auc.est[i] <- round(calc_auc_est(data),0)
  
}

SK.AUC.estimates





# Chinook

res.time.AUC.CH <- res.time.df %>% 
  filter(calc.type %in% "AUC", year %in% 2026, species %in% "CH")

x <- intersect(names(CH.data.setup), unique(res.time.AUC.CH$stream))

AUC.CH <- CH.data.setup[x]

# loop all AUC calcs

CH.AUC.estimates <- data.frame(stream = names(AUC.CH), 
                               res.time = NA, fish.days = NA, auc.est = NA)

for (i in 1:length(names(AUC.CH))){
  data <- data.frame(AUC.CH[i])
  names(data) <-  c("Date", "julian", "count.hold", "count.spawner", 
                    "count.dead", "expanded", "Observer")
  res.time <- unlist(c(res.time.AUC.CH[which(res.time.AUC.CH$stream %in% names(AUC.CH[i])),
                                       "residence.time1"], use.names= F))
  
  org.data <- organize_data(data)
  CH.AUC.estimates$res.time[i] <- res.time
  CH.AUC.estimates$fish.days[i] <- round(calc_fish_days(org.data),0)
  CH.AUC.estimates$auc.est[i] <- round(calc_auc_est(data),0)
  
}

CH.AUC.estimates



# Coho

res.time.AUC.CO <- res.time.df %>% 
  filter(calc.type %in% "AUC", year %in% 2026, species %in% "CO")

x <- intersect(names(CO.data.setup), unique(res.time.AUC.CO$stream))

AUC.CO <- CO.data.setup[x]

# loop all AUC calcs

CO.AUC.estimates <- data.frame(stream = names(AUC.CO), 
                               res.time = NA, fish.days = NA, auc.est = NA)

for (i in 1:length(names(AUC.CO))){
  data <- data.frame(AUC.CO[i])
  names(data) <-  c("Date", "julian", "count.hold", "count.spawner", 
                    "count.dead", "expanded", "Observer")
  res.time <- unlist(c(res.time.AUC.CO[which(res.time.AUC.CO$stream %in% names(AUC.CO[i])),
                                       "residence.time1"], use.names= F))
  
  org.data <- organize_data(data)
  CO.AUC.estimates$res.time[i] <- res.time
  CO.AUC.estimates$fish.days[i] <- round(calc_fish_days(org.data),0)
  CO.AUC.estimates$auc.est[i] <- round(calc_auc_est(data),0)
  
}

CO.AUC.estimates



# Pinks

res.time.AUC.PK <- res.time.df %>% 
  filter(calc.type %in% "AUC", year %in% 2026, species %in% "PK")

x <- intersect(names(PK.data.setup), unique(res.time.AUC.PK$stream))

AUC.PK <- PK.data.setup[x]

# loop all AUC calcs

PK.AUC.estimates <- data.frame(stream = names(AUC.PK), 
                               res.time = NA, fish.days = NA, auc.est = NA)

for (i in 1:length(names(AUC.PK))){
  data <- data.frame(AUC.PK[i])
  names(data) <-  c("Date", "julian", "count.hold", "count.spawner", 
                    "count.dead", "expanded", "Observer")
  res.time <- unlist(c(res.time.AUC.PK[which(res.time.AUC.PK$stream %in% names(AUC.PK[i])),
                                       "residence.time1"], use.names= F))
  
  org.data <- organize_data(data)
  PK.AUC.estimates$res.time[i] <- res.time
  PK.AUC.estimates$fish.days[i] <- round(calc_fish_days(org.data),0)
  PK.AUC.estimates$auc.est[i] <- round(calc_auc_est(data),0)
  
}

PK.AUC.estimates





# (org.data <- organize_data(data))
# 
# #calculate fish days
# 
# calc_fish_days(org.data)
# #calculate estimate
# 
# calc_auc_est(data)







# #all of one species at a time (not finished):
# res.time.df <- read_excel("AUC_residencetime.xlsx", sheet="ResidenceTime")
# tmp <- res.time.df %>% 
#   filter(!is.na(year)) %>% 
#   inner_join(SK.df, by=c("year","species","stream"))
# 
# data <- SK.df 
# 
# res.time <- 18
# 
# (org.data <- organize_data(data))
# 
# #calculate estimate
# 
# calc_auc_est(data)
# 
# #calculate fish days
# 
# calc_fish_days(org.data)
# 

