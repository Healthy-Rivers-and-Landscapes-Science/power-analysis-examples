# ============================================================
# Title: HRL Outflow Hypothesis 2 Power Analysis - Data Preparation
#Power to detect spatial shifts in YoY LFS distribution
# Author: Michael Tillotson, PhD
# Affiliation: ICF
# Date: 2026-06-15, updated 2026-12-07
# Script version: 1.0
# Project: Healthy Rivers and Landscapes Science Plan
# ============================================================
#   Description:
#   This script ingests CDFW 20mm and SLS survey data and CDEC flow
# data and prepares the data for analysis. Processed data objects are then 
# used in the `HRL H2 Power Analysis.R` script. 
# ------------------------------------------------------------
#   Dependencies: 
#   `HRL H2 helper functions.R`
# ============================================================

#load libraries
library(tidyverse)
library(deltafish)
library(deltamapr)
library(sf)
library(gt)
library(EflowStats)
library(patchwork)
library(terra)
library(scales)
library(rvest)
library(patchwork)

source("HRL H2 helper functions.R")

select <- dplyr::select

##############################################################################
#Obtain LFS Catch Data for 20mm and SLS survey from deltafish pacakge#########
##############################################################################

# -------------------------------
#Create the deltafish database to work from
# -------------------------------
#create_fish_db(update=T)

# -------------------------------
#open connection to deltafish database
# -------------------------------

db_deltafish <- open_database()

# -------------------------------
#Combine the deltafish survey and fish data, keep only LFS data from 20mm and SLS
#Zeros are explicit in the deltafish datbase
# -------------------------------

deltafishLFS <- left_join(open_survey(db_deltafish)%>%
                               dplyr::filter(Date>"1992-9-30",
                                      Source%in%c("20mm","SLS")),
                             open_fish(db_deltafish)%>%
                            dplyr::filter(Taxa=="Spirinchus thaleichthys"))%>%
   collect()%>% 
  #Additional manipulation of the joined data can be applied after the collect() call
  filter(is.na(Latitude)==F&is.na(Longitude)==F&is.na(Tow_volume)==F) #Remove any samples with missing location or volume data

close_database(db_deltafish)

##############################################################################
#Set up spatial data objects##################################################
##############################################################################

# -------------------------------
#Create a data frame with the Bay Study age-length classifications by month 
#for LFS
# -------------------------------

baystudyAges <-data.frame(matrix(c(
  40,90,1,
  42,93,2,
  46,96,3,
  52,100,4,
  59,105,5,
  67,108,6,
  71,111,7,
  75,114,8,
  80,117,9,
  83,120,10,
  85,122,11,
  87,124,12),ncol = 3,byrow=T))%>%
  rename("Age0Cut"="X1",
         "Age1Cut"="X2",
         "Month"="X3",)
# -------------------------------
#Create spatially referenced data table retaining only necessary variables from the
#LFS data and removing any older (i.e. non age-0) LFS
# -------------------------------

lfsSamples <- 
  deltafishLFS%>%
  select(Source:Date,Survey,SampleID,Tow_volume,Length,Count)%>%#keep only needed columns
  mutate(Year = year(Date), #Add year, month and water year variables
         Month = month(Date),
         WY = get_waterYear(Date))%>% 
  left_join(baystudyAges)%>%#Attach age-length classifications
  mutate(isYoY = if_else(is.na(Length)==T|Length<Age0Cut,T,F),#identify zero-catch and age-0 rows
         Count = if_else(isYoY==T,Count,0))%>% #Replace Age-1+ catches with 0
  select(-c(Age0Cut,Age1Cut,isYoY,Length))%>%# Remove unnecessary columns
  group_by(across(-Count))%>% #Collapse to tow-level data
  summarise(towCatch = sum(Count))%>% #Sum across length frequencies
  ungroup()%>%
  group_by(Source)%>% #Account for variability in tow volume
  mutate(CPUV = towCatch/Tow_volume, #Calculate CPUV by tow
         standardCatch = round(CPUV*mean(Tow_volume),2))%>% #Multiply CPUV for each by by study-specific mean tow volume
  ungroup()%>%
  select(-c(CPUV,towCatch))%>%
  st_as_sf(
  coords = c("Longitude", "Latitude"),   
  crs = 4326
) |>
  st_transform(3310) #convert to NAD83 / California Albers


#Identify most robustly sampled stations and exclude Napa
core_stations <- lfsSamples%>%as_tibble()%>%
  select(Source,WY,Station)%>%
  distinct()%>%
  group_by(Source,Station)%>%
  summarise(nYears = n())%>%
  filter((nYears>15&Source=="SLS")|(nYears>27))%>%
  mutate(Keep = T)%>%
  ungroup()%>%
  filter(Station>399)#Exclude Napa

#Keep only SLS stations sampled at least 16 years and 20mm stations sampled
#at least 28 years. Keep only surveys between January and June
lfsSamples <- lfsSamples%>%
  left_join(core_stations)%>%
  filter(Keep==T)%>%select(-Keep)%>%
  filter(Month<6,Month>1) 



# -------------------------------
#Subset the data by study
# -------------------------------

SLS <- lfsSamples%>%filter(Source=="SLS")
class(SLS) #confirm remains sf 

TMM<- lfsSamples%>%filter(Source=="20mm")
class(TMM) #confirm remains sf 

# ------------------------------------------------------------
#DEFINE LONGITUDINAL AXIS FROM *ALL* STATIONS, by survey
# -----------------------------------------------------------

axis_vec_SLS <- define_longitudinal_axis(SLS)
axis_vec_20mm <- define_longitudinal_axis(TMM)


# -------------------------------
#Define and project to 1-d a shared eastern reference point
# -------------------------------
ref_point <- st_as_sf(
  data.frame(x = -138000, y = 10000),
  coords = c("x", "y"),
  crs = st_crs(lfsSamples)
)

ref_proj <- as.numeric(st_coordinates(ref_point) %*% axis_vec_SLS)

##############################################################################
#======================== Dayflow Data with WYT=============================##
##############################################################################

# -------------------------------
#Get water year index and type from CDEC via html code
# -------------------------------

# Read the HTML content from the URL and extract the table
url <- "https://cdec.water.ca.gov/reportapp/javareports?name=WSIHIST"
webpage <- read_html(url)

html_structure <- webpage %>% html_nodes("main") %>% html_text()

text_table <- webpage %>%
  html_node("pre") %>%
  html_text()

# -------------------------------
# Split the text into lines
# -------------------------------

table_names <- c("WY",  "SacOM", "SacAJ",   "SacTotal",   "SacIndex", "SacWYType", "SJROM", "SJRAJ",   "SJRTotal",  "SJRIndex", "SJRWYType")
data <- strsplit(text_table, "\n")[[1]][c(21:138)]%>%
  data.frame()

names(data)<-"String"

Hydro_Class <-  do.call(rbind, strsplit(data$String,"   "))%>%
  data.frame()%>%
  mutate(X12 = str_remove(X12," \r"))%>%select(-X7)%>%
  mutate(X1 = as.numeric(X1))

names(Hydro_Class) <- table_names

# -------------------------------
#Download dayflow excel files from CNRA
# -------------------------------

dayflow <- c(
  "https://data.cnra.ca.gov/dataset/06ee2016-b138-47d7-9e85-f46fae674536/resource/cb04e626-9729-4105-af81-f6e5a37f116a/download/dayflow-results-1984-1996.csv",
  "https://data.cnra.ca.gov/dataset/06ee2016-b138-47d7-9e85-f46fae674536/resource/21c377fe-53b8-4bd6-9e1f-2025221be095/download/dayflow-results-1997-2025.csv"
) %>%
  map(function(u) {
    tmp <- tempfile(fileext = ".csv")
    download.file(u, tmp, mode = "wb")
    read_csv(tmp, show_col_types = FALSE)
  }) %>%
  bind_rows()%>%
  #Fix date format at add day of water year
  dplyr::mutate(Date = as.Date(Date, format = "%m/%d/%Y"),
                dowy = get_waterYearDay(Date),
                WY = get_waterYear(Date))%>%
  select(-Year)%>%
  left_join(Hydro_Class%>%select(WY,SacWYType),by="WY")%>%
  select(-Y)%>%
  #Fix exports vs export issue
  mutate(EXPORT = if_else(is.na(EXPORT)==T,EXPORTS,EXPORT),
         SacWYType = if_else(is.na(SacWYType)==T, "BN",SacWYType),
         SacWYType = factor(str_remove_all(SacWYType," "),levels=c("C","D","BN","AN","W")))

  

#Remove unwanted objects
rm(Hydro_Class,table_names,text_table,html_structure,url,webpage)


dayflow%>%
  filter(Month%in%c(2,3,4,5),WY%in%c(2016,2018))%>%
  ggplot(aes(x=dowy,y=X2,linetype=as_factor(WY)))+
  geom_line(linewidth=2)+
  theme_bw()+
  labs(x="Day of Water Year",y="X2 (km from Golden Gate)",linetype="Water Year")


